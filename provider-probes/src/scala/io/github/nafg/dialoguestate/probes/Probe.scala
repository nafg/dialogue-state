package io.github.nafg.dialoguestate.probes

import java.nio.file.Path

import io.github.nafg.dialoguestate.{CallInfo, RichRequest}

import zio.*
import zio.http.*

/** Makes the calls of some scenarios with one provider, writes what they showed to the provider's results file, and
  * renders the report again. Run from the repository's root.
  */
object Probe extends ZIOAppDefault {
  private val usage =
    s"""Usage: bleep run provider-probes -- --provider <provider> <its options> [--times <n>] [<scenario>...]
       |  where --provider <provider> <its options> is one of
       |${Provider.kinds.map(kind => s"    --provider ${kind.name} ${kind.usage}").mkString("\n")}
       |  With no scenarios, runs them all.""".stripMargin

  private def parse(args: List[String]): (Map[String, String], List[String]) =
    args match {
      case s"--$option" :: value :: rest =>
        val (options, names) = parse(rest)
        (options + (option -> value), names)
      case name :: rest                  =>
        val (options, names) = parse(rest)
        (options, name :: names)
      case Nil                           => (Map.empty, Nil)
    }

  /** The label of the call that a request with this `To` is for, `<scenario>.<n>~<attempt>`. A Telnyx call's `To` is
    * `<label>@<SIP domain>`.
    */
  private def label(to: String) = to.takeWhile(_ != '@')

  /** The scenario of a call's label */
  private def scenarioOf(byLabel: Map[String, Scenario], label: String) = byLabel.get(label.takeWhile(_ != '~'))

  private final case class Recorded(labelsByCallSid: Map[String, String], requests: Vector[(String, ProviderRequest)])

  /** `routes`, recording each request with the label of its call, which is in the `To` of the call's first request, and
    * answering it as the call's scenario says
    */
  private def recording(routes: Routes[Any, Throwable], recorded: Ref[Recorded], byLabel: Map[String, Scenario]) =
    routes.transform(handler =>
      Handler.fromFunctionZIO[Request] { request =>
        ZIO.scoped(for {
          at        <- Clock.instant
          params    <- request.allParams.option.map(_.fold(Map.empty)(_.map.view.mapValues(_.head).toMap))
          made       = ProviderRequest(at, request.path.encode, params, request.headers)
          callLabel <- recorded.modify { case Recorded(labels, requests) =>
                         val sid   = params.getOrElse("CallSid", "")
                         val found = labels.getOrElse(sid, label(params.getOrElse("To", "")))
                         found -> Recorded(labels.updated(sid, found), requests :+ (found -> made))
                       }
          response  <- scenarioOf(byLabel, callLabel).flatMap(_.refusal(made)) match {
                         case Some(status) => ZIO.succeed(Response.status(status))
                         case None         => handler.runZIO(request).merge
                       }
          answer    <- response.body.asString.orElseSucceed("")
          verbs      = "<(Say|Play|Pause|Gather|Record|Pay|Redirect|Hangup)\\b[^>]*>[^<]*".r.findAllIn(answer)
          _         <-
            Console
              .printLine(s"$callLabel --> ${made.path} $params\n  <-- ${response.status.code} ${verbs.mkString(" ")}")
              .orDie
        } yield response)
      }
    )

  /** Serves the scenarios' call trees, makes `times` calls of each, and returns them, by scenario, with the account
    * settings that applied
    */
  private def observe(provider: Provider, scenarios: List[Scenario], times: Int) = {
    val byLabel = (for (scenario <- scenarios; i <- 1 to times) yield s"${scenario.name}.$i" -> scenario).toMap
    (for {
      publicUrl <- Promise.make[Nothing, URL]
      server     = provider.server(ZIO.serviceWithZIO[CallInfo] { info =>
                     ZIO
                       .fromOption(scenarioOf(byLabel, label(info.to)))
                       .orElseFail(Right(RuntimeException(s"No call ${info.to}")))
                       .zipWith(publicUrl.await)(_.callTree(_, info))
                   })
      recorded  <- Ref.make(Recorded(Map.empty, Vector.empty))
      routes    <- server.routes
      extra      = Routes(Method.GET / "caller" -> Handler.fromFile(Path.of("provider-probes", "caller.html").toFile))
      provided   = scenarios.map(_.routes).foldLeft(routes)(_ ++ _)
      port      <- Server.install[Any]((recording(provided, recorded, byLabel) ++ extra).sandbox)
      result    <- ZIO.scoped(
                     for {
                       address  <- ZIO.serviceWithZIO[Tunnel](_.open(port))
                       _        <- ZIO.fromEither(URL.decode(address)).flatMap(publicUrl.succeed)
                       _        <- ZIO.addFinalizer(recorded.get.flatMap { recorded =>
                                     val ids = recorded.requests.flatMap(_._2.param("RecordingSid")).distinct
                                     ZIO.foreachDiscard(ids)(id =>
                                       Provider.cleanUp(s"recording $id")(
                                         // Telnyx limits how fast its API may be called
                                         provider.removeRecording(id).retry(Schedule.exponential(1.second) && Schedule.recurs(5))
                                       )
                                     )
                                   })
                       access   <- provider.app(s"$address/call")
                       settings <- provider.accountSettings
                       start    <- Clock.instant
                       callers  <-
                         ZIO.foreach(byLabel.toList.sortBy(_._1)) { (label, scenario) =>
                           Ref.make(0).flatMap { attempts =>
                             // Each attempt is to a different label, so that a failed one's requests are kept apart
                             attempts
                               .updateAndGet(_ + 1)
                               .flatMap { attempt =>
                                 val to = s"$label~$attempt"
                                 ZIO
                                   .serviceWithZIO[Caller](
                                     _.call(provider.kind, access, to, scenario.caller, s"http://localhost:$port/caller")
                                   )
                                   .map((to, scenario, _))
                               }
                               .tapError(error => Console.printLineError(error.getMessage))
                               // Telnyx sometimes refuses calls to an app it has just created
                               .retry(Schedule.recurs(2) && Schedule.spaced(10.seconds))
                           }
                         }
                       _        <- ZIO.sleep(scenarios.map(_.watchSeconds).max.seconds)
                       recorded <- recorded.get
                       alerts   <- provider.alerts(start)
                     } yield (
                       callers.map { (to, scenario, log) =>
                         val requests = recorded.requests.collect { case (`to`, request) => request }.sortBy(_.at)
                         val callSid  = requests.flatMap(_.param("CallSid")).headOption
                         scenario -> ObservedCall(
                           requests,
                           log.steps,
                           log.heard,
                           alerts.map(byCall => callSid.flatMap(byCall.get).getOrElse(Nil))
                         )
                       },
                       settings
                     )
                   )
    } yield result).provideSome[Tunnel & Caller](Server.defaultWithPort(0), Client.default)
  }

  override def run =
    (for {
      args              <- getArgs
      (options, names)   = parse(args.toList)
      provider          <- options
                             .get("provider")
                             .flatMap(name => Provider.kinds.find(_.name == name))
                             .flatMap(_.fromOptions(options))
                             .getOrElse(ZIO.fail(RuntimeException(usage)))
      scenarios         <-
        ZIO.foreach(if (names.isEmpty) Scenario.all.map(_.name) else names)(name =>
          ZIO.fromOption(Scenario.all.find(_.name == name)).orElseFail(RuntimeException(s"No scenario $name"))
        )
      times             <- ZIO
                             .fromOption(options.get("times").fold(Some(1))(_.toIntOption).filter(_ > 0))
                             .orElseFail(RuntimeException(s"--times must be a whole number above 0\n$usage"))
      (calls, settings) <- observe(provider, scenarios, times)
      date              <- Clock.localDateTime.map(_.toLocalDate)
      _                 <- Results.update(
                             provider.kind.name,
                             scenarios.map(scenario =>
                               scenario.name -> Results.of(calls.collect { case (`scenario`, call) => call }, scenario, settings, date)
                             )
                           )
    } yield ()).provideSome[ZIOAppArgs](Tunnel.ngrok, Caller.chrome)
}
