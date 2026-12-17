package io.github.nafg.dialoguestate.probes

import java.nio.file.{Files, Path}
import java.time.Instant
import java.util.Base64

import scala.jdk.CollectionConverters.*

import com.microsoft.playwright.options.FunctionCallback
import com.microsoft.playwright.{BrowserType, Playwright}
import zio.json.*
import zio.json.ast.Json
import zio.{Task, ULayer, ZIO, ZLayer}

/** Makes calls with a provider's browser SDK, as a caller who takes some steps */
trait Caller {

  /** Calls `to`, with `caller.html` served at `pageUrl`, and takes `steps`
    *
    * @param access
    *   what `connect` in `caller.html` needs to call the provider's app
    * @return
    *   when the caller started each step, and what it heard. Fails if the call didn't connect, or the caller couldn't
    *   take its steps.
    */
  def call(
    provider: Provider.Kind,
    access: Json,
    to: String,
    steps: List[CallerStep],
    pageUrl: String
  ): Task[Caller.Log]
}

object Caller {

  /** What happened on the caller's side of a call: when it started each step, and what it heard, in order */
  final case class Log(steps: Vector[(Instant, CallerStep)], heard: Vector[Heard])

  private def stepJson(step: CallerStep) =
    step match {
      case CallerStep.WaitForBeep  => ZIO.succeed(Json.Obj("waitFor" -> Json.Str("beep")))
      case CallerStep.Wait(s)      => ZIO.succeed(Json.Obj("wait" -> Json.Num(s * 1000)))
      case CallerStep.Press(key)   => ZIO.succeed(Json.Obj("press" -> Json.Str(key.toString)))
      case CallerStep.HangUp       => ZIO.succeed(Json.Obj("hangUp" -> Json.Bool(true)))
      case CallerStep.Say(_, clip) =>
        ZIO.attemptBlocking {
          val bytes = Files.readAllBytes(Path.of("provider-probes", "clips", clip))
          Json.Obj("say" -> Json.Str(Base64.getEncoder.encodeToString(bytes)))
        }
    }

  /** Chrome, driven by Playwright. Each call has its own browser. */
  val chrome: ULayer[Caller] = ZLayer.succeed(new Caller {
    override def call(provider: Provider.Kind, access: Json, to: String, steps: List[CallerStep], pageUrl: String) =
      for {
        stepsJson <- ZIO.foreach(steps)(stepJson)
        options    = Json.Obj(
                       "provider"   -> Json.Str(provider.name),
                       "access"     -> access,
                       "to"         -> Json.Str(to),
                       "steps"      -> Json.Arr(stepsJson*),
                       "maxSeconds" -> Json.Num(120)
                     )
        // Playwright's objects must all be used from the thread that made them
        result    <- ZIO.attemptBlockingInterrupt {
                       var connected  = false
                       var failure    = Option.empty[String]
                       val started    = Vector.newBuilder[(Instant, CallerStep)]
                       val heard      = Vector.newBuilder[Heard]
                       val report     = new FunctionCallback {
                         override def call(args: AnyRef*): AnyRef = {
                           println(s"$to     ${args.mkString(" ")}")
                           args.map(_.toString) match {
                             case Seq("connected")                 => connected = true
                             case Seq("step", index)               => started += Instant.now -> steps(index.toInt)
                             case Seq("failed", why)               => failure = failure.orElse(Some(why))
                             case Seq("heard", pitch, length, ago) =>
                               val end = Instant.now.minusMillis(ago.toLong)
                               heard += Heard(end.minusMillis(length.toLong), end, Some(pitch.toInt).filter(_ > 0))
                             case _                                => ()
                           }
                           null
                         }
                       }
                       val playwright = Playwright.create(
                         new Playwright.CreateOptions().setEnv(Map("PLAYWRIGHT_SKIP_BROWSER_DOWNLOAD" -> "1").asJava)
                       )
                       try {
                         val arguments = List(
                           "--use-fake-ui-for-media-stream",
                           "--use-fake-device-for-media-stream",
                           "--autoplay-policy=no-user-gesture-required"
                         )
                         val page      = playwright
                           .chromium()
                           .launch(new BrowserType.LaunchOptions().setChannel("chrome").setArgs(arguments.asJava))
                           .newPage()
                         page.onPageError(error => println(s"$to     page error: $error"))
                         page.exposeFunction("report", report)
                         page.navigate(pageUrl)
                         page.evaluate("json => makeCall(JSON.parse(json))", options.toJson)
                       } finally playwright.close()
                       if (!connected) throw RuntimeException(s"$to didn't connect")
                       failure.foreach(why => throw RuntimeException(s"$to: $why"))
                       Caller.Log(started.result(), heard.result())
                     }
      } yield result
  })
}
