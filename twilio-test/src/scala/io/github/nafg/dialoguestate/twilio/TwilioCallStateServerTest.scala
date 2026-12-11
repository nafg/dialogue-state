package io.github.nafg.dialoguestate.twilio

import io.github.nafg.dialoguestate.twilio.base.Voice
import io.github.nafg.dialoguestate.{CallTree, RequestVerificationMiddlewareService}

import zio.*
import zio.http.*
import zio.test.*

object TwilioCallStateServerTest extends ZIOSpecDefault {
  private val rootPath = Path.root / "twiml"

  private val callParams = List("CallSid" -> "CA123", "From" -> "+15551234567", "To" -> "+15559876543")

  /** GETs the health route for the test call */
  private def probeHealth(routes: Routes[Any, Nothing]): Task[Response] =
    ZIO.scoped(
      routes.runZIO(Request.get(URL(rootPath / "health").addQueryParams(callParams.foldLeft(QueryParams.empty) {
        case (params, (k, v)) => params.addQueryParam(k, v)
      })))
    )

  override def spec: Spec[TestEnvironment & Scope, Any] =
    suite("TwilioCallStateServer")(
      test("the health route reruns the main call tree on every probe, storing no call state") {
        val question = new CallTree.Gather {
          override def message: CallTree.NoContinuation    = CallTree.Say("Press a key.")
          override def handle: String => CallTree.Callback = _ => ZIO.succeed(CallTree.empty)
        }
        for {
          runs     <- Ref.make(0)
          server    = new TwilioCallStateServer(
                        rootPath = rootPath,
                        mainCallTree = runs.update(_ + 1).as(question),
                        voice = Voice("man"),
                        requestVerificationMiddlewareService = RequestVerificationMiddlewareService.NoVerification
                      )
          routes   <- server.routes.map(_.sandbox)
          first    <- probeHealth(routes)
          second   <- probeHealth(routes)
          runCount <- runs.get
        } yield assertTrue(first.status == Status.Ok, second.status == Status.Ok, runCount == 2)
      },
      test("the health route responds with a server error when the main call tree fails") {
        val server = new TwilioCallStateServer(
          rootPath = rootPath,
          mainCallTree = CallTree.error("database is down"),
          voice = Voice("man"),
          requestVerificationMiddlewareService = RequestVerificationMiddlewareService.NoVerification
        )
        for {
          routes   <- server.routes.map(_.sandbox)
          response <- probeHealth(routes)
        } yield assertTrue(response.status.isServerError)
      }
    )
}
