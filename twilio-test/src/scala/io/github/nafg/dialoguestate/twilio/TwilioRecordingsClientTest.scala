package io.github.nafg.dialoguestate.twilio

import io.github.nafg.dialoguestate.{AuthEcho, RequestAspect, StrictClient}

import zio.*
import zio.http.*
import zio.test.*

object TwilioRecordingsClientTest extends ZIOSpecDefault {
  private val credentials = TwilioCredentials("AC0001", Config.Secret("token"))

  private def get(url: URL): ZIO[StrictClient, Throwable, Response] = ZIO.serviceWithZIO[StrictClient](_.get(url))

  override def spec: Spec[TestEnvironment & Scope, Any] =
    suite("TwilioRecordingsClient")(
      test("sends the credentials to Twilio") {
        for {
          _   <- TestClient.addRoutes(Routes(Method.GET / "recording" -> AuthEcho.handler))
          res <- get(url"https://api.twilio.com/recording")
        } yield assertTrue(res.header(Header.Authorization).contains(credentials.authorization))
      },
      test("sends nothing to another host") {
        for {
          error <- get(url"https://example.com/recording").flip
        } yield assertTrue(error.isInstanceOf[RequestAspect.AuthorizationOnlyTo.Error])
      },
      test("sends the credentials to the API it's given, such as another region's") {
        (for {
          _   <- TestClient.addRoutes(Routes(Method.GET / "recording" -> AuthEcho.handler))
          res <- get(url"https://api.dublin.ie1.twilio.com/recording")
        } yield assertTrue(res.header(Header.Authorization).contains(credentials.authorization)))
          .provide(
            TestClient.layer,
            ZLayer.succeed(credentials),
            TwilioRecordingsClient.layer(url"https://api.dublin.ie1.twilio.com")
          )
      }
    ).provide(TestClient.layer, ZLayer.succeed(credentials), TwilioRecordingsClient.layer())
}
