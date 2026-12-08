package io.github.nafg.dialoguestate

import zio.*
import zio.http.*
import zio.test.*

object RequestAspectTest extends ZIOSpecDefault {

  override def spec: Spec[TestEnvironment & Scope, Any] =
    suite("RequestAspect")(suite("RequireSuccess") {
      def get(path: String): ZIO[Client, Throwable, Response] =
        ZIO.serviceWithZIO[Client](client =>
          (client @@ RequestAspect.RequireSuccess).batched(Request.get(URL.root / path))
        )

      List(
        test("fails on an error status, with the URL, status and body") {
          for {
            _     <- TestClient.addRoutes(
                       Routes(
                         Method.GET / "missing" ->
                           Handler.fromResponse(Response.text("no such recording").status(Status.NotFound))
                       )
                     )
            error <- get("missing").flip
          } yield assertTrue(
            error == RequestAspect.RequireSuccess.Error(URL.root / "missing", Status.NotFound, "no such recording")
          )
        },
        test("fails on a redirect, instead of taking it for the content") {
          for {
            _     <- TestClient.addRoutes(
                       Routes(Method.GET / "moved" -> Handler.fromResponse(Response.redirect(URL.root / "elsewhere")))
                     )
            error <- get("moved").flip
          } yield assertTrue(error.is(_.subtype[RequestAspect.RequireSuccess.Error]).status.isRedirection)
        }
      )
    }).provide(TestClient.layer)
}
