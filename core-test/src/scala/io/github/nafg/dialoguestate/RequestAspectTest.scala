package io.github.nafg.dialoguestate

import zio.*
import zio.http.*
import zio.test.*

object RequestAspectTest extends ZIOSpecDefault {
  private val credentials = Header.Authorization.Basic("account", "secret")

  override def spec: Spec[TestEnvironment & Scope, Any] =
    suite("RequestAspect")(
      suite("RequireSuccess") {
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
      },
      suite("AuthorizationOnlyTo") {
        val allowed = url"https://api.example.com"

        def get(url: URL, headers: Headers): ZIO[Client & TestClient, Throwable, Response] =
          for {
            _      <- TestClient.addRoutes(Routes(Method.GET / url.path.encode -> AuthEcho.handler))
            client <- ZIO.service[Client]
            res <- (client.addHeaders(headers) @@ RequestAspect.AuthorizationOnlyTo(allowed)).batched(Request.get(url))
          } yield res

        List(
          test("sends a request with credentials to the allowed origin") {
            for {
              res <- get(allowed.addPath("content"), Headers(credentials))
            } yield assertTrue(res.header(Header.Authorization).contains(credentials))
          },
          test("doesn't send a request with credentials anywhere else") {
            checkAll(
              Gen.fromIterable(
                List(
                  url"https://example.net/content",
                  url"https://api.example.com.example.net/content",
                  url"https://api.example.com:8443/content",
                  // noinspection HttpUrlsUsage
                  url"http://api.example.com/content"
                )
              )
            ) { url =>
              for {
                error <- get(url, Headers(credentials)).flip
              } yield assertTrue(error.isInstanceOf[RequestAspect.AuthorizationOnlyTo.Error])
            }
          },
          test("sends a request without credentials anywhere") {
            for {
              _ <- get(url"https://example.net/content", Headers.empty)
            } yield assertCompletes
          },
          test("doesn't open a WebSocket with credentials anywhere else") {
            for {
              client <- ZIO.service[Client]
              error  <- ZIO
                          .scoped[Any](
                            (client.addHeader(credentials) @@ RequestAspect.AuthorizationOnlyTo(allowed))
                              .url(url"wss://example.net/socket")
                              .socket(Handler.webSocket(_ => ZIO.unit))
                          )
                          .flip
            } yield assertTrue(error.isInstanceOf[RequestAspect.AuthorizationOnlyTo.Error])
          }
        )
      }
    ).provide(TestClient.layer)
}
