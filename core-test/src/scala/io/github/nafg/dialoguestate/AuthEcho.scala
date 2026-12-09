package io.github.nafg.dialoguestate

import zio.http.*

/** Responds with the request's `Authorization` header, if it had one */
object AuthEcho {
  val handler: Handler[Any, Nothing, Request, Response] = Handler.fromFunction[Request] { request =>
    request.header(Header.Authorization).fold(Response.ok)(Response.ok.addHeader(_))
  }
}
