package io.github.nafg.dialoguestate

import io.github.nafg.dialoguestate.RequestAspect.RequireSuccess

import zio.{Task, ZLayer}
import zio.http.*

/** A client that fails with [[RequestAspect.RequireSuccess.Error]] unless a response's status is a success (2xx), so
  * neither an error response nor a redirect is ever taken for the content that was asked for. It doesn't follow
  * redirects itself. Only `apply` builds one, which is what guarantees that.
  */
final case class StrictClient private (client: Client) {
  def get(url: URL): Task[Response] = client.batched(Request.get(url))
}
object StrictClient                                    {
  def apply(client: Client): StrictClient = new StrictClient(client @@ RequireSuccess)

  val layer: ZLayer[Client, Nothing, StrictClient] = ZLayer.fromFunction((client: Client) => StrictClient(client))
}
