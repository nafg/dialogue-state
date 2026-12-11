package io.github.nafg.dialoguestate.test

import java.util.UUID

import zio.*
import zio.http.*

/** Makes up URLs that the `Client` from `TestClient.layer` can download blobs from */
abstract class TestBlobUrls {

  /** The URLs that the blob with this ID is at. [[create]] returns the first. */
  protected def urlsFor(id: String): NonEmptyChunk[URL]

  /** Has the `TestClient` respond with `blob` at each of the URLs that [[urlsFor]] returns for a new ID, and returns
    * the first of them
    */
  final def create(blob: Chunk[Byte]): URIO[TestClient, URL] =
    for {
      // Not zio.Random, because ZIO Test makes it return the same values in every test, and they may share a TestClient
      urls    <- ZIO.succeed(urlsFor(UUID.randomUUID().toString))
      response = handler(Response(body = Body.fromChunk(blob)))
      _       <- ZIO.foreachDiscard(urls)(url => TestClient.addRoute(RoutePattern(Method.GET, url.path) -> response))
    } yield urls.head
}
