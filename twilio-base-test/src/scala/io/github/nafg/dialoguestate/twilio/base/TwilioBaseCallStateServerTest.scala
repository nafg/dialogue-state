package io.github.nafg.dialoguestate.twilio.base

import io.github.nafg.dialoguestate.{CallTree, RecordingResult}

import zio.*
import zio.http.*
import zio.test.*

object TwilioBaseCallStateServerTest extends ZIOSpecDefault {
  private object record extends CallTree.Record {
    override def handle(recordingUrl: URL, terminator: Option[RecordingResult.Terminator]): CallTree.Callback =
      ZIO.succeed(CallTree.Say(s"Got the recording at ${recordingUrl.encode}"))
  }

  override def spec: Spec[Any, Any] = suite("TwilioBaseCallStateServer")(
    test("after a failed recording, the caller is asked to record again and the call continues") {
      for {
        call  <- TestCall(record)
        _     <- call.next
        _     <- call.recordingFailed
        retry <- call.next
        _     <- call.recordingCompleted("https://example.com/recording")
        after <- call.next
      } yield assertTrue(
        retry.exists(_.isInstanceOf[Node.Record]),
        after == List(Node.Say("Got the recording at https://example.com/recording", TestCall.voice))
      )
    } @@ TestAspect.failing
  )
}
