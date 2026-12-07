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

  private def say(text: String) = List(Node.Say(text, TestCall.voice))

  override def spec: Spec[Any, Any] = suite("TwilioBaseCallStateServer")(
    test("after a failed recording, the caller is asked to record again and the call continues") {
      for {
        call  <- TestCall(record)
        _     <- call.advance
        _     <- call.sendRecordingFailed
        retry <- call.advance
        _     <- call.sendRecordingCompleted("https://example.com/recording")
        after <- call.advance
      } yield assertTrue(
        retry.exists(_.isInstanceOf[Node.Record]),
        after == say("Got the recording at https://example.com/recording")
      )
    }
  ) @@ TestAspect.timeout(30.seconds)
}
