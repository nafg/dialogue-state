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

  private object transcribedRecord extends CallTree.Record.Transcribed {
    override def handle(
      recordingUrl: URL,
      transcriptionText: Option[String],
      terminator: Option[RecordingResult.Terminator]
    ): CallTree.Callback =
      ZIO.succeed(
        CallTree
          .Say(s"Got the recording at ${recordingUrl.encode}, with text ${transcriptionText.getOrElse("missing")}")
      )
  }

  private def transcriber(transcription: Task[String]) = new Transcriber.Custom {
    override def transcribe(recordingUrl: URL, callTree: CallTree.Record.Transcribed): Task[String] = transcription
  }

  private def say(text: String) = List(Node.Say(text, TestCall.voice))

  override def spec: Spec[Any, Any] = suite("TwilioBaseCallStateServer")(
    test("after a failed recording, the caller is asked to record again and the call continues") {
      for {
        call  <- TestCall(record)
        first <- call.advanceToRecord
        _     <- call.sendRecordingFailed(first)
        retry <- call.advanceToRecord
        _     <- call.sendRecordingCompleted(retry, "https://example.com/recording")
        after <- call.advance
      } yield assertTrue(after == say("Got the recording at https://example.com/recording"))
    },
    test("the call goes on with the text of a custom transcriber") {
      for {
        call     <- TestCall(transcribedRecord, transcriber(ZIO.succeed("hello")))
        recorded <- call.advanceToRecord
        _        <- call.sendRecordingCompleted(recorded, "https://example.com/recording")
        after    <- call.advance
      } yield assertTrue(after == say("Got the recording at https://example.com/recording, with text hello"))
    },
    test("the call goes on without text if a custom transcriber crashes") {
      for {
        call     <- TestCall(transcribedRecord, transcriber(ZIO.dieMessage("Crashed")))
        recorded <- call.advanceToRecord
        _        <- call.sendRecordingCompleted(recorded, "https://example.com/recording")
        after    <- call.advance
      } yield assertTrue(after == say("Got the recording at https://example.com/recording, with text missing"))
    }
  ) @@ TestAspect.timeout(30.seconds)
}
