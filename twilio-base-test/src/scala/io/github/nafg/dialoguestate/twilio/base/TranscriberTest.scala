package io.github.nafg.dialoguestate.twilio.base

import io.github.nafg.dialoguestate.{CallTree, RecordingResult}

import zio.*
import zio.http.*
import zio.test.*

object TranscriberTest extends ZIOSpecDefault {
  private object sayUrlAndText extends CallTree.Record.Transcribed {
    override def handle(
      recordingUrl: URL,
      transcriptionText: Option[String],
      terminator: Option[RecordingResult.Terminator]
    ): CallTree.Callback =
      ZIO.succeed(CallTree.Say(s"${recordingUrl.encode}: ${transcriptionText.getOrElse("")}"))
  }

  override def spec: Spec[Any, Any] = suite("Transcriber.BuiltIn")(
    test("the call tree gets both the recording's URL and its text, even if the text arrives first") {
      for {
        call          <- TestCall(sayUrlAndText)
        record        <- call.advanceToRecord
        transcription <- call.sendTranscriptionCompleted(record, "hello").fork
        _             <- TestClock.adjust(1.second)
        _             <- call.sendRecordingCompleted(record, "https://example.com/recording")
        _             <- transcription.join
        said          <- call.advance
      } yield assertTrue(said == List(Node.Say("https://example.com/recording: hello", TestCall.voice)))
    }
  ) @@ TestAspect.timeout(30.seconds)
}
