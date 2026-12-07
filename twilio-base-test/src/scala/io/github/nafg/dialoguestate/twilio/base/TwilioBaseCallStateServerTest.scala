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
      ZIO.succeed(CallTree.Say(transcriptionText.fold("No text")(text => s"Text: $text")))
  }

  private def say(text: String) = List(Node.Say(text, TestCall.voice))

  // What Twilio sends, according to https://www.twilio.com/docs/voice/twiml/record
  private val twilioTwoSecondRecordingForm =
    "AccountSid=AC0001&CallSid=CA0001&RecordingSid=RE0001&RecordingUrl=https%3A%2F%2Fexample.com%2Frecording" +
      "&RecordingStatus=completed&RecordingDuration=2&RecordingChannels=1&RecordingSource=RecordVerb"
  private val twilioTranscriptionForm      =
    "TranscriptionSid=TR0001&TranscriptionText=hello&TranscriptionStatus=completed" +
      "&TranscriptionUrl=https%3A%2F%2Fexample.com%2Ftranscription&RecordingSid=RE0001" +
      "&RecordingUrl=https%3A%2F%2Fexample.com%2Frecording&CallSid=CA0001&AccountSid=AC0001&From=%2B15550001" +
      "&To=%2B15550002&CallStatus=in-progress&ApiVersion=2010-04-01&Direction=inbound"

  override def spec: Spec[Any, Any] = suite("TwilioBaseCallStateServer")(
    test("a recording's status is understood the way Twilio sends it") {
      for {
        call     <- TestCall(record)
        recorded <- call.advanceToRecord
        _        <- call.sendForm(recorded.recordingStatusCallback, twilioTwoSecondRecordingForm)
        after    <- call.advance
      } yield assertTrue(after == say("Got the recording at https://example.com/recording"))
    },
    test("a transcription is understood the way Twilio sends it") {
      for {
        call        <- TestCall(transcribedRecord)
        recorded    <- call.advanceToRecord
        callbackUrl <- ZIO.getOrFail(recorded.transcribeCallback)
        _           <- call.sendForm(callbackUrl, twilioTranscriptionForm)
        after       <- call.advance
      } yield assertTrue(after == say("Text: hello"))
    },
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
    test("a caller who wasn't heard is told so, and asked to record again") {
      for {
        call  <- TestCall(transcribedRecord)
        first <- call.advanceToRecord
        _     <- call.sendRecordingAbsent(first)
        retry <- call.advance
      } yield assertTrue(
        retry.headOption == say("We didn't hear anything. Please try again.").headOption,
        retry.exists(_.isInstanceOf[Node.Record])
      )
    }
  ) @@ TestAspect.timeout(30.seconds)
}
