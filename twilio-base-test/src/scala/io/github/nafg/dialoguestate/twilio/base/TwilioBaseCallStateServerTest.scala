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

  private object sayTerminator extends CallTree.Record {
    override def handle(recordingUrl: URL, terminator: Option[RecordingResult.Terminator]): CallTree.Callback =
      ZIO.succeed(CallTree.Say(terminator.toString))
  }

  private object sayText extends CallTree.Record.Transcribed {
    override def handle(
      recordingUrl: URL,
      transcriptionText: Option[String],
      terminator: Option[RecordingResult.Terminator]
    ): CallTree.Callback =
      ZIO.succeed(CallTree.Say(transcriptionText.getOrElse("No text")))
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
    test("the call tree is told which key ended the recording, even if it was not ready right away") {
      for {
        call    <- TestCall(sayTerminator)
        record  <- call.advanceToRecord
        waiting <- call.advanceWithKey('#').fork
        _       <- TestClock.adjust(5.seconds)
        _       <- waiting.await
        _       <- call.sendRecordingCompleted(record, "https://example.com/recording")
        said    <- call.advance
      } yield assertTrue(said == say(Some(RecordingResult.Terminator.Key('#')).toString))
    },
    test("after a hangup, the call tree gets the recording with text that takes 7 seconds") {
      for {
        call   <- TestCall(sayText)
        record <- call.advanceToRecord
        _      <- call.sendRecordingCompleted(record, "https://example.com/recording")
        last   <- call.advanceAfterHangup.fork
        _      <- TestClock.adjust(7.seconds)
        _      <- call.sendTranscriptionCompleted(record, "hello")
        said   <- last.join
      } yield assertTrue(said == say("hello"))
    },
    test("after a hangup, the call tree gets the recording without text that takes too long") {
      for {
        call   <- TestCall(sayText)
        record <- call.advanceToRecord
        _      <- call.sendRecordingCompleted(record, "https://example.com/recording")
        last   <- call.advanceAfterHangup.fork
        _      <- TestClock.adjust(10.seconds)
        said   <- last.join
      } yield assertTrue(said == say("No text"))
    },
    test("the call tree gets a recording only once if the caller hangs up right after it") {
      for {
        timesHandled <- Ref.make(0)
        call         <- TestCall(new CallTree.Record {
                          override def handle(
                            recordingUrl: URL,
                            terminator: Option[RecordingResult.Terminator]
                          ): CallTree.Callback =
                            timesHandled.update(_ + 1).as(CallTree.empty)
                        })
        record       <- call.advanceToRecord
        afterKey     <- call.advanceWithKey('#').fork
        _            <- TestClock.adjust(1.second)
        afterHangup  <- call.advanceAfterHangup.fork
        _            <- TestClock.adjust(1.second)
        _            <- call.sendRecordingCompleted(record, "https://example.com/recording")
        _            <- afterKey.await *> afterHangup.await
        times        <- timesHandled.get
      } yield assertTrue(times == 1)
    }
  ) @@ TestAspect.timeout(30.seconds)
}
