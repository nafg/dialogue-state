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

  private object crash extends CallTree.Record {
    override def handle(recordingUrl: URL, terminator: Option[RecordingResult.Terminator]): CallTree.Callback =
      CallTree.error("The database is down")
  }

  private class Save(saved: Ref[List[String]]) extends CallTree.Record {
    override def handle(recordingUrl: URL, terminator: Option[RecordingResult.Terminator]): CallTree.Callback =
      saved.update(_ :+ recordingUrl.encode).as(CallTree.empty)
  }

  private class SaveText(saved: Ref[List[String]]) extends CallTree.Record.Transcribed {
    override def handle(
      recordingUrl: URL,
      transcriptionText: Option[String],
      terminator: Option[RecordingResult.Terminator]
    ): CallTree.Callback =
      saved.update(_ ++ transcriptionText).as(CallTree.empty)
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
    test("if the call tree crashes handling a recording, the caller is told and asked to record again") {
      for {
        call   <- TestCall(crash)
        record <- call.advanceToRecord
        _      <- call.sendRecordingCompleted(record, "https://example.com/recording")
        after  <- call.advance
      } yield assertTrue(after == say("An error occurred") ++ List(Node.Pause(1), record))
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
    test("the call tree gets a recording even if the caller hung up and the call makes no more requests") {
      for {
        saved  <- Ref.make(List.empty[String])
        call   <- TestCall(new Save(saved))
        record <- call.advanceToRecord
        _      <- call.sendRecordingCompleted(record, "https://example.com/recording")
        result <- saved.get
      } yield assertTrue(result == List("https://example.com/recording"))
    },
    test("the call tree gets a recording's text even if the caller hung up and the call makes no more requests") {
      for {
        saved  <- Ref.make(List.empty[String])
        call   <- TestCall(new SaveText(saved))
        record <- call.advanceToRecord
        _      <- call.sendRecordingCompleted(record, "https://example.com/recording")
        _      <- call.sendTranscriptionCompleted(record, "hello")
        result <- saved.get
      } yield assertTrue(result == List("hello"))
    },
    test("the call tree gets a recording only once, even if the caller hangs up while a request is waiting for it") {
      for {
        saved       <- Ref.make(List.empty[String])
        call        <- TestCall(new Save(saved))
        record      <- call.advanceToRecord
        afterKey    <- call.advanceWithKey('#').fork
        _           <- TestClock.adjust(1.second)
        afterHangup <- call.advanceWithKey('#').fork
        _           <- TestClock.adjust(1.second)
        _           <- call.sendRecordingCompleted(record, "https://example.com/recording")
        _           <- afterKey.await *> afterHangup.await
        result      <- saved.get
      } yield assertTrue(result == List("https://example.com/recording"))
    },
    test("the call tree gets a recording only once, even if the provider sends the same callback twice") {
      for {
        saved  <- Ref.make(List.empty[String])
        call   <- TestCall(new Save(saved))
        record <- call.advanceToRecord
        _      <- call.sendRecordingCompleted(record, "https://example.com/recording")
        _      <- call.sendRecordingCompleted(record, "https://example.com/recording")
        result <- saved.get
      } yield assertTrue(result == List("https://example.com/recording"))
    }
  ) @@ TestAspect.timeout(30.seconds)
}
