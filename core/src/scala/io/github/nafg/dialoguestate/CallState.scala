package io.github.nafg.dialoguestate

import zio.http.URL
import zio.{Promise, UIO}

sealed trait CallState {
  def callTree: CallTree
}
object CallState       {
  case class Ready(callTree: CallTree)                                                 extends CallState
  case class AwaitingDigits(callTree: CallTree.Gather.Base)                            extends CallState
  case class AwaitingPayment(callTree: CallTree.Pay)                                   extends CallState
  case class AwaitingRecording(callTree: CallTree.Record, recording: PendingRecording) extends CallState
  case class AwaitingTranscribedRecording(
    callTree: CallTree.Record.Transcribed,
    recording: PendingRecording,
    text: Promise[Nothing, Option[String]]
  ) extends CallState

  case class PendingRecording(
    url: Promise[String, URL],
    terminator: Promise[Nothing, Option[RecordingResult.Terminator]]
  )
  object PendingRecording {
    def make: UIO[PendingRecording] =
      for {
        url        <- Promise.make[String, URL]
        terminator <- Promise.make[Nothing, Option[RecordingResult.Terminator]]
      } yield PendingRecording(url, terminator)
  }
}
