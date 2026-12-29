package io.github.nafg.dialoguestate

import java.util.UUID

import zio.http.URL
import zio.{Promise, Random, Ref, UIO}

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

  /** @param id
    *   Tells this recording apart from the others made during the call
    */
  case class PendingRecording(
    id: UUID,
    url: Promise[String, URL],
    terminator: Promise[Nothing, Option[RecordingResult.Terminator]],
    isHandled: Ref.Synchronized[Boolean]
  )
  object PendingRecording {
    def make: UIO[PendingRecording] =
      for {
        id         <- Random.nextUUID
        url        <- Promise.make[String, URL]
        terminator <- Promise.make[Nothing, Option[RecordingResult.Terminator]]
        isHandled  <- Ref.Synchronized.make(false)
      } yield PendingRecording(id, url, terminator, isHandled)
  }
}
