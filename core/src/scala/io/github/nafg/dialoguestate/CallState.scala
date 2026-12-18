package io.github.nafg.dialoguestate

import java.util.UUID

import zio.http.URL
import zio.{Promise, Random, UIO}

sealed trait CallState {
  def callTree: CallTree
}
object CallState       {

  /** Waiting for the caller's answer to a question that may limit how many times it is asked */
  sealed trait AwaitingAnswer extends CallState {
    override def callTree: CallTree & CallTree.AttemptLimit

    /** How many of the caller's answers to `callTree` have been refused so far */
    def failedAttempts: Int

    def withFailedAttempts(failedAttempts: Int): AwaitingAnswer
  }

  case class Ready(callTree: CallTree)                                               extends CallState
  case class AwaitingDigits(callTree: CallTree.Gather.Base, failedAttempts: Int = 0) extends AwaitingAnswer {
    override def withFailedAttempts(failedAttempts: Int): AwaitingDigits = copy(failedAttempts = failedAttempts)
  }
  case class AwaitingPayment(callTree: CallTree.Pay)                                 extends CallState
  case class AwaitingRecording(callTree: CallTree.Record, recording: PendingRecording, failedAttempts: Int = 0)
      extends AwaitingAnswer {
    override def withFailedAttempts(failedAttempts: Int): AwaitingRecording = copy(failedAttempts = failedAttempts)
  }
  case class AwaitingTranscribedRecording(
    callTree: CallTree.Record.Transcribed,
    recording: PendingRecording,
    text: Promise[Nothing, Option[String]],
    failedAttempts: Int = 0
  ) extends AwaitingAnswer {
    override def withFailedAttempts(failedAttempts: Int): AwaitingTranscribedRecording =
      copy(failedAttempts = failedAttempts)
  }

  /** @param id
    *   Tells this recording apart from the others made during the call
    */
  case class PendingRecording(
    id: UUID,
    url: Promise[String, URL],
    terminator: Promise[Nothing, Option[RecordingResult.Terminator]]
  )
  object PendingRecording {
    def make: UIO[PendingRecording] =
      for {
        id         <- Random.nextUUID
        url        <- Promise.make[String, URL]
        terminator <- Promise.make[Nothing, Option[RecordingResult.Terminator]]
      } yield PendingRecording(id, url, terminator)
  }
}
