package io.github.nafg.dialoguestate

import zio.http.URL
import zio.{Promise, Ref}

sealed trait CallState {
  def callTree: CallTree
}
object CallState       {
  case class Ready(callTree: CallTree)                      extends CallState
  case class AwaitingDigits(callTree: CallTree.Gather.Base) extends CallState
  case class AwaitingPayment(callTree: CallTree.Pay)        extends CallState
  case class AwaitingRecording(
    callTree: CallTree.Record,
    url: Promise[String, URL],
    terminator: Promise[Nothing, Option[RecordingResult.Terminator]],
    isHandled: Ref[Boolean]
  ) extends CallState
  case class AwaitingTranscribedRecording(
    callTree: CallTree.Record.Transcribed,
    url: Promise[String, URL],
    text: Promise[Nothing, Option[String]],
    terminator: Promise[Nothing, Option[RecordingResult.Terminator]],
    isHandled: Ref[Boolean]
  ) extends CallState
}
