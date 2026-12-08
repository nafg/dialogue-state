package io.github.nafg.dialoguestate.twilio.base

import io.github.nafg.dialoguestate.CallTree

import zio.Task
import zio.http.URL

/** How a server's `CallTree.Record.Transcribed` recordings are transcribed */
sealed trait Transcriber
object Transcriber {

  /** The provider (Twilio or Telnyx) transcribes them */
  case object BuiltIn extends Transcriber

  /** The application transcribes them itself, instead of the provider */
  trait Custom extends Transcriber {

    /** The text of the recording at `recordingUrl`, which answers `callTree`. If it fails or is interrupted, the
      * recording has no transcription.
      */
    def transcribe(recordingUrl: URL, callTree: CallTree.Record.Transcribed): Task[String]
  }
}
