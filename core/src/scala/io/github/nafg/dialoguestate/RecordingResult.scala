package io.github.nafg.dialoguestate

import zio.http.URL

object RecordingResult {
  sealed trait Terminator
  object Terminator {
    case object Hangup         extends Terminator
    case class Key(dtmf: DTMF) extends Terminator
  }

  /** @param transcriptionText
    *   `None` if the recording could not be transcribed, or wasn't meant to be
    */
  case class Data(recordingUrl: URL, transcriptionText: Option[String])
}
