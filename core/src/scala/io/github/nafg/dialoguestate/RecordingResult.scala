package io.github.nafg.dialoguestate

import zio.http.URL

object RecordingResult {
  sealed trait Terminator
  object Terminator {
    case object Hangup         extends Terminator
    case class Key(dtmf: DTMF) extends Terminator
  }

  sealed trait Data
  object Data {
    case class Untranscribed(recordingUrl: URL)                                  extends Data
    case class Transcribed(recordingUrl: URL, transcriptionText: Option[String]) extends Data
  }
}
