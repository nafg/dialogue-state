package io.github.nafg.dialoguestate

object RecordingResult {
  sealed trait Terminator
  object Terminator {
    case object Hangup         extends Terminator
    case class Key(dtmf: DTMF) extends Terminator
  }
}
