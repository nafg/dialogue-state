package io.github.nafg.dialoguestate.probes

import io.github.nafg.dialoguestate.probes.Scenario.seconds
import io.github.nafg.dialoguestate.{CallInfo, CallTree, RecordingResult}

import zio.http.URL
import zio.{Duration, ZIO, durationInt}

/** How the provider tells the app that a recording has ended, depending on how it ended */
sealed trait RecordingEnded extends Scenario {
  def record: CallTree.Record = RecordingEnded.Record(limit = None)
  override def appDescription = "The app asks for a recording, without a transcription, that # ends."
  override def callTree(address: URL, call: CallInfo) = CallTree.Say("Please answer") &: record
}

object RecordingEnded {
  private class Record(limit: Option[Duration]) extends CallTree.Record(maxLength = limit) {
    override def handle(recordingUrl: URL, terminator: Option[RecordingResult.Terminator]): CallTree.Callback =
      ZIO.succeed(CallTree.Say("Thank you"))
  }

  import Scenario.sentence

  /** How many requests, and the `Digits` of each */
  private def digitsOf(requests: Seq[ProviderRequest]) =
    if (requests.isEmpty) "none"
    else requests.map(_.param("Digits").fold("no Digits")("Digits=" + _)).mkString(s"${requests.size}: ", ", ", "")

  object ByKey extends RecordingEnded {
    override def name   = "recording-ended-by-key"
    override def title  = "A recording ended by a key"
    override def caller = List(CallerStep.WaitForBeep, sentence, CallerStep.Press('#'))

    override def facts(call: ObservedCall) = {
      val next                                       = call.callRequestsAfter(CallerStep.Press('#')).headOption
      List(
        "Digits in the next call request"                                       ->
          next.fold("no request")(_.param("Digits").getOrElse("none")),
        "Seconds from the next call request to the recording's status callback" ->
          seconds(next.map(_.at), call.recordingStatusCallback.map(_.at))
      )
    }
  }

  object ByHangingUp extends RecordingEnded {
    override def name   = "recording-ended-by-hanging-up"
    override def title  = "A recording ended by hanging up"
    override def caller = List(CallerStep.WaitForBeep, sentence, CallerStep.HangUp)

    override def facts(call: ObservedCall) =
      List(
        "Call requests after hanging up"                -> digitsOf(call.callRequestsAfter(CallerStep.HangUp)),
        "CallStatus in the recording's status callback" ->
          call.recordingStatusCallback.fold("no callback")(_.param("CallStatus").getOrElse("none")),
        "Seconds from hanging up to the recording's status callback" ->
          seconds(call.started(CallerStep.HangUp), call.recordingStatusCallback.map(_.at))
      )
  }

  object BySilence extends RecordingEnded {
    private val silence = CallerStep.Wait(12)

    override def name   = "recording-ended-by-silence"
    override def title  = "A recording ended by silence"
    override def caller = List(CallerStep.WaitForBeep, sentence, silence, CallerStep.HangUp)

    override def facts(call: ObservedCall) = {
      val hangUp = call.started(CallerStep.HangUp)
      val next   = call.callRequestsAfter(silence).headOption.filter(request => hangUp.forall(request.at.isBefore))
      List(
        "Call request during the silence" -> next.fold("none")(_.param("Digits").fold("no Digits")("Digits=" + _)),
        "Seconds from the end of the sentence to the call request" -> seconds(call.started(silence), next.map(_.at))
      )
    }
  }

  object ByMaxLength extends RecordingEnded {
    override def record         = Record(limit = Some(2.seconds))
    override def appDescription = "The app asks for a recording of at most 2 seconds, without a transcription."
    override def name           = "recording-ended-by-max-length"
    override def title          = "A recording ended by its maximum length"
    override def caller         = List(CallerStep.WaitForBeep, sentence, CallerStep.Wait(3), CallerStep.HangUp)

    override def facts(call: ObservedCall) = {
      val next                                 = call.callRequestsAfter(sentence).headOption
      List(
        "Digits in the next call request"                                 ->
          next.fold("no request")(_.param("Digits").getOrElse("none")),
        "Seconds from the start of the sentence to the next call request" -> seconds(
          call.started(sentence),
          next.map(_.at)
        )
      )
    }
  }

  object ByKeyThenHangingUp extends RecordingEnded {
    override def name   = "recording-ended-by-key-then-hanging-up"
    override def title  = "A recording ended by a key, and the caller hanging up right after"
    override def caller =
      List(CallerStep.WaitForBeep, sentence, CallerStep.Press('#'), CallerStep.Wait(0.7), CallerStep.HangUp)

    override def facts(call: ObservedCall) = {
      val after           = call.callRequestsAfter(CallerStep.Press('#'))
      List(
        "Call requests after the key"           -> digitsOf(after),
        "Their CallStatus"                      ->
          (if (after.isEmpty) "no requests" else after.map(_.param("CallStatus").getOrElse("none")).mkString(", ")),
        "Seconds between the first two of them" -> seconds(after.headOption.map(_.at), after.lift(1).map(_.at))
      )
    }
  }

  object SilentAndShort extends RecordingEnded {
    override def name   = "recording-silent-and-short"
    override def title  = "A silent recording of less than a second"
    override def caller = List(CallerStep.WaitForBeep, CallerStep.Wait(0.5), CallerStep.Press('#'))

    override def facts(call: ObservedCall) = {
      val callback   = call.recordingStatusCallback
      List(
        "RecordingStatus in the recording's status callback"   ->
          callback.fold("no callback")(_.param("RecordingStatus").getOrElse("none")),
        "RecordingDuration in the recording's status callback" ->
          callback.fold("no callback")(_.param("RecordingDuration").getOrElse("none"))
      )
    }
  }

  val all: List[Scenario] = List(ByKey, ByHangingUp, BySilence, ByMaxLength, ByKeyThenHangingUp, SilentAndShort)
}
