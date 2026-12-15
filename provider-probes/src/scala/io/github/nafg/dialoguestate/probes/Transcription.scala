package io.github.nafg.dialoguestate.probes

import io.github.nafg.dialoguestate.probes.Scenario.{seconds, sentence}
import io.github.nafg.dialoguestate.{CallInfo, CallTree, RecordingResult}

import zio.ZIO
import zio.http.URL

/** What the provider's own transcription of a recording says, and when */
sealed trait Transcription extends Scenario {
  override def appDescription = "The app asks for a recording, transcribed by the provider, that # ends."
  override def callTree(address: URL, call: CallInfo) = CallTree.Say("Please answer") &: Transcription.record

  // Twilio's has taken up to 119 seconds
  override def watchSeconds = 130

  override def facts(call: ObservedCall) = {
    val callback = call.transcriptionCallback
    List(
      "TranscriptionStatus" -> callback.fold("no callback")(_.param("TranscriptionStatus").getOrElse("none")),
      "TranscriptionText"   -> callback.fold("no callback")(
        _.param("TranscriptionText").fold("none")(text => s"\"$text\"")
      ),
      "Seconds from the key to the transcription callback" ->
        seconds(call.started(CallerStep.Press('#')), callback.map(_.at))
    )
  }
}

object Transcription {
  private object record extends CallTree.Record.Transcribed() {
    override def handle(
      recordingUrl: URL,
      transcriptionText: Option[String],
      terminator: Option[RecordingResult.Terminator]
    ): CallTree.Callback =
      ZIO.succeed(CallTree.Say("Thank you"))
  }

  object OfASentence extends Transcription {
    override def name   = "transcription-of-a-sentence"
    override def title  = "A transcription of a sentence"
    override def caller = List(CallerStep.WaitForBeep, sentence, CallerStep.Press('#'))

    override def facts(call: ObservedCall) = {
      val callback   = call.transcriptionCallback
      // While it waits for the text, the app redirects the call to itself
      val redirected = call.callRequestsAfter(CallerStep.Press('#')).drop(1)
      super.facts(call) ++ List(
        "RecordingUrl in the transcription callback" ->
          callback.fold("no callback")(
            _.param("RecordingUrl").fold("none")(url => if (url.isEmpty) "empty" else "a URL")
          ),
        "CallStatus in the transcription callback"   ->
          callback.fold("no callback")(_.param("CallStatus").getOrElse("none")),
        "Digits in the redirected call requests"     ->
          (if (redirected.isEmpty) "no redirects"
           else redirected.map(_.param("Digits").getOrElse("none")).distinct.mkString(", "))
      )
    }
  }

  object OfAWord extends Transcription {
    override def name   = "transcription-of-a-word"
    override def title  = "A transcription of one word"
    override def caller = List(CallerStep.WaitForBeep, CallerStep.Say("Yes.", "yes.ogg"), CallerStep.Press('#'))
  }

  object OfSilence extends Transcription {
    override def name   = "transcription-of-silence"
    override def title  = "A transcription of silence"
    // Twilio ends a recording after 5 seconds of silence
    override def caller = List(CallerStep.WaitForBeep, CallerStep.Wait(4), CallerStep.Press('#'))
  }

  val all: List[Scenario] = List(OfASentence, OfAWord, OfSilence)
}
