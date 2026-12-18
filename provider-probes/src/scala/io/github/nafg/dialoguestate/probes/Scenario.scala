package io.github.nafg.dialoguestate.probes

import java.time.{Duration, Instant}

import io.github.nafg.dialoguestate.{CallInfo, CallTree}

import zio.http.{Headers, Routes, URL}

/** One thing the caller does. Waiting for something the caller hears, rather than for some time, makes a step happen at
  * the same point in the call every time.
  */
enum CallerStep(val description: String) {
  case WaitForBeep extends CallerStep("waits for the beep")

  /** Stays silent */
  case Wait(seconds: Double)
      extends CallerStep(s"waits ${BigDecimal(seconds).bigDecimal.stripTrailingZeros.toPlainString} seconds")

  /** Plays `clip`, a file in `provider-probes/clips` that says `text` */
  case Say(text: String, clip: String) extends CallerStep(s"says \"$text\"")
  case Press(key: Char)                extends CallerStep(s"presses $key")
  case HangUp                          extends CallerStep("hangs up")
}

/** A request that the provider made to the app */
final case class ProviderRequest(at: Instant, path: String, params: Map[String, String], headers: Headers) {
  def param(name: String): Option[String] = params.get(name)
}

/** A stretch of sound that the caller heard, of at least 0.2 s
  *
  * @param pitch
  *   its frequency in Hz, if it was one steady tone
  */
final case class Heard(start: Instant, end: Instant, pitch: Option[Int]) {
  def seconds: Double = Duration.between(start, end).toMillis / 1000.0

  /** Whether it was a tone of about `hz` */
  def isTone(hz: Int): Boolean = pitch.exists(pitch => (pitch - hz).abs <= 30)
}

/** An error or warning that the provider logged for a call
  *
  * @param url
  *   the address that it is about, if it says
  */
final case class ProviderAlert(code: String, message: String, url: Option[String]) {
  override def toString = s"$code $message"
}

/** What happened in one call
  *
  * @param requests
  *   the provider's requests, in the order they came
  * @param steps
  *   when the caller started each step
  * @param heard
  *   what the caller heard, in order
  * @param alerts
  *   the errors and warnings that the provider logged for the call, in order, or None if the provider has none to check
  */
final case class ObservedCall(
  requests: Vector[ProviderRequest],
  steps: Vector[(Instant, CallerStep)],
  heard: Vector[Heard],
  alerts: Option[List[ProviderAlert]]
) {
  def started(step: CallerStep): Option[Instant] = steps.collectFirst { case (at, `step`) => at }

  def callRequestsAfter(step: CallerStep): Vector[ProviderRequest] =
    started(step).fold(Vector.empty)(at => requests.filter(r => r.path == "/call" && r.at.isAfter(at)))

  def recordingStatusCallback: Option[ProviderRequest] = requests.find(_.path.startsWith("/recordingStatusCallback"))

  def transcriptionCallback: Option[ProviderRequest] = requests.find(_.path.startsWith("/transcriptionStatusCallback"))
}

/** A call to make: what the app does, what the caller does, and the facts to read off the call */
trait Scenario {

  /** Names the scenario on the command line and in the results */
  def name: String
  def title: String

  /** What the app does, for the report. What the caller does is described from `caller`. */
  def appDescription: String

  /** @param address
    *   the public address of the probe's server, which also serves `routes`
    */
  def callTree(address: URL, call: CallInfo): CallTree

  /** Routes the app serves besides the call's, for the call tree to send the provider to. A request to one is recorded
    * as the call's if it has the call's `CallSid`.
    */
  def routes: Routes[Any, Nothing] = Routes.empty

  def caller: List[CallerStep]

  /** How long to go on watching for requests after the last call, for callbacks that come late */
  def watchSeconds: Int = 15

  /** A status to answer `request` with, instead of the app's answer */
  def refusal(request: ProviderRequest): Option[zio.http.Status] = None

  /** Each fact's name, and what this call showed */
  def facts(call: ObservedCall): List[(String, String)]
}

object Scenario {

  /** The seconds from `from` to `to`, to a tenth, or that one of them didn't happen */
  def seconds(from: Option[Instant], to: Option[Instant]): String =
    (from, to) match {
      case (Some(from), Some(to)) => f"${math.round(Duration.between(from, to).toMillis / 100.0) / 10.0}%.1f s"
      case _                      => "didn't happen"
    }

  val sentence: CallerStep.Say =
    CallerStep.Say("The weather is very nice today, so I am going for a walk in the park.", "weather.ogg")

  val all: List[Scenario] =
    RecordingEnded.all ++ Transcription.all ++ MissingFile.all ++ Retries.all ++ (PlayRequest :: FileFormat.all)
}
