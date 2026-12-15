package io.github.nafg.dialoguestate.probes

import io.github.nafg.dialoguestate.probes.Scenario.sentence
import io.github.nafg.dialoguestate.{CallInfo, CallTree, RecordingResult}

import zio.ZIO
import zio.http.{Status, URL}

/** Whether the provider sends a recording's status callback again, when the app answers it with an error */
sealed trait Retries extends Scenario {
  def status: Status

  override def appDescription                         =
    s"The app asks for a recording that # ends, and answers its status callback with ${status.code}."
  override def callTree(address: URL, call: CallInfo) = CallTree.Say("Please answer") &: Retries.record
  override def caller                                 =
    List(CallerStep.WaitForBeep, sentence, CallerStep.Press('#'), CallerStep.Wait(3), CallerStep.HangUp)
  override def watchSeconds                           = 60

  override def refusal(request: ProviderRequest) =
    Option.when(request.path.startsWith("/recordingStatusCallback"))(status)

  override def facts(call: ObservedCall) = {
    val callbacks = call.requests.filter(_.path.startsWith("/recordingStatusCallback"))
    // The run may watch for longer, for other scenarios
    val inWindow  = callbacks.headOption.fold(0)(first =>
      callbacks.count(callback => !callback.at.isAfter(first.at.plusSeconds(watchSeconds)))
    )
    List(s"Recording status callbacks in the $watchSeconds seconds from the first" -> inWindow.toString)
  }
}

object Retries {
  private object record extends CallTree.Record {
    override def handle(recordingUrl: URL, terminator: Option[RecordingResult.Terminator]): CallTree.Callback =
      ZIO.succeed(CallTree.Say("Thank you"))
  }

  object AfterNotFound extends Retries {
    override def status = Status.NotFound
    override def name   = "retries-after-not-found"
    override def title  = "A status callback answered with 404"
  }

  object AfterServerError extends Retries {
    override def status = Status.InternalServerError
    override def name   = "retries-after-server-error"
    override def title  = "A status callback answered with 500"
  }

  val all: List[Scenario] = List(AfterNotFound, AfterServerError)
}
