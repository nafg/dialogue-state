package io.github.nafg.dialoguestate.probes

import io.github.nafg.dialoguestate.{CallInfo, CallTree}

import zio.ZIO
import zio.http.URL

/** What the provider does when a file it is told to play doesn't exist, in a menu, with a control where it does */
sealed trait MissingFile extends Scenario {
  def message: CallTree.NoContinuation

  override def callTree(address: URL, call: CallInfo) =
    new CallTree.Gather(actionOnEmptyResult = true, timeout = 3) {
      override def message = MissingFile.this.message
      override def handle  = digits => ZIO.succeed(CallTree.Say(s"You pressed $digits"))
    }

  override def caller = List(CallerStep.Wait(10), CallerStep.HangUp)

  override def facts(call: ObservedCall) =
    List(
      "Call requests after the first"            -> (call.requests.count(_.path == "/call") - 1).toString,
      "The call ended before the caller hung up" -> (if (call.started(CallerStep.HangUp).isEmpty) "yes" else "no")
    )
}

object MissingFile {
  private val missing = URL.decode("https://demo.twilio.com/does-not-exist.mp3").toOption.get

  object Missing extends MissingFile {
    override def name           = "missing-file-in-a-menu"
    override def title          = "A menu with a file to play that doesn't exist"
    override def appDescription =
      "The app asks for a key, by saying something and playing a file that doesn't exist, and goes on after 3 seconds " +
        "without one."
    override def message        = CallTree.Say("Press a key") &: CallTree.Play(missing)
  }

  object Control extends MissingFile {
    override def name           = "missing-file-in-a-menu-control"
    override def title          = "A menu with a file to play that doesn't exist: the control, without the file"
    override def appDescription =
      "The app asks for a key, by saying something, and goes on after 3 seconds without one."
    override def message        = CallTree.Say("Press a key")
  }

  val all: List[Scenario] = List(Missing, Control)
}
