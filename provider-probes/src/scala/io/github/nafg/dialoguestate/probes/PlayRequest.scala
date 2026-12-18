package io.github.nafg.dialoguestate.probes

import io.github.nafg.dialoguestate.{CallInfo, CallTree}

import zio.http.*

/** Whether Twilio signs its request for a file that the app plays from its own server */
object PlayRequest extends Scenario {
  private val signatureHeader = "X-Twilio-Signature"

  private val tone = Wav.tone(440, 1)

  override def name           = "play-request-signature"
  override def title          = "A file to play from the app's own server"
  override def appDescription = "The app plays a file that it serves itself, and says something."

  override def callTree(address: URL, call: CallInfo) =
    CallTree.Play((address / "clip.wav").addQueryParam("CallSid", call.callId)) &: CallTree.Say("Goodbye")

  override def routes =
    Routes(
      Method.ANY / "clip.wav" -> Handler.fromResponse(
        Response(
          headers = Headers("content-type", "audio/wav") ++ Headers("cache-control", "no-store"),
          body = Body.fromArray(tone)
        )
      )
    )

  override def caller = List(CallerStep.Wait(8), CallerStep.HangUp)

  /** Whether `requests` have the signature header */
  private def signed(requests: Seq[ProviderRequest]) =
    if (requests.isEmpty) "no requests"
    else requests.map(r => if (r.headers.hasHeader(signatureHeader)) "yes" else "no").distinct.mkString(", ")

  override def facts(call: ObservedCall) = {
    val (fileRequests, otherRequests)                          = call.requests.partition(_.path == "/clip.wav")
    List(
      "Requests for the file"                          -> fileRequests.size.toString,
      s"$signatureHeader on the requests for the file" -> signed(fileRequests),
      s"$signatureHeader on the other requests"        -> signed(otherRequests),
      "Headers of the requests for the file"           ->
        fileRequests.map(_.headers.toList.map(_.headerName.toLowerCase).sorted.mkString(", ")).distinct.mkString("; ")
    )
  }
}
