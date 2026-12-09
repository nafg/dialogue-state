package io.github.nafg.dialoguestate.twilio

import io.github.nafg.dialoguestate.{RequestAspect, StrictClient}

import zio.ZLayer
import zio.http.*

/** Builds a [[StrictClient]] for a Twilio account's recordings, which Twilio requires credentials for */
object TwilioRecordingsClient {
  private val twilioApi = url"https://api.twilio.com"

  /** The credentials are only sent to `https://api.twilio.com`. A request for any other URL fails with
    * [[RequestAspect.AuthorizationOnlyTo.Error]] and isn't sent.
    */
  def recordingsClient(client: Client, credentials: TwilioCredentials): StrictClient =
    StrictClient((client @@ RequestAspect.AuthorizationOnlyTo(twilioApi)).addHeader(credentials.authorization))

  /** [[recordingsClient]], with the `Client` and credentials from the environment */
  val layer: ZLayer[Client & TwilioCredentials, Nothing, StrictClient] = ZLayer.fromFunction(recordingsClient _)
}
