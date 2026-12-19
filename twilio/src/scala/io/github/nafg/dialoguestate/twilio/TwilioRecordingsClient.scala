package io.github.nafg.dialoguestate.twilio

import io.github.nafg.dialoguestate.{RequestAspect, StrictClient}

import zio.ZLayer
import zio.http.*

/** Builds a [[StrictClient]] for a Twilio account's recordings, which Twilio requires credentials for */
object TwilioRecordingsClient {

  /** Twilio's API in its default region, US1 */
  val defaultApiOrigin: URL = url"https://api.twilio.com"

  /** The credentials are only sent to `apiOrigin`. A request for any other origin fails with
    * [[RequestAspect.AuthorizationOnlyTo.Error]] and isn't sent.
    *
    * @param apiOrigin
    *   Twilio's API in the account's region. Other regions have their own hosts, such as
    *   `https://api.dublin.ie1.twilio.com`, and their own credentials.
    */
  def recordingsClient(
    client: Client,
    credentials: TwilioCredentials,
    apiOrigin: URL = defaultApiOrigin
  ): StrictClient =
    StrictClient((client @@ RequestAspect.AuthorizationOnlyTo(apiOrigin)).addHeader(credentials.authorization))

  /** [[recordingsClient]], with the `Client` and credentials from the environment */
  def layer(apiOrigin: URL = defaultApiOrigin): ZLayer[Client & TwilioCredentials, Nothing, StrictClient] =
    ZLayer.fromFunction(recordingsClient(_: Client, _: TwilioCredentials, apiOrigin))
}
