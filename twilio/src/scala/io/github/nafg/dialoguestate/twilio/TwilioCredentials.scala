package io.github.nafg.dialoguestate.twilio

import zio.Config
import zio.http.Header

/** A Twilio account's API credentials */
case class TwilioCredentials(accountSid: String, authToken: Config.Secret) {

  /** Basic authentication with these credentials */
  def authorization: Header.Authorization =
    Header.Authorization.Basic(username = accountSid, password = authToken)
}
object TwilioCredentials {

  /** Reads `accountSid` and `authToken` */
  implicit val config: Config[TwilioCredentials] =
    (Config.string("accountSid") ++ Config.secret("authToken")).map { case (accountSid, authToken) =>
      TwilioCredentials(accountSid, authToken)
    }
}
