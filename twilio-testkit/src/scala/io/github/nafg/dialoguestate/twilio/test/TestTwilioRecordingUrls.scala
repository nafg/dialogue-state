package io.github.nafg.dialoguestate.twilio.test

import io.github.nafg.dialoguestate.test.TestBlobUrls

import zio.NonEmptyChunk
import zio.http.*

/** Makes up URLs like those of Twilio's recordings: on `https://api.twilio.com`, and for an MP3, with `.mp3` added */
object TestTwilioRecordingUrls extends TestBlobUrls {
  private val recordingsUrl = url"https://api.twilio.com/2010-04-01/Accounts/AC1/Recordings"

  override protected def urlsFor(id: String): NonEmptyChunk[URL] =
    NonEmptyChunk(recordingsUrl / id, recordingsUrl / s"$id.mp3")
}
