package io.github.nafg.dialoguestate.twilio.base

import zio.http.*
import zio.test.*

object StatusRouteTest extends ZIOSpecDefault {
  override def spec: Spec[Any, Any] =
    suite("StatusRoute.Params")(test("a transcription is understood with an empty RecordingUrl, as Telnyx sends it") {
      val form    = "CallSid=CA0001&RecordingUrl=&TranscriptionStatus=completed&TranscriptionText=hello"
      val request =
        Request
          .post(URL.root, Body.fromString(form))
          .addHeader(Header.ContentType(MediaType.application.`x-www-form-urlencoded`))
      for {
        params <- StatusRoute.Params.Transcription.httpContentCodec.decodeRequest(request)
      } yield assertTrue(
        params == StatusRoute.Params.Transcription("CA0001", StatusRoute.Params.Outcome.Completed, Some("hello"))
      )
    })
}
