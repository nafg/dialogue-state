package io.github.nafg.dialoguestate.probes

import java.nio.file.Files
import java.time.Duration

import io.github.nafg.dialoguestate.{CallInfo, CallTree}

import zio.ZIO
import zio.http.*

/** Whether the provider plays a file of some format, served with some Content-Type. The file, in
  * `provider-probes/files`, is a tone of 440 Hz for 4 seconds. A WAV file of a tone of 880 Hz after it shows whether
  * the call goes on.
  */
sealed abstract class FileFormat(file: String, format: String, contentType: String) extends Scenario {
  override def name           = s"play-$file-as-${contentType.replace('/', '-')}".replace('.', '-')
  override def title          = s"A file to play: $format, served as $contentType"
  override def appDescription =
    s"The app plays $format of a tone of 440 Hz for 4 seconds, served as $contentType, then a WAV file of a tone of " +
      "880 Hz, and waits 15 seconds."

  override def callTree(address: URL, call: CallInfo) =
    CallTree.Play((address / name / file).addQueryParam("CallSid", call.callId)) &:
      CallTree.Play((address / name / "next.wav").addQueryParam("CallSid", call.callId)) &:
      CallTree.Pause(Duration.ofSeconds(15))

  private def response(contentType: String, bytes: Array[Byte]) =
    Response(headers = Headers("content-type", contentType), body = Body.fromArray(bytes))

  override def routes =
    Routes(
      Method.ANY / name / file       -> Handler.fromZIO(
        ZIO
          .attemptBlocking(Files.readAllBytes(java.nio.file.Path.of("provider-probes", "files", file)))
          .orDie
          .map(response(contentType, _))
      ),
      Method.ANY / name / "next.wav" -> Handler.fromResponse(response("audio/wav", Wav.tone(880, 1)))
    )

  override def caller = List(CallerStep.Wait(10), CallerStep.HangUp)

  private def seconds(heard: Seq[Heard]) =
    if (heard.isEmpty) "none" else f"${math.round(heard.map(_.seconds).sum * 10) / 10.0}%.1f s"

  override def facts(call: ObservedCall) = {
    val (beforeNext, fromNext)                 = call.heard.span(!_.isTone(880))
    List(
      "The file's tone (440 Hz)"                 -> seconds(call.heard.filter(_.isTone(440))),
      "Other sound before the next file's tone"  -> seconds(beforeNext.filterNot(_.isTone(440))),
      "The next file's tone (880 Hz)"            -> (if (fromNext.isEmpty) "not heard" else "heard"),
      "The call ended before the caller hung up" -> (if (call.started(CallerStep.HangUp).isEmpty) "yes" else "no"),
      "Alerts about the file"                    -> call.alerts.fold("not checked") { alerts =>
        val aboutFile = alerts.filter(_.url.exists(_.contains(s"/$name/$file")))
        // Sorted, because alerts logged in the same second come in no fixed order
        if (aboutFile.isEmpty) "none" else aboutFile.map(_.toString).distinct.sorted.mkString("; ")
      }
    )
  }
}

object FileFormat {
  private val m4a = "an .m4a file (AAC in MP4)"

  object Mp3       extends FileFormat("tone.mp3", "an MP3 file (the control)", "audio/mpeg")
  object M4aAsMp4  extends FileFormat("tone.m4a", m4a, "audio/mp4")
  object M4aAsXM4a extends FileFormat("tone.m4a", m4a, "audio/x-m4a")
  object M4aAsMpeg extends FileFormat("tone.m4a", m4a, "audio/mpeg")

  val all: List[Scenario] = List(Mp3, M4aAsMp4, M4aAsXM4a, M4aAsMpeg)
}
