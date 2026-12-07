package io.github.nafg.dialoguestate.twilio.base

import io.github.nafg.dialoguestate.{CallState, CallTree, RecordingResult}

import zio.http.codec.HttpContentCodec
import zio.http.{Path, Routes, URL}
import zio.{IO, Ref, Task, UIO, ZIO}

/** How a server's `CallTree.Record.Transcribed` recordings are transcribed */
sealed trait Transcriber {
  def statusRoutes(rootPath: Path): Transcriber.StatusRoutes
}
object Transcriber       {
  sealed trait StatusRoutes {
    abstract class TranscribedStatusRoute[P <: StatusRoute.Params: HttpContentCodec](path: Path)
        extends StatusRoute[P, CallState.AwaitingTranscribedRecording](path, StatusRoute.StateType.TranscribedRecording)

    abstract class RecordingStatusRoute(rootPath: Path)
        extends TranscribedStatusRoute[StatusRoute.Params.Recording](rootPath / "recordingStatusCallbackTranscribed") {
      protected def handle(recordingUrl: URL, state: CallState.AwaitingTranscribedRecording): UIO[Boolean]

      final override protected def handle(
        params: StatusRoute.Params.Recording,
        state: CallState.AwaitingTranscribedRecording
      ): IO[String, Boolean] =
        params.completedUrl.flatMap {
          case None      => state.data.fail("Recording failed. Please try again.")
          case Some(url) => handle(url, state)
        }
    }

    def recordingStatusRoute: TranscribedStatusRoute[StatusRoute.Params.Recording]
    def transcriptionStatusRouteOpt: Option[TranscribedStatusRoute[StatusRoute.Params.Transcription]]

    final def routes(callStates: Ref[Map[String, CallState]]): Routes[Any, Nothing] =
      recordingStatusRoute.route(callStates).toRoutes ++
        Routes.fromIterable(transcriptionStatusRouteOpt.map(_.route(callStates)))
  }

  /** The provider (Twilio or Telnyx) transcribes them */
  case object BuiltIn extends Transcriber {
    override def statusRoutes(rootPath: Path): StatusRoutes = new StatusRoutes {
      object recordingStatusRoute extends RecordingStatusRoute(rootPath) {
        override protected def handle(recordingUrl: URL, state: CallState.AwaitingTranscribedRecording): UIO[Boolean] =
          ZIO.succeed(false)
      }

      private object transcriptionStatusRoute
          extends TranscribedStatusRoute[StatusRoute.Params.Transcription](rootPath / "transcriptionStatusCallback") {
        override protected def handle(
          params: StatusRoute.Params.Transcription,
          state: CallState.AwaitingTranscribedRecording
        ): UIO[Boolean] =
          state.data.succeed(RecordingResult.Data.Transcribed(params.recordingUrl, params.completedText))
      }

      override def transcriptionStatusRouteOpt: Option[TranscribedStatusRoute[StatusRoute.Params.Transcription]] =
        Some(transcriptionStatusRoute)
    }
  }

  /** The application transcribes them itself, instead of the provider */
  trait Custom extends Transcriber {
    final override def statusRoutes(rootPath: Path): StatusRoutes = new StatusRoutes {
      object recordingStatusRoute extends RecordingStatusRoute(rootPath) {
        // The promise gets a value however the transcription ends, even if the provider gives up on this request,
        // and it is interrupted: the call awaits that promise, and the recording exists either way.
        override protected def handle(recordingUrl: URL, state: CallState.AwaitingTranscribedRecording): UIO[Boolean] =
          ZIO.uninterruptibleMask { restore =>
            restore(transcribe(recordingUrl, state.callTree))
              .foldCauseZIO(
                cause => ZIO.logErrorCause("Transcription failed", cause).as(Option.empty[String]),
                text => ZIO.some(text)
              )
              .flatMap(text => state.data.succeed(RecordingResult.Data.Transcribed(recordingUrl, text)))
          }
      }

      override def transcriptionStatusRouteOpt: None.type = None
    }

    /** The text of the recording at `recordingUrl`, which answers `callTree`. If it fails or is interrupted, the
      * recording has no transcription.
      */
    protected def transcribe(recordingUrl: URL, callTree: CallTree.Record.Transcribed): Task[String]
  }
}
