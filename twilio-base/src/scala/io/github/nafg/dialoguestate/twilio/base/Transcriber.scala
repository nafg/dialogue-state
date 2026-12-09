package io.github.nafg.dialoguestate.twilio.base

import io.github.nafg.dialoguestate.twilio.base.StatusRoute.Params
import io.github.nafg.dialoguestate.{CallState, CallTree, StrictClient}

import zio.http.codec.HttpContentCodec
import zio.http.{Path, Response, Routes, URL}
import zio.{IO, Ref, Task, UIO, ZIO}

trait Transcriber[-A] {

  /** The text of `input`, made from the recording that answers `callTree`. If it fails or is interrupted, the recording
    * has no transcription.
    */
  def handle(input: A, callTree: CallTree.Record.Transcribed): Task[String]

  /** Turns a `B` into an `A` with `f`, then handles that */
  def contramap[B](f: B => A): Transcriber[B] = (input, callTree) => Transcriber.this.handle(f(input), callTree)

  /** Turns a `B` into an `A` with `f`, then handles that */
  def contramapZIO[B](f: B => Task[A]): Transcriber[B] =
    (input, callTree) => f(input).flatMap(Transcriber.this.handle(_, callTree))
}
object Transcriber {

  /** Downloads each recording with `client`, then has `transcriber` make the text from the response */
  def downloading(client: StrictClient)(transcriber: Transcriber[Response]): Transcriber[URL] =
    transcriber.contramapZIO(client.get)

  protected abstract class TranscribedStatusRoute[P <: StatusRoute.Params: HttpContentCodec](path: Path)
      extends StatusRoute[P, CallState.AwaitingTranscribedRecording](path, StatusRoute.StateType.TranscribedRecording) {
    def nested(prefix: Path): TranscribedStatusRoute[P] = new TranscribedStatusRoute[P](prefix ++ path) {
      override protected def handle(
        params: P,
        state: CallState.AwaitingTranscribedRecording
      ): ZIO[Any, String, Boolean] =
        TranscribedStatusRoute.this.handle(params, state)
    }
  }

  sealed trait StatusRoutes {
    def nested(prefix: Path): StatusRoutes = new StatusRoutes {
      override def recordingStatusRoute: TranscribedStatusRoute[Params.Recording]                    =
        StatusRoutes.this.recordingStatusRoute.nested(prefix)
      override def transcriptionStatusRouteOpt: Option[TranscribedStatusRoute[Params.Transcription]] =
        StatusRoutes.this.transcriptionStatusRouteOpt.map(_.nested(prefix))
    }

    protected abstract class RecordingStatusRoute
        extends TranscribedStatusRoute[StatusRoute.Params.Recording](Path.root / "recordingStatusCallbackTranscribed") {
      protected def handle(recordingUrl: URL, state: CallState.AwaitingTranscribedRecording): UIO[Boolean]

      final override protected def handle(
        params: StatusRoute.Params.Recording,
        state: CallState.AwaitingTranscribedRecording
      ): IO[String, Boolean] =
        params.completedUrl.flatMap {
          case None      => state.recording.url.fail("Recording failed. Please try again.")
          case Some(url) => state.recording.url.succeed(url) *> handle(url, state)
        }
    }

    def recordingStatusRoute: TranscribedStatusRoute[StatusRoute.Params.Recording]
    def transcriptionStatusRouteOpt: Option[TranscribedStatusRoute[StatusRoute.Params.Transcription]]

    final def routes(callStates: Ref[Map[String, CallState]]): Routes[Any, Nothing] =
      recordingStatusRoute.route(callStates).toRoutes ++
        Routes.fromIterable(transcriptionStatusRouteOpt.map(_.route(callStates)))
  }
  object StatusRoutes       {
    object BuiltIn extends StatusRoutes {
      object recordingStatusRoute extends RecordingStatusRoute {
        override protected def handle(recordingUrl: URL, state: CallState.AwaitingTranscribedRecording): UIO[Boolean] =
          ZIO.succeed(false)
      }

      private object transcriptionStatusRoute
          extends TranscribedStatusRoute[StatusRoute.Params.Transcription](Path.root / "transcriptionStatusCallback") {
        override protected def handle(
          params: StatusRoute.Params.Transcription,
          state: CallState.AwaitingTranscribedRecording
        ): UIO[Boolean] =
          state.text.succeed(params.completedText)
      }

      override def transcriptionStatusRouteOpt: Option[TranscribedStatusRoute[StatusRoute.Params.Transcription]] =
        Some(transcriptionStatusRoute)
    }

    implicit class Custom(transcriber: Transcriber[URL]) extends StatusRoutes {
      object recordingStatusRoute extends RecordingStatusRoute {
        // The promise gets a value however the transcription ends, even if the provider gives up on this request,
        // and it is interrupted: the call awaits that promise, and the recording exists either way.
        override protected def handle(recordingUrl: URL, state: CallState.AwaitingTranscribedRecording): UIO[Boolean] =
          ZIO.uninterruptibleMask { restore =>
            restore(transcriber.handle(recordingUrl, state.callTree))
              .foldCauseZIO(
                cause => ZIO.logErrorCause("Transcription failed", cause).as(Option.empty[String]),
                text => ZIO.some(text)
              )
              .flatMap(state.text.succeed(_))
          }
      }

      override def transcriptionStatusRouteOpt: None.type = None
    }
  }
}
