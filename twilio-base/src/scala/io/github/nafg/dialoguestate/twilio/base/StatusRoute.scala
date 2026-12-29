package io.github.nafg.dialoguestate.twilio.base

import java.util.UUID

import scala.reflect.ClassTag

import io.github.nafg.dialoguestate.CallState

import zio.http.*
import zio.http.codec.{HttpContentCodec, PathCodec}
import zio.http.endpoint.{AuthType, Endpoint}
import zio.schema.annotation.fieldName
import zio.schema.{DeriveSchema, Schema}
import zio.{IO, Ref, ZIO}

abstract class StatusRoute[ParamsType <: StatusRoute.Params: HttpContentCodec, StateType <: CallState](
  path: Path,
  stateType: StatusRoute.StateType[StateType]
) {
  protected def handle(params: ParamsType, state: StateType): ZIO[Any, String, Boolean]

  private val pathCodec = PathCodec(path.encode) / PathCodec.uuid("recordingId")

  /** Where the provider should post statuses about `recording` */
  def callbackUrl(recording: CallState.PendingRecording): URL =
    URL(pathCodec.format(recording.id).fold(sys.error, identity))

  private def endpoint: Endpoint[UUID, (UUID, ParamsType), String, String, AuthType.None] =
    Endpoint(RoutePattern.POST / pathCodec)
      .in[ParamsType]
      .out[String]
      .outError[String](Status.NotFound)

  /** Serves this endpoint. Each status received is passed to `handle`, along with the state of the status's call in
    * `callsStates`. Responds 404 with the failure message if that call is unknown, isn't waiting for the recording that
    * the status is about, or `handle` fails.
    */
  def route(callsStates: Ref[Map[String, CallState]]): Route[Any, Nothing] =
    endpoint.implement { case (recordingId, params) =>
      val sid = params.callSid
      for {
        states    <- callsStates.get
        maybeState = states.get(sid)
        _         <- ZIO.logDebug(s"Call $sid state: $maybeState")
        callState <- ZIO.getOrFailWith(s"Call $sid not found")(maybeState)
        state     <- stateType.extractZIO(sid, recordingId, callState)
        updated   <- handle(params, state)
      } yield s"updated=$updated"
    }
}

object StatusRoute {

  /** The parameters a provider posts to a status endpoint */
  sealed trait Params {
    def callSid: String
  }
  object Params       {
    sealed trait Outcome
    object Outcome {
      case object Completed extends Outcome
      case object Failed    extends Outcome
      case object Absent    extends Outcome

      // If every required field could be an empty string, a form with one missing would be read as all empty strings,
      // instead of being rejected.
      implicit val schema: Schema[Outcome] =
        Schema[String].transformOrFail(
          {
            case "completed" => Right(Completed)
            case "failed"    => Right(Failed)
            case "absent"    => Right(Absent)
            case other       => Left(s"Unknown status: '$other'")
          },
          {
            case Completed => Right("completed")
            case Failed    => Right("failed")
            case Absent    => Right("absent")
          }
        )
    }

    private def decodeUrl(string: String): Either[String, URL] =
      URL.decode(string).left.map(_.getMessage).filterOrElse(_.isAbsolute, s"Not an absolute URL: '$string'")

    case class Recording(
      @fieldName("CallSid") callSid: String,
      @fieldName("RecordingStatus") outcome: Outcome,
      @fieldName("RecordingUrl") url: Option[String]
    ) extends Params {

      /** Where the recording is, or what to tell the caller if it didn't complete, whatever its `url`. Fails if it
        * completed and its `url` isn't a valid one.
        */
      def completedUrl: IO[String, Either[String, URL]] =
        outcome match {
          case Outcome.Completed => ZIO.fromEither(decodeUrl(url.getOrElse(""))).asRight
          case Outcome.Failed    => ZIO.left("Recording failed. Please try again.")
          case Outcome.Absent    => ZIO.left("We didn't hear anything. Please try again.")
        }
    }
    object Recording {
      implicit val schema: Schema[Recording]                     = DeriveSchema.gen[Recording]
      implicit val httpContentCodec: HttpContentCodec[Recording] = HttpContentCodec.form.only[Recording]
    }

    case class Transcription(
      @fieldName("CallSid") callSid: String,
      @fieldName("TranscriptionStatus") outcome: Outcome,
      @fieldName("TranscriptionText") text: Option[String]
    ) extends Params {

      /** `None` unless the transcription completed, whatever its `text` */
      def completedText: Option[String] = text.filter(_ => outcome == Outcome.Completed)
    }
    object Transcription {
      implicit val schema: Schema[Transcription]                     = DeriveSchema.gen[Transcription]
      implicit val httpContentCodec: HttpContentCodec[Transcription] = HttpContentCodec.form.only[Transcription]
    }
  }

  /** The state a call must be awaiting, for a status endpoint to handle a status about it */
  sealed abstract class StateType[A <: CallState: ClassTag](
    val noun: String,
    recording: A => CallState.PendingRecording
  ) {
    def extractZIO(sid: String, recordingId: UUID, callState: CallState): IO[String, A] =
      callState match {
        case state: A if recording(state).id == recordingId => ZIO.succeed(state)
        case _ => ZIO.fail(s"Call $sid was not awaiting $noun $recordingId")
      }
  }
  object StateType {
    case object Recording extends StateType[CallState.AwaitingRecording]("recording", _.recording)
    case object TranscribedRecording
        extends StateType[CallState.AwaitingTranscribedRecording]("transcribed recording", _.recording)
  }
}
