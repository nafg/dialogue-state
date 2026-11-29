package io.github.nafg.dialoguestate.twilio.base

import scala.reflect.ClassTag

import io.github.nafg.dialoguestate.{
  CallInfo,
  CallState,
  CallStateServer,
  CallTree,
  DTMF,
  RecordingResult,
  RequestVerificationMiddlewareService,
  RichRequest
}

import scalatags.Text
import zio.http.*
import zio.http.codec.*
import zio.http.endpoint.{AuthType, Endpoint}
import zio.schema.Schema
import zio.{IO, Promise, Ref, UIO, ZIO}

abstract class TwilioBaseCallStateServer(
  rootPath: Path,
  mainCallTree: CallTree.Callback,
  voice: Voice,
  requestVerificationMiddlewareService: RequestVerificationMiddlewareService
) extends CallStateServer(rootPath, mainCallTree, requestVerificationMiddlewareService) {

  protected val untranscribedRecordingStatusRoute =
    new TwilioBaseCallStateServer.StatusRoute.UntranscribedRecordingStatusRoute(
      rootPath / "recordingStatusCallbackUntranscribed"
    )
  protected val transcribedRecordingStatusRoute   =
    new TwilioBaseCallStateServer.StatusRoute.TranscribedRecordingStatusRoute(
      rootPath / "recordingStatusCallbackTranscribed"
    )
  protected val transcriptionStatusRoute          =
    new TwilioBaseCallStateServer.StatusRoute.TranscriptionStatusRoute(rootPath / "transcriptionStatusCallback")

  override type CallsStates = CallsStatesBase

  override protected def makeCallsStates: ZIO[Any, Nothing, CallsStates] =
    for {
      statesRef <- Ref.make(Map.empty[String, CallState])
    } yield new CallsStatesBase {
      override val states = statesRef
    }

  protected def polyglotResponse(nodes: List[Node], callInfo: CallInfo): Text.TypedTag[String]

  override protected def gatherResult(queryParams: QueryParams): Option[String] =
    queryParams.getAll("Digits").headOption

  protected case class Result(nodes: List[Node], nextCallState: Option[CallState] = None) extends ResultBase {
    override def response(callInfo: CallInfo): Response =
      Response
        .text(polyglotResponse(nodes, callInfo).render)
        .copy(headers = Headers(Header.ContentType(MediaType.text.html)))

    def concat(that: Result) = Result(this.nodes ++ that.nodes, that.nextCallState)
  }

  override protected def errorResult(message: String): Result =
    Result(List(Node.Say(message, voice), Node.Redirect(baseUrl)))

  protected def callInfo(request: Request) =
    for {
      params <- request.allParams
      callId <- params.queryZIO[String]("CallSid")
      from   <- params.queryZIO[String]("From")
      to     <- params.queryZIO[String]("To")
    } yield CallInfo(callId = callId, from = from, to = to)

  protected def toNodes(noCont: CallTree.NoContinuation): List[Node.Gather.Child & Node.Pay.Prompt.Child] =
    noCont match {
      case CallTree.Pause(length)                      => List(Node.Pause(length.toSeconds.toInt))
      case CallTree.Say(text)                          => List(Node.Say(text, voice))
      case CallTree.Play(url)                          => List(Node.Play(url))
      case CallTree.Sequence.NoContinuationOnly(elems) => elems.flatMap(toNodes)
    }

  protected def toNode(record: CallTree.Record.Transcribed) =
    Node.Record(
      finishOnKey = record.finishOnKey,
      maxLength = record.maxLength.map(_.toSeconds.toInt),
      silenceTimeout = record.silenceTimeout.map(_.toSeconds.toInt),
      recordingStatusCallback = URL(transcribedRecordingStatusRoute.path),
      transcribeCallback = Some(URL(transcriptionStatusRoute.path))
    )

  protected def toNode(pay: CallTree.Pay): Node.Pay

  override protected def interpretTree(callTree: CallTree): UIO[Result] =
    callTree match {
      case noCont: CallTree.NoContinuation              => ZIO.succeed(Result(toNodes(noCont)))
      case gather: CallTree.Gather.Base                 =>
        val node =
          Node.Gather(
            actionOnEmptyResult = gather.actionOnEmptyResult,
            finishOnKey = gather.finishOnKey.toOption,
            numDigits = gather.numDigits.toOption,
            timeout = gather.timeout
          )(toNodes(gather.message)*)
        ZIO.succeed(Result(List(node), Some(CallState.AwaitingDigits(gather))))
      case record: CallTree.Record                      =>
        val node =
          Node.Record(
            finishOnKey = record.finishOnKey,
            maxLength = record.maxLength.map(_.toSeconds.toInt),
            silenceTimeout = record.silenceTimeout.map(_.toSeconds.toInt),
            recordingStatusCallback = URL(untranscribedRecordingStatusRoute.path),
            transcribeCallback = None
          )
        for {
          promise <- Promise.make[String, RecordingResult.Data.Untranscribed]
        } yield Result(List(node), Some(CallState.AwaitingRecording(record, promise)))
      case record: CallTree.Record.Transcribed          =>
        for {
          promise <- Promise.make[String, RecordingResult.Data.Transcribed]
        } yield Result(List(toNode(record)), Some(CallState.AwaitingTranscribedRecording(record, promise)))
      case pay: CallTree.Pay                            =>
        ZIO.succeed(Result(List(toNode(pay)), Some(CallState.AwaitingPayment(pay))))
      case sequence: CallTree.Sequence.WithContinuation =>
        ZIO.foldLeft(sequence.elems)(Result(Nil)) { case (result, tree) =>
          interpretTree(tree).map(result.concat)
        }
    }

  private def recordingResultFromPromise[A <: RecordingResult.Data](
    queryParams: QueryParams,
    promise: Promise[String, A]
  ): IO[String, RecordingResult[A]] =
    for {
      data      <- promise.await
      terminator = queryParams.getAll("Digits").headOption.flatMap {
                     case "hangup" => Some(RecordingResult.Terminator.Hangup)
                     case other    => DTMF.all.find(_.toString == other).map(RecordingResult.Terminator.Key.apply)
                   }
    } yield RecordingResult(data, terminator)

  override protected def recordingResult(
    queryParams: QueryParams,
    promise: Promise[String, RecordingResult.Data.Untranscribed]
  ): IO[String, RecordingResult.Untranscribed] =
    recordingResultFromPromise(queryParams, promise)

  override protected def transcribedRecordingResult(
    queryParams: QueryParams,
    promise: Promise[String, RecordingResult.Data.Transcribed]
  ): IO[String, RecordingResult.Transcribed] =
    recordingResultFromPromise(queryParams, promise)

  override protected def verifiedEndpoints(callsStates: CallsStates) =
    super.verifiedEndpoints(callsStates) ++
      Routes(
        untranscribedRecordingStatusRoute.route(callsStates.states),
        transcribedRecordingStatusRoute.route(callsStates.states),
        transcriptionStatusRoute.route(callsStates.states)
      )
}
object TwilioBaseCallStateServer {
  abstract class StatusRoute[ParamsType <: StatusRoute.Params: HttpContentCodec, StateType <: CallState](
    val path: Path,
    stateType: StatusRoute.StateType[StateType]
  ) {
    def handle(params: ParamsType, state: StateType): ZIO[Any, String, Boolean]

    private def endpoint: Endpoint[Unit, ParamsType, String, String, AuthType.None] =
      Endpoint(RoutePattern.POST / path.encode)
        .in[ParamsType]
        .out[String]
        .outError[String](Status.NotFound)

    /** Serves this endpoint. Each status received is passed to `handle`, along with the state of the status's call in
      * `callsStates`. Responds 404 with the failure message if that call is unknown, isn't in the state this endpoint
      * expects, or `handle` fails.
      */
    def route(callsStates: Ref[Map[String, CallState]]): Route[Any, Nothing] =
      endpoint.implement { params =>
        val sid = params.callSid
        for {
          states    <- callsStates.get
          maybeState = states.get(sid)
          _         <- ZIO.logDebug(s"Call $sid state: $maybeState")
          callState <- ZIO.getOrFailWith(s"Call $sid not found")(maybeState)
          state     <- stateType.extractZIO(sid, callState)
          updated   <- handle(params, state)
        } yield s"updated=$updated"
      }
  }
  object StatusRoute {
    private implicit val queryParamsFromStringSchema: Schema[QueryParams] =
      Schema[String]
        .transformOrFail[Form](
          s => Form.fromURLEncoded(s, Charsets.Http).left.map(_.message),
          form => Right(form.urlEncoded)
        )
        .transform[QueryParams](_.toQueryParams, _.toForm)

    private def formCodec[A: Schema]: HttpContentCodec[A] =
      HttpContentCodec.from(
        MediaType.application.`x-www-form-urlencoded` -> BinaryCodecWithSchema
          .fromBinaryCodec(TextBinaryCodec.fromSchema[A])
      )

    private val urlSchema: Schema[URL] =
      Schema[String]
        .transformOrFail(URL.decode(_).left.map(_.getMessage), url => Right(url.encode))

    private val statusSchema: Schema[Boolean] =
      Schema[String]
        .transform(_ == "completed", if (_) "completed" else "failed")

    /** The parameters a provider posts to a status endpoint */
    sealed trait Params {
      def callSid: String
    }
    object Params       {
      case class Recording(callSid: String, recordingUrl: Option[URL]) extends Params
      object Recording {
        implicit def schema(implicit queryParamsSchema: Schema[QueryParams]): Schema[Recording] =
          queryParamsSchema.transformOrFail[Recording](
            params =>
              (for {
                callSid      <- params.query[String]("CallSid")
                succeeded    <- params.query("RecordingStatus")(using statusSchema)
                recordingUrl <-
                  if (succeeded) params.query("RecordingUrl")(using urlSchema).map(Some(_)) else Right(None)
              } yield Recording(callSid, recordingUrl)).left.map(_.message),
            {
              case Recording(callSid, None)               =>
                Right(QueryParams("CallSid" -> callSid, "RecordingStatus" -> "failed"))
              case Recording(callSid, Some(recordingUrl)) =>
                Right(
                  QueryParams(
                    "CallSid"         -> callSid,
                    "RecordingStatus" -> "completed",
                    "RecordingUrl"    -> recordingUrl.encode
                  )
                )
            }
          )

        implicit val httpContentCodec: HttpContentCodec[Recording] = formCodec[Recording]
      }

      case class Transcription(callSid: String, recordingUrl: URL, transcriptionText: Option[String]) extends Params
      object Transcription {
        implicit def schema(implicit queryParamsSchema: Schema[QueryParams]): Schema[Transcription] =
          queryParamsSchema.transformOrFail[Transcription](
            params =>
              (for {
                callSid           <- params.query[String]("CallSid")
                url               <- params.query("RecordingUrl")(using urlSchema)
                succeeded         <- params.query("TranscriptionStatus")(using statusSchema)
                transcriptionText <-
                  if (succeeded) params.query[String]("TranscriptionText").map(Some(_)) else Right(None)
              } yield Transcription(callSid, url, transcriptionText)).left.map(_.message),
            {
              case Transcription(callSid, recordingUrl, None)                    =>
                Right(
                  QueryParams(
                    "CallSid"             -> callSid,
                    "RecordingUrl"        -> recordingUrl.encode,
                    "TranscriptionStatus" -> "failed"
                  )
                )
              case Transcription(callSid, recordingUrl, Some(transcriptionText)) =>
                Right(
                  QueryParams(
                    "CallSid"             -> callSid,
                    "RecordingUrl"        -> recordingUrl.encode,
                    "TranscriptionStatus" -> "completed",
                    "TranscriptionText"   -> transcriptionText
                  )
                )
            }
          )

        implicit val httpContentCodec: HttpContentCodec[Transcription] = formCodec[Transcription]
      }
    }

    /** The state a call must be awaiting, for a status endpoint to handle a status about it */
    sealed abstract class StateType[A <: CallState: ClassTag](val noun: String) {
      def extractZIO(sid: String, callState: CallState): IO[String, A] =
        callState match {
          case state: A => ZIO.succeed(state)
          case _        => ZIO.fail(s"Call $sid was not awaiting a $noun")
        }
    }
    object StateType                                                            {
      case object Recording extends StateType[CallState.AwaitingRecording]("recording")
      case object TranscribedRecording
          extends StateType[CallState.AwaitingTranscribedRecording]("transcribed recording")
    }

    class UntranscribedRecordingStatusRoute(path: Path)
        extends StatusRoute[Params.Recording, CallState.AwaitingRecording](path, StateType.Recording) {
      override def handle(params: Params.Recording, state: CallState.AwaitingRecording): UIO[Boolean] =
        params.recordingUrl match {
          case Some(url) => state.data.succeed(RecordingResult.Data.Untranscribed(url))
          case None      => state.data.fail("Recording failed. Please try again.")
        }
    }

    class TranscribedRecordingStatusRoute(path: Path)
        extends StatusRoute[Params.Recording, CallState.AwaitingTranscribedRecording](
          path,
          StateType.TranscribedRecording
        ) {
      override def handle(
        params: Params.Recording,
        state: CallState.AwaitingTranscribedRecording
      ): ZIO[Any, String, Boolean] =
        params.recordingUrl match {
          case Some(_) => ZIO.succeed(false)
          case None    => state.data.fail("Recording failed. Please try again.")
        }
    }

    class TranscriptionStatusRoute(path: Path)
        extends StatusRoute[Params.Transcription, CallState.AwaitingTranscribedRecording](
          path,
          StateType.TranscribedRecording
        ) {
      override def handle(params: Params.Transcription, state: CallState.AwaitingTranscribedRecording): UIO[Boolean] =
        state.data.succeed(RecordingResult.Data.Transcribed(params.recordingUrl, params.transcriptionText))
    }
  }
}
