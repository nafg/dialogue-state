package io.github.nafg.dialoguestate.twilio.base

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
  private val urlSchema: Schema[URL] =
    Schema[String]
      .transformOrFail(URL.decode(_).left.map(_.getMessage), url => Right(url.encode))

  private val statusSchema: Schema[Boolean] =
    Schema[String]
      .transform(_ == "completed", if (_) "completed" else "failed")

  case class RecordingStatus(callSid: String, recordingUrl: Option[URL])
  object RecordingStatus {
    implicit def recordingStatusSchema(implicit queryParamsSchema: Schema[QueryParams]): Schema[RecordingStatus] =
      queryParamsSchema.transformOrFail[RecordingStatus](
        params =>
          (for {
            callSid      <- params.query[String]("CallSid")
            succeeded    <- params.query("RecordingStatus")(using statusSchema)
            recordingUrl <- if (succeeded) params.query("RecordingUrl")(using urlSchema).map(Some(_)) else Right(None)
          } yield RecordingStatus(callSid, recordingUrl)).left.map(_.message),
        {
          case RecordingStatus(callSid, None)               =>
            Right(QueryParams("CallSid" -> callSid, "RecordingStatus" -> "failed"))
          case RecordingStatus(callSid, Some(recordingUrl)) =>
            Right(
              QueryParams("CallSid" -> callSid, "RecordingStatus" -> "completed", "RecordingUrl" -> recordingUrl.encode)
            )
        }
      )
  }

  case class TranscriptionStatus(callSid: String, recordingUrl: URL, transcriptionText: Option[String])
  object TranscriptionStatus {
    implicit def transcriptionStatusSchema(implicit
      queryParamsSchema: Schema[QueryParams]
    ): Schema[TranscriptionStatus] =
      queryParamsSchema.transformOrFail[TranscriptionStatus](
        params =>
          (for {
            callSid           <- params.query[String]("CallSid")
            url               <- params.query("RecordingUrl")(using urlSchema)
            succeeded         <- params.query("TranscriptionStatus")(using statusSchema)
            transcriptionText <- if (succeeded) params.query[String]("TranscriptionText").map(Some(_)) else Right(None)
          } yield TranscriptionStatus(callSid, url, transcriptionText)).left.map(_.message),
        {
          case TranscriptionStatus(callSid, recordingUrl, None)                    =>
            Right(
              QueryParams(
                "CallSid"             -> callSid,
                "RecordingUrl"        -> recordingUrl.encode,
                "TranscriptionStatus" -> "failed"
              )
            )
          case TranscriptionStatus(callSid, recordingUrl, Some(transcriptionText)) =>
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
  }

  abstract class StatusRoute(val noun: String, val path: Path) {
    type Status
    type State

    def callSid(status: Status): String

    def extractState: PartialFunction[CallState, State]

    def handle(status: Status, state: State): ZIO[Any, String, Boolean]

    final protected def baseEndpoint: Endpoint[Unit, Unit, String, String, AuthType.None] =
      Endpoint(RoutePattern.POST / path.encode)
        .out[String]
        .outError[String](Status.NotFound)

    def endpoint: Endpoint[Unit, Status, String, String, AuthType.None]

    /** Serves this endpoint. Each status received is passed to `handle`, along with what `extractState` extracts from
      * the state of the status's call in `callsStates`. Responds 404 with the failure message if that call is unknown,
      * `extractState` rejects its state, or `handle` fails.
      */
    def route(callsStates: Ref[Map[String, CallState]]): Route[Any, Nothing] =
      endpoint.implement { status =>
        val sid = callSid(status)
        for {
          states    <- callsStates.get
          maybeState = states.get(sid)
          _         <- ZIO.logDebug(s"Call $sid state: $maybeState")
          callState <- ZIO.getOrFailWith(s"Call $sid not found")(maybeState)
          state     <- ZIO
                         .whenCase(callState)(extractState.andThen(ZIO.succeed(_)))
                         .someOrFail(s"Call $sid was not awaiting a $noun")
          updated   <- handle(status, state)
        } yield s"updated=$updated"
      }
  }
  object StatusRoute                                           {
    private implicit val queryParamsFromStringSchema: Schema[QueryParams] =
      Schema[String]
        .transformOrFail[Form](
          s => Form.fromURLEncoded(s, Charsets.Http).left.map(_.message),
          form => Right(form.urlEncoded)
        )
        .transform[QueryParams](_.toQueryParams, _.toForm)

    private implicit def httpContentCodec[A: Schema]: HttpContentCodec[A] =
      HttpContentCodec.from(
        MediaType.application.`x-www-form-urlencoded` -> BinaryCodecWithSchema
          .fromBinaryCodec(TextBinaryCodec.fromSchema[A])
      )

    trait RecordingStatus extends StatusRoute {
      override type Status = TwilioBaseCallStateServer.RecordingStatus
      override def callSid(status: Status) = status.callSid
      override def endpoint                = baseEndpoint.in[TwilioBaseCallStateServer.RecordingStatus]
    }

    abstract class Transcribed(path: Path) extends StatusRoute("recording", path) {
      override type State = Promise[String, RecordingResult.Data.Transcribed]
      override def extractState = { case CallState.AwaitingTranscribedRecording(_, promise) => promise }
    }

    class UntranscribedRecordingStatusRoute(path: Path) extends StatusRoute("recording", path) with RecordingStatus {
      override type State = Promise[String, RecordingResult.Data.Untranscribed]

      override def extractState = { case CallState.AwaitingRecording(_, promise) => promise }

      override def handle(status: Status, promise: State) =
        status.recordingUrl match {
          case Some(url) => promise.succeed(RecordingResult.Data.Untranscribed(url))
          case None      => promise.fail("Recording failed. Please try again.")
        }
    }

    class TranscribedRecordingStatusRoute(path: Path) extends Transcribed(path) with RecordingStatus {
      override def handle(status: Status, promise: State) =
        status.recordingUrl match {
          case Some(_) => ZIO.succeed(false)
          case None    => promise.fail("Recording failed. Please try again.")
        }
    }

    class TranscriptionStatusRoute(path: Path) extends Transcribed(path) {
      override type Status = TwilioBaseCallStateServer.TranscriptionStatus

      override def callSid(status: Status) = status.callSid
      override def endpoint                = baseEndpoint.in[TwilioBaseCallStateServer.TranscriptionStatus]

      override def handle(status: Status, promise: State): UIO[Boolean] =
        promise.succeed(RecordingResult.Data.Transcribed(status.recordingUrl, status.transcriptionText))
    }
  }
}
