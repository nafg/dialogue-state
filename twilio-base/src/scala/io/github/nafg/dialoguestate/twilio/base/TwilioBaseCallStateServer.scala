package io.github.nafg.dialoguestate.twilio.base

import io.github.nafg.dialoguestate.{CallInfo, CallState, CallStateServer, CallTree, DTMF, RecordingResult, RequestVerificationMiddlewareService, RichRequest}

import scalatags.Text
import zio.http.*
import zio.http.codec.HttpContentCodec
import zio.http.endpoint.Endpoint
import zio.{IO, Promise, Ref, UIO, ZIO}

abstract class TwilioBaseCallStateServer(
  rootPath: Path,
  mainCallTree: CallTree.Callback,
  voice: Voice,
  requestVerificationMiddlewareService: RequestVerificationMiddlewareService,
  transcriber: Transcriber = Transcriber.BuiltIn
) extends CallStateServer(rootPath, mainCallTree, requestVerificationMiddlewareService) {

  private[base] object untranscribedRecordingStatusRoute
      extends StatusRoute[StatusRoute.Params.Recording, CallState.AwaitingRecording](
        rootPath / "recordingStatusCallbackUntranscribed",
        StatusRoute.StateType.Recording
      ) {
    override protected def handle(
      params: StatusRoute.Params.Recording,
      state: CallState.AwaitingRecording
    ): UIO[Boolean] =
      params.recordingUrl match {
        case Some(url) => state.data.succeed(RecordingResult.Data.Untranscribed(url))
        case None      => state.data.fail("Recording failed. Please try again.")
      }
  }

  private val transcriberStatusRoutes = transcriber.statusRoutes(rootPath)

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
      recordingStatusCallback = URL(transcriberStatusRoutes.recordingStatusRoute.path),
      transcribeCallback = transcriberStatusRoutes.transcriptionStatusRouteOpt.map(statusRoute => URL(statusRoute.path))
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
      Routes(untranscribedRecordingStatusRoute.route(callsStates.states)) ++
      transcriberStatusRoutes.routes(callsStates.states)
}
