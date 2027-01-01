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
import zio.{Duration, IO, Promise, UIO, ZIO}

/** @param serveCallsPage
  *   Whether to serve `calls`, a page for debugging. Anyone can open it, so only turn it on in development.
  * @param presenceCheck
  *   How long a call may go without a key press before the caller is asked to press a key to continue. If they don't
  *   press it, the call ends. `None` never asks.
  */
abstract class TwilioBaseCallStateServer(
  rootPath: Path,
  mainCallTree: CallTree.Callback,
  voice: Voice,
  requestVerificationMiddlewareService: RequestVerificationMiddlewareService,
  transcriberRoutes: Transcriber.StatusRoutes = Transcriber.StatusRoutes.BuiltIn,
  serveCallsPage: Boolean = false,
  presenceCheck: Option[Duration] = None
) extends CallStateServer(rootPath, mainCallTree, requestVerificationMiddlewareService, serveCallsPage, presenceCheck) {

  private object untranscribedRecordingStatusRoute
      extends StatusRoute[StatusRoute.Params.Recording, CallState.AwaitingRecording](
        rootPath / "recordingStatusCallbackUntranscribed",
        StatusRoute.StateType.Recording
      ) {
    override protected def handle(
      params: StatusRoute.Params.Recording,
      state: CallState.AwaitingRecording
    ): IO[String, Boolean] =
      params.completedUrl.flatMap {
        case Right(url)    => state.recording.url.succeed(url)
        case Left(refusal) => state.recording.url.fail(refusal)
      }
  }

  private val transcriberStatusRoutes = transcriberRoutes.nested(rootPath)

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

  private def toNode(record: CallTree.Record.Base, recording: CallState.PendingRecording): Node.Record = {
    val (recordingStatusRoute, transcriptionStatusRouteOpt) =
      record match {
        case _: CallTree.Record             => (untranscribedRecordingStatusRoute, None)
        case _: CallTree.Record.Transcribed =>
          (transcriberStatusRoutes.recordingStatusRoute, transcriberStatusRoutes.transcriptionStatusRouteOpt)
      }
    Node.Record(
      finishOnKey = record.finishOnKey,
      maxLength = record.maxLength.map(_.toSeconds.toInt),
      silenceTimeout = record.silenceTimeout.map(_.toSeconds.toInt),
      recordingStatusCallback = recordingStatusRoute.callbackUrl(recording),
      transcribeCallback = transcriptionStatusRouteOpt.map(_.callbackUrl(recording))
    )
  }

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
        for {
          recording <- CallState.PendingRecording.make
        } yield Result(List(toNode(record, recording)), Some(CallState.AwaitingRecording(record, recording)))
      case record: CallTree.Record.Transcribed          =>
        for {
          recording <- CallState.PendingRecording.make
          text      <- Promise.make[Nothing, Option[String]]
        } yield Result(
          List(toNode(record, recording)),
          Some(CallState.AwaitingTranscribedRecording(record, recording, text))
        )
      case pay: CallTree.Pay                            =>
        ZIO.succeed(Result(List(toNode(pay)), Some(CallState.AwaitingPayment(pay))))
      case sequence: CallTree.Sequence.WithContinuation =>
        ZIO.foldLeft(sequence.elems)(Result(Nil)) { case (result, tree) =>
          interpretTree(tree).map(result.concat)
        }
    }

  override protected def recordingTerminator(queryParams: QueryParams): Option[RecordingResult.Terminator] =
    queryParams.getAll("Digits").headOption.flatMap {
      case "hangup" => Some(RecordingResult.Terminator.Hangup)
      case other    => DTMF.all.find(_.toString == other).map(RecordingResult.Terminator.Key.apply)
    }

  override protected def isCallOver(queryParams: QueryParams): Boolean =
    queryParams.getAll("CallStatus").contains("completed")

  override protected def verifiedEndpoints(callsStates: CallsStates) =
    super.verifiedEndpoints(callsStates) ++
      Routes(untranscribedRecordingStatusRoute.route(callsStates.states)) ++
      transcriberStatusRoutes.routes(callsStates.states)
}
