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
import zio.{IO, Promise, UIO, ZIO}

abstract class TwilioBaseCallStateServer(
  rootPath: Path,
  mainCallTree: CallTree.Callback,
  voice: Voice,
  requestVerificationMiddlewareService: RequestVerificationMiddlewareService,
  transcriber: Transcriber = Transcriber.BuiltIn
) extends CallStateServer(rootPath, mainCallTree, requestVerificationMiddlewareService) {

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
        case Some(url) => state.data.succeed(RecordingResult.Data.Untranscribed(url))
        case None      => state.data.fail("Recording failed. Please try again.")
      }
  }

  private object transcribedRecordingStatusRoute
      extends StatusRoute[StatusRoute.Params.Recording, CallState.AwaitingTranscribedRecording](
        rootPath / "recordingStatusCallbackTranscribed",
        StatusRoute.StateType.TranscribedRecording
      ) {
    override protected def handle(
      params: StatusRoute.Params.Recording,
      state: CallState.AwaitingTranscribedRecording
    ): IO[String, Boolean] =
      params.completedUrl.flatMap {
        case None      => state.data.fail("Recording failed. Please try again.")
        case Some(url) =>
          transcriber match {
            case Transcriber.BuiltIn        => ZIO.succeed(false)
            case custom: Transcriber.Custom =>
              // The promise gets a value however the transcription ends, even if the provider gives up on this request,
              // and it is interrupted: the call awaits that promise, and the recording exists either way.
              ZIO.uninterruptibleMask { restore =>
                restore(custom.transcribe(url, state.callTree))
                  .foldCauseZIO(
                    cause => ZIO.logErrorCause("Transcription failed", cause).as(Option.empty[String]),
                    text => ZIO.some(text)
                  )
                  .flatMap(text => state.data.succeed(RecordingResult.Data.Transcribed(url, text)))
              }
          }
      }
  }

  private object transcriptionStatusRoute
      extends StatusRoute[StatusRoute.Params.Transcription, CallState.AwaitingTranscribedRecording](
        rootPath / "transcriptionStatusCallback",
        StatusRoute.StateType.TranscribedRecording
      ) {
    override protected def handle(
      params: StatusRoute.Params.Transcription,
      state: CallState.AwaitingTranscribedRecording
    ): UIO[Boolean] =
      state.data.succeed(RecordingResult.Data.Transcribed(params.recordingUrl, params.completedText))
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

  private def toNode(record: CallTree.Record.Base): Node.Record = {
    val (recordingStatusRoute, transcriptionStatusRouteOpt) =
      record match {
        case _: CallTree.Record             => (untranscribedRecordingStatusRoute, None)
        case _: CallTree.Record.Transcribed =>
          (
            transcribedRecordingStatusRoute,
            transcriber match {
              case Transcriber.BuiltIn   => Some(transcriptionStatusRoute)
              case _: Transcriber.Custom => None
            }
          )
      }
    Node.Record(
      finishOnKey = record.finishOnKey,
      maxLength = record.maxLength.map(_.toSeconds.toInt),
      silenceTimeout = record.silenceTimeout.map(_.toSeconds.toInt),
      recordingStatusCallback = URL(recordingStatusRoute.path),
      transcribeCallback = transcriptionStatusRouteOpt.map(statusRoute => URL(statusRoute.path))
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
          promise <- Promise.make[String, RecordingResult.Data.Untranscribed]
        } yield Result(List(toNode(record)), Some(CallState.AwaitingRecording(record, promise)))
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

  override protected def recordingTerminator(queryParams: QueryParams): Option[RecordingResult.Terminator] =
    queryParams.getAll("Digits").headOption.flatMap {
      case "hangup" => Some(RecordingResult.Terminator.Hangup)
      case other    => DTMF.all.find(_.toString == other).map(RecordingResult.Terminator.Key.apply)
    }

  override protected def verifiedEndpoints(callsStates: CallsStates) =
    super.verifiedEndpoints(callsStates) ++
      Routes(
        untranscribedRecordingStatusRoute.route(callsStates.states),
        transcribedRecordingStatusRoute.route(callsStates.states),
        transcriptionStatusRoute.route(callsStates.states)
      )
}
