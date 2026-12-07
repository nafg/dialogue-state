package io.github.nafg.dialoguestate.twilio.base

import io.github.nafg.dialoguestate.{CallInfo, CallTree, DTMF, PaymentResult, RequestVerificationMiddlewareService}

import scalatags.Text
import zio.http.*
import zio.http.codec.HttpContentCodec
import zio.{IO, Task, UIO, ZIO}

/** One call to a [[TwilioBaseCallStateServer]], driven the way Twilio drives it */
private trait TestCall {

  /** The nodes the server answers with when Twilio asks what the call does next */
  def advance: IO[CallTree.Failure, List[Node]]

  /** [[advance]], when Twilio asks because the caller ended a recording with `key` */
  def advanceWithKey(key: DTMF): IO[CallTree.Failure, List[Node]]

  /** [[advance]], when Twilio asks for the last time, because the caller hung up */
  def advanceAfterHangup: IO[CallTree.Failure, List[Node]]

  /** The recording that [[advance]] asks for. Fails if it doesn't ask for one. */
  final def advanceToRecord: IO[CallTree.Failure, Node.Record] =
    advance
      .map(_.collectFirst { case record: Node.Record => record })
      .someOrFail(Right(new NoSuchElementException("The server didn't ask for a recording")))

  def sendRecordingFailed(record: Node.Record): Task[Unit]

  def sendRecordingAbsent(record: Node.Record): Task[Unit]

  def sendRecordingCompleted(record: Node.Record, url: String): Task[Unit]

  /** Fails if `record` doesn't ask for a transcription */
  def sendTranscriptionCompleted(record: Node.Record, text: String): Task[Unit]
}

private object TestCall {
  val voice = Voice("man")

  def apply(callTree: CallTree): UIO[TestCall] = new Server(callTree).startCall

  private class Server(callTree: CallTree)
      extends TwilioBaseCallStateServer(
        rootPath = Path.root,
        mainCallTree = ZIO.succeed(callTree),
        voice = voice,
        requestVerificationMiddlewareService = RequestVerificationMiddlewareService.NoVerification
      ) {
    override protected def polyglotResponse(nodes: List[Node], callInfo: CallInfo): Text.TypedTag[String] = ???
    override protected def toNode(pay: CallTree.Pay): Node.Pay                                            = ???
    override protected def paymentResult(queryParams: QueryParams): IO[CallTree.Failure, PaymentResult]   = ???

    def startCall: UIO[TestCall] =
      makeCallsStates.map { callsStates =>
        val callInfo = CallInfo(callId = "CA0001", from = "+15550001", to = "+15550002")
        val routes   = verifiedEndpoints(callsStates).sandbox

        new TestCall {
          override def advance: IO[CallTree.Failure, List[Node]] =
            advanceCall(callsStates, callInfo, QueryParams.empty).map(_.nodes)

          override def advanceWithKey(key: DTMF): IO[CallTree.Failure, List[Node]] =
            advanceCall(callsStates, callInfo, QueryParams("Digits" -> key.toString)).map(_.nodes)

          override def advanceAfterHangup: IO[CallTree.Failure, List[Node]] =
            advanceCall(callsStates, callInfo, QueryParams("CallStatus" -> "completed")).map(_.nodes)

          private def send[A](callbackUrl: URL, params: A)(implicit codec: HttpContentCodec[A]): Task[Unit] =
            ZIO
              .fromEither(codec.encode(params))
              .mapError(new IllegalArgumentException(_))
              .flatMap(body => ZIO.scoped[Any](routes.runZIO(Request.post(callbackUrl, body))))
              .unit

          private def sendRecordingStatus(
            record: Node.Record,
            outcome: StatusRoute.Params.Outcome,
            url: Option[String] = None
          ): Task[Unit] =
            send(record.recordingStatusCallback, StatusRoute.Params.Recording(callInfo.callId, outcome, url))

          override def sendRecordingFailed(record: Node.Record): Task[Unit] =
            sendRecordingStatus(record, StatusRoute.Params.Outcome.Failed)

          override def sendRecordingAbsent(record: Node.Record): Task[Unit] =
            sendRecordingStatus(record, StatusRoute.Params.Outcome.Absent)

          override def sendRecordingCompleted(record: Node.Record, url: String): Task[Unit] =
            sendRecordingStatus(record, StatusRoute.Params.Outcome.Completed, Some(url))

          override def sendTranscriptionCompleted(record: Node.Record, text: String): Task[Unit] =
            ZIO.getOrFail(record.transcribeCallback).flatMap { callbackUrl =>
              send(
                callbackUrl,
                StatusRoute.Params.Transcription(callInfo.callId, StatusRoute.Params.Outcome.Completed, Some(text))
              )
            }
        }
      }
  }
}
