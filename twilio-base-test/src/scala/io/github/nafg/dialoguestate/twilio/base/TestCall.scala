package io.github.nafg.dialoguestate.twilio.base

import io.github.nafg.dialoguestate.{CallInfo, CallTree, DTMF, PaymentResult, RequestVerificationMiddlewareService}

import scalatags.Text
import zio.http.*
import zio.http.codec.HttpContentCodec
import zio.{Chunk, Duration, IO, Task, UIO, ZIO}

/** One call to a [[TwilioBaseCallStateServer]], driven the way Twilio drives it */
private trait TestCall {

  /** The nodes the server answers with when Twilio asks what the call does next */
  def advance: IO[CallTree.Failure, List[Node]]

  /** [[advance]], when Twilio asks because a gather or a recording ended with `digits` */
  def advanceWithDigits(digits: String): IO[CallTree.Failure, List[Node]]

  /** [[advance]], when Twilio asks because the caller ended a recording with `key` */
  final def advanceWithKey(key: DTMF): IO[CallTree.Failure, List[Node]] = advanceWithDigits(key.toString)

  /** [[advance]], when Twilio asks because a payment ended with `result` */
  def advanceWithPaymentResult(result: PaymentResult): IO[CallTree.Failure, List[Node]]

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

  def apply(callTree: CallTree, presenceCheck: Option[Duration] = None): UIO[TestCall] =
    new Server(callTree, presenceCheck).startCall

  private class Server(callTree: CallTree, presenceCheck: Option[Duration])
      extends TwilioBaseCallStateServer(
        rootPath = Path.root,
        mainCallTree = ZIO.succeed(callTree),
        voice = voice,
        requestVerificationMiddlewareService = RequestVerificationMiddlewareService.NoVerification,
        presenceCheck = presenceCheck
      ) {
    override protected def polyglotResponse(nodes: List[Node], callInfo: CallInfo): Text.TypedTag[String] = ???
    override protected def toNode(pay: CallTree.Pay): Node.Pay                                            =
      Node.Pay(description = pay.description, paymentConnector = None, tokenType = pay.tokenType)()

    // The params name a result by its position here, instead of the way Twilio describes it
    private val paymentResults = List(
      PaymentResult.Success("token", None, None, None, None, None),
      PaymentResult.Failure.CallerInterruptedWithStar,
      PaymentResult.Failure.TooManyFailedAttempts
    )

    override protected def paymentResult(queryParams: QueryParams): IO[CallTree.Failure, PaymentResult] =
      ZIO.succeed(paymentResults(queryParams.getAll("Result").head.toInt))

    def startCall: UIO[TestCall] =
      makeCallsStates.map { callsStates =>
        val callInfo = CallInfo(callId = "CA0001", from = "+15550001", to = "+15550002")
        val routes   = verifiedEndpoints(callsStates).sandbox

        new TestCall {
          override def advance: IO[CallTree.Failure, List[Node]] =
            advanceCall(callsStates, callInfo, QueryParams.empty).map(_.nodes)

          override def advanceWithDigits(digits: String): IO[CallTree.Failure, List[Node]] =
            advanceCall(callsStates, callInfo, QueryParams("Digits" -> Chunk(digits))).map(_.nodes)

          override def advanceWithPaymentResult(result: PaymentResult): IO[CallTree.Failure, List[Node]] =
            advanceCall(callsStates, callInfo, QueryParams("Result" -> paymentResults.indexOf(result).toString))
              .map(_.nodes)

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
