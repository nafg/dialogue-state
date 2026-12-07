package io.github.nafg.dialoguestate.twilio.base

import io.github.nafg.dialoguestate.{CallInfo, CallTree, PaymentResult, RequestVerificationMiddlewareService}

import scalatags.Text
import zio.http.*
import zio.http.codec.HttpContentCodec
import zio.{IO, Task, UIO, ZIO}

/** One call to a [[TwilioBaseCallStateServer]], driven the way Twilio drives it */
private trait TestCall {

  /** The nodes the server answers with when Twilio asks what the call does next */
  def advance: IO[CallTree.Failure, List[Node]]

  /** The recording that [[advance]] asks for. Fails if it doesn't ask for one. */
  final def advanceToRecord: IO[CallTree.Failure, Node.Record] =
    advance
      .map(_.collectFirst { case record: Node.Record => record })
      .someOrFail(Right(new NoSuchElementException("The server didn't ask for a recording")))

  /** Posts `form` to `callbackUrl`, exactly as it is */
  def sendForm(callbackUrl: URL, form: String): Task[Unit]

  def sendRecordingFailed(record: Node.Record): Task[Unit]

  def sendRecordingAbsent(record: Node.Record): Task[Unit]

  def sendRecordingCompleted(record: Node.Record, url: String): Task[Unit]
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

          override def sendForm(callbackUrl: URL, form: String): Task[Unit] = {
            val body = Body.fromString(form).contentType(MediaType.application.`x-www-form-urlencoded`)
            ZIO.scoped[Any](routes.runZIO(Request.post(callbackUrl, body))).unit
          }

          private def send[A](callbackUrl: URL, params: A)(implicit codec: HttpContentCodec[A]): Task[Unit] =
            ZIO
              .fromEither(codec.encode(params))
              .mapError(new IllegalArgumentException(_))
              .flatMap(_.asString)
              .flatMap(sendForm(callbackUrl, _))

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
        }
      }
  }
}
