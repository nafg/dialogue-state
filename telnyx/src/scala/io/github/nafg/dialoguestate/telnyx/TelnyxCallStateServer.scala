package io.github.nafg.dialoguestate.telnyx

import io.github.nafg.dialoguestate.twilio.base.{HtmlUi, Node, Transcriber, TwilioBaseCallStateServer, Voice}
import io.github.nafg.dialoguestate.{CallInfo, CallTree, PaymentResult, RequestVerificationMiddlewareService}

import scalatags.Text
import zio.ZIO
import zio.http.*

/** @param serveCallsPage
  *   Whether to serve `calls`, a page for debugging. Anyone can open it, so only turn it on in development.
  */
class TelnyxCallStateServer(
  rootPath: Path,
  mainCallTree: CallTree.Callback,
  voice: Voice,
  transcriberStatusRoutes: Transcriber.StatusRoutes = Transcriber.StatusRoutes.BuiltIn,
  serveCallsPage: Boolean = false
) extends TwilioBaseCallStateServer(
      rootPath = rootPath,
      mainCallTree = mainCallTree,
      voice = voice,
      requestVerificationMiddlewareService = RequestVerificationMiddlewareService.NoVerification,
      transcriberRoutes = transcriberStatusRoutes,
      serveCallsPage = serveCallsPage
    ) {
  override protected def toNode(pay: CallTree.Pay): Node.Pay =
    throw new UnsupportedOperationException("Payment processing not supported by Telnyx")

  override protected def paymentResult(queryParams: QueryParams): ZIO[Any, CallTree.Failure, PaymentResult] =
    ZIO.fail(Right(new UnsupportedOperationException("Payment processing not supported by Telnyx")))

  override protected def polyglotResponse(nodes: List[Node], callInfo: CallInfo): Text.TypedTag[String] =
    Tags.polyglotResponse(html = HtmlUi.responseHtml(callInfo, nodes), tags = nodes.map(Tags.fromNode(_, baseUrl)))
}
