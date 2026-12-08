package io.github.nafg.dialoguestate

import zio.http.*
import zio.{IO, Ref, Task, UIO, ZIO, ZLayer, durationInt}

abstract class CallStateServer(
  rootPath: Path,
  mainCallTree: CallTree.Callback,
  requestVerificationMiddlewareService: RequestVerificationMiddlewareService
) {
  protected class CallsStates(val states: Ref[Map[String, CallState]])

  protected def makeCallsStates: UIO[CallsStates] =
    Ref.make(Map.empty[String, CallState]).map(new CallsStates(_))

  protected type Result <: ResultBase

  trait ResultBase {
    def response(callInfo: CallInfo): Response
    def nextCallState: Option[CallState]
  }

  protected def errorResult(message: String): Result

  private val basePath  = rootPath / "call"
  protected val baseUrl = URL(basePath)

  /** Interpret a call tree. The result is used to generate the next HTTP response and determine the next call state.
    *
    * @param callTree
    *   The call tree to interpret
    * @return
    *   The result of interpreting the call tree
    */
  protected def interpretTree(callTree: CallTree): UIO[Result]

  protected def gatherResult(queryParams: QueryParams): Option[String]

  protected def paymentResult(queryParams: QueryParams): ZIO[Any, CallTree.Failure, PaymentResult]

  /** How the caller ended a recording, according to the first request after it */
  protected def recordingTerminator(queryParams: QueryParams): Option[RecordingResult.Terminator]

  /** Whether the call has ended, so that this is the last request for it */
  protected def isCallOver(queryParams: QueryParams): Boolean

  private def interpretState(
    callState: CallState,
    queryParams: QueryParams
  ): ZIO[CallInfo, Either[String, Throwable], Result] = {
    def postHandle(callback: CallTree.Callback): ZIO[CallInfo, Right[Nothing, Throwable], Result] =
      callback
        .catchAll {
          case Left(str)        => ZIO.succeed(CallTree.Say(str) &: CallTree.Pause() &: callState.callTree)
          case Right(throwable) => ZIO.fail(Right(throwable))
        }
        .flatMap(interpretTree)

    def timeoutOrRetry[A](result: UIO[A]): ZIO[Any, Left[String, Nothing], A] =
      result.timeoutFail(Left("Please wait..."))(
        // Twilio gives up on a request after 15 seconds
        if (isCallOver(queryParams)) 15.seconds else 5.seconds
      )

    // A timeout fails outside postHandle, so the call state stays as it is and the next request waits for the same
    // recording. A recording that did not complete goes through postHandle, which asks for a new one.
    def awaitRecording[A](result: IO[String, A], isHandled: Ref[Boolean])(handle: A => CallTree.Callback) =
      timeoutOrRetry(result.either)
        .flatMap { resultOrRefusal =>
          ZIO.ifZIO(isHandled.getAndSet(true))(
            // If the caller hangs up while a request is waiting here, another one comes and waits too
            onTrue = ZIO.fail(Left("Please wait...")),
            onFalse = postHandle(resultOrRefusal.fold(refusal => CallTree.invalid(refusal), handle))
              .onError(_ => isHandled.set(false))
          )
        }

    callState match {
      case CallState.Ready(tree)                                         => postHandle(ZIO.succeed(tree))
      case CallState.AwaitingDigits(tree)                                =>
        postHandle(
          ZIO
            .getOrFailWith(Left("Nothing entered"))(gatherResult(queryParams))
            .flatMap(tree.handle)
        )
      case CallState.AwaitingPayment(tree)                               =>
        paymentResult(queryParams)
          .flatMap(result => postHandle(tree.handle(result)))
      case CallState.AwaitingRecording(tree, url, terminator, isHandled) =>
        terminator.succeed(recordingTerminator(queryParams)) *>
          awaitRecording(url.await <*> terminator.await, isHandled) { case (url, terminator) =>
            tree.handle(url, terminator)
          }
      case CallState.AwaitingTranscribedRecording(tree, url, text, terminator, isHandled) =>
        val awaitText = if (isCallOver(queryParams)) text.await.timeout(10.seconds).map(_.flatten) else text.await
        terminator.succeed(recordingTerminator(queryParams)) *>
          awaitRecording(url.await <*> awaitText <*> terminator.await, isHandled) { case (url, text, terminator) =>
            tree.handle(url, text, terminator)
          }
    }
  }

  protected def callInfo(request: Request): Task[CallInfo]

  // noinspection ScalaWeakerAccess
  val app: UIO[Routes[Any, Nothing]] =
    routes.map(_.sandbox @@ Middleware.debug @@ ErrorResponseConfig.debug)

  // noinspection ScalaWeakerAccess
  def routes: UIO[Routes[Any, Throwable]] =
    makeCallsStates.map { callsStates =>
      verifiedEndpoints(callsStates) @@ requestVerificationMiddlewareService.middleware ++
        callsEndpoint(callsStates)
    }

  /** The endpoints the provider requests, which are served behind the request-verification middleware */
  protected def verifiedEndpoints(callsStates: CallsStates): Routes[Any, Throwable] =
    callEndpoint(callsStates)

  /** Interprets the call's current state, or the main call tree if the call has none, with the params of a request for
    * the call, and stores the call's next state
    */
  protected def advanceCall(
    callsStates: CallsStates,
    callInfo: CallInfo,
    params: QueryParams
  ): IO[CallTree.Failure, Result] =
    (for {
      callState <- callsStates.states.get
                     .map(_.get(callInfo.callId))
                     .someOrElseZIO(mainCallTree.map(CallState.Ready(_): CallState))
      result    <- interpretState(callState, params)
      _         <- callsStates.states.update { map =>
                     result.nextCallState match {
                       case Some(tree) => map + (callInfo.callId -> tree)
                       case None       => map - callInfo.callId
                     }
                   }
    } yield result)
      .provide(ZLayer.succeed(callInfo))

  private def callEndpoint(callsStates: CallsStates): Routes[Any, Throwable] = Routes(
    Method.ANY / basePath.encode -> handler { (request: Request) =>
      callInfo(request)
        .foldZIO(
          failure = t => ZIO.succeed(Response.badRequest(t.getMessage)),
          success = { callInfo =>
            (for {
              params <- request.allParams.asRightError
              _      <- ZIO.logTrace(s"Request: $request")
              _      <- ZIO.logTrace(params.map.toString)
              result <- advanceCall(callsStates, callInfo, params)
            } yield result.response(callInfo))
              .tap(_.body.asString.asRightError.flatMap(b => ZIO.logTrace(s"Response body: $b")))
              .catchAll {
                case Left(str)    => ZIO.succeed(errorResult(str).response(callInfo))
                case Right(error) =>
                  ZIO.attemptBlocking {
                    error.printStackTrace()
                    errorResult("An error occurred").response(callInfo)
                  }
              }
          }
        )
    }
  )

  private def callsEndpoint(callsStates: CallsStates): Routes[Any, Nothing] =
    Routes(RoutePattern.GET / rootPath.encode / "calls" -> handler {
      callsStates.states.get.map(map => Response.text(map.mkString("\n")))
    })

  def serve = app.flatMap(Server.serve(_))
}
