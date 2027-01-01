package io.github.nafg.dialoguestate

import java.time.Instant
import java.util.concurrent.TimeoutException

import zio.http.*
import zio.prelude.data.Optional
import zio.{Clock, Duration, IO, Random, Ref, Task, UIO, ZIO, ZLayer, durationInt}

/** @param serveCallsPage
  *   Whether to serve `calls`, a page for debugging. Anyone can open it, so only turn it on in development.
  * @param presenceCheck
  *   How long a call may go without a key press before the caller is asked to press a key to continue. If they don't
  *   press it, the call ends. `None` never asks.
  */
abstract class CallStateServer(
  rootPath: Path,
  mainCallTree: CallTree.Callback,
  requestVerificationMiddlewareService: RequestVerificationMiddlewareService,
  serveCallsPage: Boolean = false,
  presenceCheck: Option[Duration] = None
) {

  /** @param lastKeyPresses
    *   When the caller last pressed a key, or when the call began if they haven't. Only kept if there is a
    *   [[presenceCheck]].
    */
  protected class CallsStates(val states: Ref[Map[String, CallState]], val lastKeyPresses: Ref[Map[String, Instant]])

  protected def makeCallsStates: UIO[CallsStates] =
    Ref
      .make(Map.empty[String, CallState])
      .zipWith(Ref.make(Map.empty[String, Instant]))(new CallsStates(_, _))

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

  /** Asks the caller to press `key`, and goes on with `resume` if they do */
  private class PresenceQuestion(key: Int, resume: CallTree)
      extends CallTree.Gather(finishOnKey = Optional.Absent, numDigits = 1, timeout = 10) {
    override def message: CallTree.NoContinuation    = CallTree.Say(s"Are you still there? Press $key to continue.")
    override def handle: String => CallTree.Callback = digits =>
      ZIO.succeed(if (digits == key.toString) resume else CallTree.Say("Goodbye."))
  }

  /** Puts a [[PresenceQuestion]] before `tree`, unless nothing in it waits for the provider to come back */
  private def checkPresence(tree: CallTree): UIO[CallTree] =
    tree match {
      case _: CallTree.NoContinuation => ZIO.succeed(tree)
      case _                          => Random.nextIntBetween(1, 10).map(new PresenceQuestion(_, tree))
    }

  private def interpretState(
    callState: CallState,
    queryParams: QueryParams,
    presenceCheckDueAt: Option[Instant]
  ): ZIO[CallInfo, Either[String, Throwable], Result] = {
    def postHandle(callback: CallTree.Callback): ZIO[CallInfo, Right[Nothing, Throwable], Result] =
      callback
        .catchAll {
          case Left(str)        => ZIO.succeed(CallTree.Say(str) &: CallTree.Pause() &: callState.callTree)
          case Right(throwable) => ZIO.fail(Right(throwable))
        }
        // The time is read only now, because waiting for a recording takes a while
        .flatMap { tree =>
          Clock.instant.flatMap { now =>
            if (presenceCheckDueAt.exists(!now.isBefore(_))) checkPresence(tree) else ZIO.succeed(tree)
          }
        }
        .flatMap(interpretTree)

    // A timeout fails outside postHandle, so the call state stays as it is and the next request waits for the same
    // recording. A recording that did not complete goes through postHandle, which asks for a new one.
    def awaitRecording[A](recording: CallState.PendingRecording, result: IO[String, A])(
      handle: A => CallTree.Callback
    ) = {
      val awaitCallback = result.fold[CallTree.Callback](refusal => ZIO.fail(Left(refusal)), handle)
      recording.terminator
        .succeed(recordingTerminator(queryParams))
        .flatMap { isFirstRequest =>
          if (isCallOver(queryParams))
            // Twilio gives up on a request after 15 seconds
            awaitCallback.timeoutFail(Right(new TimeoutException("The call ended before its recording was ready")))(
              15.seconds
            )
          else if (isFirstRequest)
            awaitCallback.timeoutFail(Left("Please wait..."))(5.seconds)
          else
            awaitCallback.timeoutFail(Left("We're still working on it. Thank you for your patience."))(7500.millis)
        }
        .flatMap { callback =>
          // If the caller hangs up while a request is waiting, Twilio's last request waits for the same recording
          recording.isHandled.modifyZIO {
            case false => postHandle(callback).map(_ -> true)
            case true  => ZIO.fail(Left("The recording was already handled"))
          }
        }
    }

    callState match {
      case CallState.Ready(tree)                                         => postHandle(ZIO.succeed(tree))
      case CallState.AwaitingDigits(check: PresenceQuestion)             =>
        // Unlike other gathers, silence is an answer here, so it isn't asked again
        postHandle(check.handle(gatherResult(queryParams).getOrElse("")))
      case CallState.AwaitingDigits(tree)                                =>
        postHandle(
          ZIO
            .getOrFailWith(Left("Nothing entered"))(gatherResult(queryParams))
            .flatMap(tree.handle)
        )
      case CallState.AwaitingPayment(tree)                               =>
        paymentResult(queryParams)
          .flatMap(result => postHandle(tree.handle(result)))
      case CallState.AwaitingRecording(tree, recording)                  =>
        awaitRecording(recording, recording.url.await <*> recording.terminator.await) { case (url, terminator) =>
          tree.handle(url, terminator)
        }
      case CallState.AwaitingTranscribedRecording(tree, recording, text) =>
        val awaitText = if (isCallOver(queryParams)) text.await.timeout(10.seconds).map(_.flatten) else text.await
        awaitRecording(recording, recording.url.await <&> awaitText <*> recording.terminator.await) {
          case (url, text, terminator) => tree.handle(url, text, terminator)
        }
    }
  }

  /** Whether the caller pressed a key since the previous request */
  private def hasKeyPress(callState: CallState, queryParams: QueryParams): UIO[Boolean] =
    callState match {
      case _: CallState.AwaitingPayment =>
        paymentResult(queryParams).fold(
          _ => false,
          {
            case _: PaymentResult.Success | PaymentResult.Failure.CallerInterruptedWithStar => true
            case _                                                                          => false
          }
        )
      case _: CallState.AwaitingDigits  => ZIO.succeed(gatherResult(queryParams).exists(_.nonEmpty))
      // Not just any `Digits`: Twilio sends "timeout" for a recording that reached its maximum length
      case _: CallState.AwaitingRecording | _: CallState.AwaitingTranscribedRecording =>
        ZIO.succeed(recordingTerminator(queryParams).exists {
          case RecordingResult.Terminator.Key(_) => true
          case RecordingResult.Terminator.Hangup => false
        })
      case _: CallState.Ready                                                         => ZIO.succeed(false)
    }

  /** Keeps track of the call's last key press, and returns when to check presence, or `None` if this request must not
    * lead to a check, as when it comes with a key press
    */
  private def trackPresence(
    callsStates: CallsStates,
    callId: String,
    callState: CallState,
    queryParams: QueryParams
  ): UIO[Option[Instant]] =
    presenceCheck match {
      case Some(limit) if !isCallOver(queryParams) =>
        for {
          pressed <- hasKeyPress(callState, queryParams)
          now     <- Clock.instant
          last    <- callsStates.lastKeyPresses.modify { map =>
                       val last = if (pressed) now else map.getOrElse(callId, now)
                       (last, map.updated(callId, last))
                     }
        } yield Option.unless(pressed)(last.plus(limit))
      case _                                       => ZIO.none
    }

  protected def callInfo(request: Request): Task[CallInfo]

  // noinspection ScalaWeakerAccess
  val app: UIO[Routes[Any, Nothing]] =
    routes.map(_.sandbox @@ Middleware.debug @@ ErrorResponseConfig.debug)

  // noinspection ScalaWeakerAccess
  def routes: UIO[Routes[Any, Throwable]] =
    makeCallsStates.map { callsStates =>
      verifiedEndpoints(callsStates) @@ requestVerificationMiddlewareService.middleware ++
        (if (serveCallsPage) callsEndpoint(callsStates) else Routes.empty)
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
      dueAt     <- trackPresence(callsStates, callInfo.callId, callState, params)
      result    <- interpretState(callState, params, dueAt)
      _         <- callsStates.states.update { map =>
                     result.nextCallState match {
                       case Some(tree) => map + (callInfo.callId -> tree)
                       case None       => map - callInfo.callId
                     }
                   }
      _         <- callsStates.lastKeyPresses.update(_ - callInfo.callId).when(result.nextCallState.isEmpty)
    } yield result)
      // The last request for a call may fail, and nothing comes after it to clean up
      .ensuring(callsStates.lastKeyPresses.update(_ - callInfo.callId).when(isCallOver(params)))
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
