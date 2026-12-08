package io.github.nafg.dialoguestate

import zio.http.URL
import zio.{Promise, Ref, UIO, URIO, ZIO, ZLayer}

sealed trait CallState {
  def callTree: CallTree
}
object CallState       {
  case class Ready(callTree: CallTree)                                                 extends CallState
  case class AwaitingDigits(callTree: CallTree.Gather.Base)                            extends CallState
  case class AwaitingPayment(callTree: CallTree.Pay)                                   extends CallState
  case class AwaitingRecording(callTree: CallTree.Record, recording: PendingRecording) extends CallState
  case class AwaitingTranscribedRecording(callTree: CallTree.Record.Transcribed, recording: PendingRecording)
      extends CallState {
    def handle(text: Option[String]): UIO[Boolean] = recording.handle(callTree.handle(_, text, _))
  }

  /** @param terminator
    *   How the caller ended the recording, if the provider has said
    * @param next
    *   What the call does after the recording. If it fails, the caller is told why and asked to record again.
    */
  case class PendingRecording(
    callInfo: CallInfo,
    url: Promise[String, URL],
    terminator: Ref[Option[RecordingResult.Terminator]],
    isHandled: Ref[Boolean],
    next: Promise[String, CallTree]
  ) {

    /** Awaits `url`, then completes `next` with the outcome of `handler`. Only does anything the first time. */
    def handle(handler: (URL, Option[RecordingResult.Terminator]) => CallTree.Callback): UIO[Boolean] = {
      val callback =
        for {
          url        <- url.await.mapError(Left(_))
          terminator <- terminator.get
          callTree   <- handler(url, terminator)
        } yield callTree
      // The call awaits `next`, so it is completed even if the provider gives up on the request this runs in, and it is
      // interrupted
      ZIO.uninterruptibleMask { restore =>
        ZIO
          .unlessZIO(isHandled.getAndSet(true)) {
            restore(callback.provide(ZLayer.succeed(callInfo)))
              .foldCauseZIO(
                cause =>
                  cause.failureOption match {
                    case Some(Left(message)) => next.fail(message)
                    case _ => ZIO.logErrorCause("Handling a recording failed", cause) *> next.fail("An error occurred")
                  },
                next.succeed(_)
              )
          }
          .someOrElse(false)
      }
    }
  }
  object PendingRecording {
    def make: URIO[CallInfo, PendingRecording] =
      for {
        callInfo   <- ZIO.service[CallInfo]
        url        <- Promise.make[String, URL]
        terminator <- Ref.make(Option.empty[RecordingResult.Terminator])
        isHandled  <- Ref.make(false)
        next       <- Promise.make[String, CallTree]
      } yield PendingRecording(callInfo, url, terminator, isHandled, next)
  }
}
