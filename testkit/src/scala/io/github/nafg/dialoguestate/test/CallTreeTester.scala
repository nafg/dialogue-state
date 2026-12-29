package io.github.nafg.dialoguestate.test

import java.util.concurrent.atomic.AtomicInteger

import scala.annotation.tailrec
import scala.io.AnsiColor

import io.github.nafg.dialoguestate.*

import zio.*
import zio.http.*
import zio.prelude.ForEachOps

/** A framework for testing CallTree programs by simulating a caller's interaction.
  *
  * This allows you to:
  *   - Make expectations about what the caller would hear
  *   - Provide input when the program is waiting for digits
  *   - Provide recording results when the program is waiting for a recording
  */
object CallTreeTester {
  private def highlight(str: String): String = AnsiColor.BOLD + AnsiColor.YELLOW + str + AnsiColor.RESET

  /** A simplified version of the Node class for testing purposes */
  sealed trait Node
  object Node {
    case object Pause            extends Node
    case object Play             extends Node
    case class Say(text: String) extends Node
    case object Record           extends Node
    case object Pay              extends Node
  }

  /** Represents the current state of a call during testing */
  sealed trait CallState
  object CallState {

    /** The call is ready to proceed with the given CallTree */
    case class Ready(callTree: CallTree) extends CallState

    /** The call is waiting for the caller's answer to a question; `failedAttempts` of their answers have been refused
      */
    sealed trait AwaitingAnswer extends CallState {
      def question: CallTree
      def failedAttempts: Int
      def withFailedAttempts(failedAttempts: Int): AwaitingAnswer
    }

    /** The call is waiting for digits input */
    case class AwaitingDigits(gather: CallTree.Gather.Base, message: List[Node], failedAttempts: Int = 0)
        extends AwaitingAnswer {
      override def question: CallTree.Gather.Base                          = gather
      override def withFailedAttempts(failedAttempts: Int): AwaitingDigits = copy(failedAttempts = failedAttempts)
    }

    /** The call is waiting for a recording to complete */
    case class AwaitingRecording(record: CallTree.Record, failedAttempts: Int = 0) extends AwaitingAnswer {
      override def question: CallTree.Record                                  = record
      override def withFailedAttempts(failedAttempts: Int): AwaitingRecording = copy(failedAttempts = failedAttempts)
    }

    /** The call is waiting for a recording to complete */
    case class AwaitingTranscribedRecording(record: CallTree.Record.Transcribed, failedAttempts: Int = 0)
        extends AwaitingAnswer {
      override def question: CallTree.Record.Transcribed                                 = record
      override def withFailedAttempts(failedAttempts: Int): AwaitingTranscribedRecording =
        copy(failedAttempts = failedAttempts)
    }

    /** The call is waiting for payment to complete */
    case class AwaitingPayment(pay: CallTree.Pay) extends CallState

    /** The call has ended */
    case object Ended extends CallState

    def apply(record: CallTree.Record)             = AwaitingRecording(record)
    def apply(record: CallTree.Record.Transcribed) = AwaitingTranscribedRecording(record)

    def apply(pay: CallTree.Pay) = AwaitingPayment(pay)
  }

  /** Internal state combining call state and accumulated nodes.
    *
    * @param refusedQuestion
    *   the question whose answer was just refused, and how many times; when the call next waits on it, it carries that
    *   count
    */
  private case class State(
    callState: CallState,
    accumulatedNodes: List[Node],
    refusedQuestion: Option[(CallTree, Int)] = None
  )

  /** Default CallInfo instance for testing */
  case class UnexpectedStateException(callId: String, expectationDescription: String, actualState: CallState)
      extends AssertionError(
        s"[$callId] Expected ${highlight(expectationDescription)} but got ${highlight(actualState.toString)}"
      )

  case class MissingExpectedTextException(callId: String, expectedText: String, actualNodes: Seq[Node])
      extends AssertionError(
        s"[$callId] Expected to hear '${highlight(expectedText)}' but " +
          (if (actualNodes.isEmpty)
             "no nodes remain"
           else
             s"got: ${actualNodes.map("\n • " + _).mkString}")
      )

  /** Converts a CallTree.NoContinuation to a list of Nodes */
  private def toNodes(noCont: CallTree.NoContinuation): List[Node] = noCont match {
    case CallTree.Pause(length)                      => List(Node.Pause)
    case CallTree.Say(text)                          => List(Node.Say(text))
    case CallTree.Play(url)                          => List(Node.Play)
    case CallTree.Sequence.NoContinuationOnly(elems) => elems.flatMap(toNodes)
  }

  /** Runs a callback and returns the next CallState */
  private def evalCallback(callInfo: CallInfo, tree: CallTree)(
    callback: tree.type => CallTree.Callback
  ): Task[CallState] =
    callback(tree)
      .provideEnvironment(ZEnvironment(callInfo))
      .unright
      .map {
        case Left(error)     => CallState.Ready(CallTree.Say(error) &: CallTree.Pause() &: tree)
        case Right(callTree) => CallState.Ready(callTree)
      }

  /** Unified CallTree interpretation that always accumulates nodes */
  private def interpretTree(
    callInfo: CallInfo,
    callTree: CallTree,
    accNodes: List[Node],
    history: List[CallTree] = Nil
  ): Task[(Option[CallState], List[Node])] =
    if (history.length > 1000)
      ZIO.fail(
        new RuntimeException(
          s"[${callInfo.callId}] Possible infinite loop detected. CallTree stack: " +
            history
              .take(100)
              .map("\n • " + _.toString)
        )
      )
    else {
      def interpretSequenceWithContinuation(sequence: CallTree.Sequence.WithContinuation) =
        sequence.elems.foldLeftM((Option.empty[CallState], accNodes)) { case ((stateOpt, currentNodes), elem) =>
          stateOpt match {
            case Some(state) => ZIO.succeed((Some(state), currentNodes))
            case None        => interpretTree(callInfo, elem, currentNodes, sequence :: history)
          }
        }
      def interpretSuspend(suspend: CallTree.Suspend)                                     =
        evalCallback(callInfo, suspend)(_.handle(""))
          .flatMap {
            case CallState.Ready(resultTree) => interpretTree(callInfo, resultTree, accNodes, suspend :: history)
            case otherState                  => ZIO.succeed((Some(otherState), accNodes))
          }
      def done(nextState: CallState, nodes: Node*)                                        =
        ZIO.succeed((Some(nextState), accNodes ++ nodes))
      ZIO.logTrace(s"Interpreting tree: $callTree") *>
        (callTree match {
          case sequence: CallTree.Sequence.WithContinuation => interpretSequenceWithContinuation(sequence)
          case suspend: CallTree.Suspend                    => interpretSuspend(suspend)
          case noCont: CallTree.NoContinuation              => ZIO.succeed((None, accNodes ++ toNodes(noCont)))
          case record: CallTree.Record                      => done(CallState(record), Node.Record)
          case record: CallTree.Record.Transcribed          => done(CallState(record), Node.Record)
          case pay: CallTree.Pay                            => done(CallState(pay), Node.Pay)
          case gather: CallTree.Gather.Base                 =>
            val messageNodes = toNodes(gather.message)
            done(CallState.AwaitingDigits(gather, messageNodes), messageNodes*)
        })
    }

  @deprecated("Use CallTreeTester instead", "0.19.0")
  type Tester = CallTreeTester

  sealed trait SearchState[+A]
  object SearchState {
    case object Continue                                                          extends SearchState[Nothing]
    case class Found[A](matched: List[Node], remaining: List[Node], extracted: A) extends SearchState[A]
  }

  private val idCounter = new AtomicInteger(1)

  /** Creates a new tester for the given CallTree
    *
    * @param recordingUrls
    *   Makes up the URLs that the CallTree is given for recordings
    */
  def apply(
    callTree: CallTree,
    from: String = "+15551234567",
    to: String = "+15559876543",
    recordingUrls: TestBlobUrls = id => NonEmptyChunk(url"https://example.com" / id)
  ): UIO[CallTreeTester] =
    for {
      stateRef <- Ref.make(State(CallState.Ready(callTree), Nil))
      callInfo  = CallInfo(callId = s"test-call-info-${idCounter.getAndIncrement}", from = from, to = to)
    } yield new CallTreeTester(stateRef, callInfo, recordingUrls)
}

/** Represents a tester for a CallTree program */
class CallTreeTester private[CallTreeTester] (
  stateRef: Ref[CallTreeTester.State],
  callInfo: CallInfo,
  recordingUrls: TestBlobUrls
) {
  def callId = callInfo.callId

  /** Get the current state of the call */
  def currentState: UIO[CallTreeTester.CallState] = stateRef.get.map(_.callState)

  private def interpretTree(
    callTree: CallTree,
    accNodes: List[CallTreeTester.Node],
    refusedQuestion: Option[(CallTree, Int)]
  ) =
    CallTreeTester
      .interpretTree(callInfo, callTree, accNodes)
      .map { case (maybeCallState, nodes) =>
        val callState = (maybeCallState, refusedQuestion) match {
          case (Some(awaiting: CallTreeTester.CallState.AwaitingAnswer), Some((question, failedAttempts)))
              if awaiting.question eq question =>
            awaiting.withFailedAttempts(failedAttempts)
          case (other, _) => other.getOrElse(CallTreeTester.CallState.Ended)
        }
        CallTreeTester.State(callState, nodes)
      }

  private def update(state: CallTreeTester.State)         = stateRef.set(state).as(state.callState)
  private def update(callState: CallTreeTester.CallState) =
    stateRef.update(_.copy(callState = callState, refusedQuestion = None))

  /** Runs the handler of the answer to `awaiting`'s question, and moves on to what follows it */
  private def answer(
    awaiting: CallTreeTester.CallState.AwaitingAnswer
  )(callback: CallTree.Callback): Task[CallTreeTester.CallState] =
    callback
      .provideEnvironment(ZEnvironment(callInfo))
      .unright
      .flatMap {
        case Right(callTree) =>
          update(CallTreeTester.CallState.Ready(callTree)).as(CallTreeTester.CallState.Ready(callTree))
        case Left(reason)    =>
          val failedAttempts = awaiting.failedAttempts + 1
          val next           =
            CallTreeTester.CallState.Ready(CallTree.afterRefusal(awaiting.question, reason, failedAttempts))
          stateRef
            .update(_.copy(callState = next, refusedQuestion = Some(awaiting.question -> failedAttempts)))
            .as(next)
      }

  /** Advances the call to the next state */
  private def advance: Task[CallTreeTester.CallState] =
    stateRef.get
      .flatMap { state =>
        state.callState match {
          case CallTreeTester.CallState.Ready(callTree) =>
            interpretTree(callTree, state.accumulatedNodes, state.refusedQuestion)
              .flatMap(update)
          case other                                    =>
            ZIO.succeed(other)
        }
      }

  /** Generic send method that handles different awaiting states */
  private def sendToAwaitingState[R](expectedStateDescription: String)(
    extractHandler: PartialFunction[CallTreeTester.CallState, RIO[R, CallTreeTester.CallState]]
  ): RIO[R, CallTreeTester.CallState] =
    currentState.flatMap {
      extractHandler.orElse {
        case CallTreeTester.CallState.Ready(_) =>
          advance *> sendToAwaitingState(expectedStateDescription)(extractHandler)
        case other                             =>
          ZIO.fail(CallTreeTester.UnexpectedStateException(callId, expectedStateDescription, other))
      }
    }

  /** Expects that the call is waiting for digits and enters the specified digits
    */
  def sendDigits(digits: String): Task[CallTreeTester.CallState] = ZIO.logAnnotate("callId", callId) {
    sendToAwaitingState("AwaitingDigits state") {
      case awaiting @ CallTreeTester.CallState.AwaitingDigits(gather, _, _) =>
        answer(awaiting)(gather.handle(digits))
    } <*
      ZIO.logInfo(s" 🔢 Sent digits: ${CallTreeTester.highlight(digits)}")
  }

  /** Expects that the call is waiting for a recording and completes it */
  def sendRecording(
    audio: Chunk[Byte] = Chunk.empty,
    terminator: Option[RecordingResult.Terminator] = None
  ): RIO[TestClient, CallTreeTester.CallState] = ZIO.logAnnotate("callId", callId) {
    sendToAwaitingState("AwaitingRecording state") {
      case awaiting @ CallTreeTester.CallState.AwaitingRecording(record, _) =>
        recordingUrls
          .create(audio)
          .flatMap(url => answer(awaiting)(record.handle(url, terminator)))
    } <*
      ZIO.logInfo(s" 🎤 Sent recording: ${CallTreeTester.highlight(s"${audio.length} bytes")}")
  }

  /** Expects that the call is waiting for a transcribed recording and completes it
    *
    * @param transcriptionText
    *   What the caller said, empty if they said nothing, or `None` if it couldn't be transcribed
    */
  def sendTranscribedRecording(
    transcriptionText: Option[String],
    audio: Chunk[Byte] = Chunk.empty,
    terminator: Option[RecordingResult.Terminator] = None
  ): RIO[TestClient, CallTreeTester.CallState] = ZIO.logAnnotate("callId", callId) {
    sendToAwaitingState("AwaitingTranscribedRecording state") {
      case awaiting @ CallTreeTester.CallState.AwaitingTranscribedRecording(record, _) =>
        recordingUrls
          .create(audio)
          .flatMap(url => answer(awaiting)(record.handle(url, transcriptionText, terminator)))
    } <*
      ZIO.logInfo(s" 🎤 Sent transcribed recording: ${CallTreeTester.highlight(transcriptionText.toString)}")
  }

  /** Expects that the call is waiting for payment and provides the specified payment result
    */
  def sendPayment(paymentResult: PaymentResult): Task[CallTreeTester.CallState] =
    ZIO.logAnnotate("callId", callId) {
      sendToAwaitingState("AwaitingPayment state") { case CallTreeTester.CallState.AwaitingPayment(pay) =>
        CallTreeTester
          .evalCallback(callInfo, pay)(_.handle(paymentResult))
          .tap(update)
      } <*
        ZIO.logInfo(s" 💳 Sent payment info: ${CallTreeTester.highlight(paymentResult.toString)}")
    }

  /** Expects that the call has ended
    */
  def expectEnded: Task[CallTreeTester.CallState] = ZIO.logAnnotate("callId", callId) {
    currentState.flatMap {
      case ended @ CallTreeTester.CallState.Ended => ZIO.succeed(ended)
      case CallTreeTester.CallState.Ready(_)      => advance *> expectEnded
      case other                                  =>
        ZIO.fail(CallTreeTester.UnexpectedStateException(callId, "Ended state", other))
    } <*
      ZIO.logInfo(" 🏁 Call ended")
  }

  /** Returns the text of the next `Say` for which `f` is defined.
    *
    * State is advanced as necessary.
    *
    * @param description
    *   Description of the text to be expected. Used in error messages.
    * @param f
    *   Function that looks at a subset of nodes to find a match. If it doesn't consider the subset a match, it should
    *   return None. If it does consider the subset a match, it should return a tuple of two things: a value
    *   representing the search result, and the rest of the nodes after removing the result.
    */
  def search[A](description: String)(f: List[CallTreeTester.Node] => CallTreeTester.SearchState[A]): Task[A] =
    ZIO.logAnnotate("callId", callId) {
      def processText(nodes: List[CallTreeTester.Node]): Task[CallTreeTester.SearchState.Found[A]] = {
        @tailrec
        def loop(currentNodes: List[CallTreeTester.Node]): Task[CallTreeTester.SearchState.Found[A]] =
          f(currentNodes) match {
            case CallTreeTester.SearchState.Found(matched, remaining, extracted) =>
              ZIO.succeed(CallTreeTester.SearchState.Found(matched, remaining, extracted))
            case CallTreeTester.SearchState.Continue                             =>
              currentNodes match {
                case head :: tail => loop(tail)
                case Nil          =>
                  ZIO.fail(CallTreeTester.MissingExpectedTextException(callId, description, nodes))
              }
          }
        loop(nodes)
      }

      for {
        state <- stateRef.get
        found <- {
          state.callState match {
            case CallTreeTester.CallState.Ready(callTree)               =>
              interpretTree(callTree, state.accumulatedNodes, state.refusedQuestion)
                .flatMap { nextState =>
                  processText(nextState.accumulatedNodes)
                    .tap(found => update(nextState.copy(accumulatedNodes = found.remaining)))
                }
            case _ if state.accumulatedNodes.nonEmpty                   =>
              processText(state.accumulatedNodes)
                .tap(found => update(state.copy(accumulatedNodes = found.remaining)))
            case CallTreeTester.CallState.AwaitingDigits(_, message, _) =>
              processText(message)
                .tap(found => update(state.copy(accumulatedNodes = found.remaining)))
            case other                                                  =>
              ZIO.fail(CallTreeTester.UnexpectedStateException(callId, s"to hear '$description'", other))
          }
        }
        _     <-
          ZIO.logInfo(s""" 👂 Heard ${found.matched.map("\n • " + _).mkString}
                         |   => Matched '${CallTreeTester.highlight(found.extracted.toString)}'""".stripMargin)
      } yield found.extracted
    }

  def nextSayWith(text: String): Task[String] =
    search(text) {
      case CallTreeTester.Node.Say(say) :: others =>
        val i = say.indexOf(text)
        if (i < 0)
          CallTreeTester.SearchState.Continue
        else {
          val (incl, remnant) = say.splitAt(i + text.length)
          CallTreeTester.SearchState.Found(
            matched = List(CallTreeTester.Node.Say(incl)),
            remaining = if (remnant.isEmpty) others else CallTreeTester.Node.Say(remnant) :: others,
            extracted = say
          )
        }
      case _                                      =>
        CallTreeTester.SearchState.Continue
    }

  /** Expects that the call will say the given text, automatically advancing if needed
    */
  def expectAndCollectAll(texts: String*): Task[(Seq[String], CallTreeTester.CallState)] =
    ZIO
      .foreach(texts)(nextSayWith)
      .zip(currentState)

  def expect(texts: String*): Task[CallTreeTester.CallState] = expectAndCollectAll(texts*).map(_._2)

  def expectAndSend(texts: String*)(digits: String): Task[CallTreeTester.CallState] =
    expect(texts*) *> sendDigits(digits)

  private val pressRegex = s"Press (\\d+) .*".r

  def choose(option: String): Task[CallTreeTester.CallState] =
    for {
      key <- search(s"Menu option $option") {
               case (withNum @ CallTreeTester.Node.Say(pressRegex(num))) ::
                   (withOption @ CallTreeTester.Node.Say(s)) ::
                   others if s.contains(option) =>
                 CallTreeTester.SearchState.Found(List(withNum, withOption), others, num)
               case _ =>
                 CallTreeTester.SearchState.Continue
             }
      res <- sendDigits(key)
    } yield res
}
