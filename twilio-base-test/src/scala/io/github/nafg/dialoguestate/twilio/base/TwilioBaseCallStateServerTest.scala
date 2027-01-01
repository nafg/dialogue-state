package io.github.nafg.dialoguestate.twilio.base

import io.github.nafg.dialoguestate.{CallTree, Menu, PaymentResult, RecordingResult}

import zio.*
import zio.http.*
import zio.prelude.NonEmptyList
import zio.test.*

object TwilioBaseCallStateServerTest extends ZIOSpecDefault {
  private object record extends CallTree.Record {
    override def handle(recordingUrl: URL, terminator: Option[RecordingResult.Terminator]): CallTree.Callback =
      ZIO.succeed(CallTree.Say(s"Got the recording at ${recordingUrl.encode}"))
  }

  private object sayTerminator extends CallTree.Record {
    override def handle(recordingUrl: URL, terminator: Option[RecordingResult.Terminator]): CallTree.Callback =
      ZIO.succeed(CallTree.Say(terminator.toString))
  }

  private object sayText extends CallTree.Record.Transcribed {
    override def handle(
      recordingUrl: URL,
      transcriptionText: Option[String],
      terminator: Option[RecordingResult.Terminator]
    ): CallTree.Callback =
      ZIO.succeed(CallTree.Say(transcriptionText.getOrElse("No text")))
  }

  private object menu extends Menu[String](CallTree.Say("Main menu"), NonEmptyList("sales")) {
    override protected def handleChoice: String => CallTree.Callback = _ => ZIO.succeed(CallTree.Say("Sales"))
  }

  private def say(text: String) = List(Node.Say(text, TestCall.voice))

  private object optionalThenRecord extends CallTree.Gather() {
    override def message: CallTree.NoContinuation    = CallTree.Say("Press a key to skip")
    override def handle: String => CallTree.Callback = _ => ZIO.succeed(record)
  }

  private def asksForDigits(nodes: List[Node]) = nodes.exists(_.isInstanceOf[Node.Gather])

  /** The key that the caller is asked to press to show they are there */
  private def pressToContinue(nodes: List[Node]): Option[String] = {
    val Question = "Are you still there\\? Press (\\d) to continue\\.".r
    nodes
      .collect { case gather: Node.Gather => gather.children }
      .flatten
      .collectFirst { case Node.Say(Question(key), _) => key }
  }

  override def spec: Spec[Any, Any] = suite("TwilioBaseCallStateServer")(
    test("after a failed recording, the caller is asked to record again and the call continues") {
      for {
        call  <- TestCall(record)
        first <- call.advanceToRecord
        _     <- call.sendRecordingFailed(first)
        retry <- call.advanceToRecord
        _     <- call.sendRecordingCompleted(retry, "https://example.com/recording")
        after <- call.advance
      } yield assertTrue(after == say("Got the recording at https://example.com/recording"))
    },
    test("a callback about an earlier recording doesn't answer the one the call is waiting for") {
      for {
        call    <- TestCall(record)
        earlier <- call.advanceToRecord
        _       <- call.sendRecordingFailed(earlier)
        current <- call.advanceToRecord
        _       <- call.sendRecordingCompleted(earlier, "https://example.com/earlier")
        _       <- call.sendRecordingCompleted(current, "https://example.com/current")
        after   <- call.advance
      } yield assertTrue(after == say("Got the recording at https://example.com/current"))
    },
    test("the call tree is told which key ended the recording, even if it was not ready right away") {
      for {
        call    <- TestCall(sayTerminator)
        record  <- call.advanceToRecord
        waiting <- call.advanceWithKey('#').fork
        _       <- TestClock.adjust(5.seconds)
        _       <- waiting.await
        _       <- call.sendRecordingCompleted(record, "https://example.com/recording")
        said    <- call.advance
      } yield assertTrue(said == say(Some(RecordingResult.Terminator.Key('#')).toString))
    },
    test("a caller who keeps waiting for a recording hears something else after the first time, and less often") {
      for {
        call   <- TestCall(record)
        _      <- call.advanceToRecord
        first  <- call.advanceWithKey('#').fork
        _      <- TestClock.adjust(5.seconds)
        said1  <- first.join.flip
        second <- call.advance.fork
        _      <- TestClock.adjust(7.seconds)
        early  <- second.poll
        _      <- TestClock.adjust(500.millis)
        said2  <- second.join.flip
      } yield assertTrue(
        said1 == Left("Please wait..."),
        early.isEmpty,
        said2 == Left("We're still working on it. Thank you for your patience.")
      )
    },
    test("after a hangup, the call tree gets the recording with text that takes 7 seconds") {
      for {
        call   <- TestCall(sayText)
        record <- call.advanceToRecord
        _      <- call.sendRecordingCompleted(record, "https://example.com/recording")
        last   <- call.advanceAfterHangup.fork
        _      <- TestClock.adjust(7.seconds)
        _      <- call.sendTranscriptionCompleted(record, "hello")
        said   <- last.join
      } yield assertTrue(said == say("hello"))
    },
    test("after a hangup, the call tree gets the recording without text that takes too long") {
      for {
        call   <- TestCall(sayText)
        record <- call.advanceToRecord
        _      <- call.sendRecordingCompleted(record, "https://example.com/recording")
        last   <- call.advanceAfterHangup.fork
        _      <- TestClock.adjust(10.seconds)
        said   <- last.join
      } yield assertTrue(said == say("No text"))
    },
    test("after a hangup, the call tree gets a recording that takes 6 seconds, without its text") {
      for {
        call   <- TestCall(sayText)
        record <- call.advanceToRecord
        last   <- call.advanceAfterHangup.fork
        _      <- TestClock.adjust(6.seconds)
        _      <- call.sendRecordingCompleted(record, "https://example.com/recording")
        _      <- TestClock.adjust(9.seconds)
        said   <- last.join
      } yield assertTrue(said == say("No text"))
    },
    test("a recording is handled once, even if the caller ends it with a key and hangs up before it's ready") {
      for {
        timesHandled <- Ref.make(0)
        call         <- TestCall(new CallTree.Record {
                          override def handle(url: URL, terminator: Option[RecordingResult.Terminator]): CallTree.Callback =
                            timesHandled.update(_ + 1).as(CallTree.Say("Thank you"))
                        })
        record       <- call.advanceToRecord
        afterKey     <- call.advanceWithKey('#').fork
        _            <- TestClock.adjust(500.millis)
        last         <- call.advanceAfterHangup.fork
        _            <- TestClock.adjust(500.millis)
        _            <- call.sendRecordingCompleted(record, "https://example.com/recording")
        _            <- afterKey.await *> last.await
        times        <- timesHandled.get
      } yield assertTrue(times == 1)
    },
    test("a recording that the program fails to handle is given to it again by the last request") {
      for {
        hasFailed <- Ref.make(false)
        call      <- TestCall(new CallTree.Record {
                       override def handle(url: URL, terminator: Option[RecordingResult.Terminator]): CallTree.Callback =
                         ZIO
                           .fail(Right(new RuntimeException("Couldn't save the recording")))
                           .delay(1.second)
                           .unlessZIO(hasFailed.getAndSet(true))
                           .as(CallTree.Say("Thank you"))
                     })
        record    <- call.advanceToRecord
        afterKey  <- call.advanceWithKey('#').fork
        _         <- TestClock.adjust(500.millis)
        last      <- call.advanceAfterHangup.fork
        _         <- TestClock.adjust(500.millis)
        _         <- call.sendRecordingCompleted(record, "https://example.com/recording")
        _         <- TestClock.adjust(1.second)
        outcomes  <- afterKey.await <*> last.await
      } yield assertTrue(List(outcomes._1, outcomes._2).count(_.isSuccess) == 1)
    },
    test("a caller who wasn't heard is told so, and asked to record again") {
      for {
        call  <- TestCall(record)
        first <- call.advanceToRecord
        _     <- call.sendRecordingAbsent(first)
        retry <- call.advance
      } yield assertTrue(
        retry.startsWith(say("We didn't hear anything. Please try again.")),
        retry.exists(_.isInstanceOf[Node.Record])
      )
    },
    test("a caller who hasn't pressed a key for too long is asked to, though no prompt is repeating") {
      for {
        call    <- TestCall(optionalThenRecord, presenceCheck = Some(5.minutes))
        _       <- call.advance
        records <- call.advanceWithDigits("").map(_.collect { case record: Node.Record => record })
        _       <- TestClock.adjust(5.minutes)
        _       <- ZIO.foreach(records)(call.sendRecordingAbsent)
        asked   <- call.advance
        last    <- call.advance
      } yield assertTrue(records.length == 1, pressToContinue(asked).isDefined, last == say("Goodbye."))
    },
    test("pressing the key the caller is asked for resumes the call where it was") {
      for {
        call    <- TestCall(menu, presenceCheck = Some(5.minutes))
        _       <- call.advance
        _       <- TestClock.adjust(5.minutes)
        asked   <- call.advanceWithDigits("")
        resumed <- call.advanceWithDigits(pressToContinue(asked).mkString)
        again   <- call.advance
        prompt   = resumed.collect { case gather: Node.Gather => gather.children }.flatten
      } yield assertTrue(
        pressToContinue(asked).isDefined,
        resumed.startsWith(say("Please make a selection")),
        say("Main menu").forall(prompt.contains(_)),
        asksForDigits(again)
      )
    },
    test("the key asked for resumes the call even if the limit is zero") {
      for {
        call    <- TestCall(menu, presenceCheck = Some(Duration.Zero))
        asked   <- call.advance
        resumed <- call.advanceWithDigits(pressToContinue(asked).mkString)
      } yield assertTrue(pressToContinue(asked).isDefined, asksForDigits(resumed), pressToContinue(resumed).isEmpty)
    },
    test("a caller is asked if the limit passes while their recording is awaited") {
      val recordThenMenu = new CallTree.Record {
        override def handle(url: URL, terminator: Option[RecordingResult.Terminator]): CallTree.Callback =
          ZIO.succeed(menu)
      }
      for {
        call    <- TestCall(recordThenMenu, presenceCheck = Some(3.seconds))
        record  <- call.advanceToRecord
        waiting <- call.advance.fork
        _       <- TestClock.adjust(4.seconds)
        _       <- call.sendRecordingCompleted(record, "https://example.com/recording")
        asked   <- waiting.join
      } yield assertTrue(pressToContinue(asked).isDefined)
    },
    test("a recording that reaches its maximum length doesn't count as a key press") {
      lazy val again: CallTree.Record = new CallTree.Record {
        override def handle(url: URL, terminator: Option[RecordingResult.Terminator]): CallTree.Callback =
          ZIO.succeed(again)
      }
      for {
        call   <- TestCall(again, presenceCheck = Some(5.minutes))
        record <- call.advanceToRecord
        _      <- call.sendRecordingCompleted(record, "https://example.com/recording")
        _      <- TestClock.adjust(5.minutes)
        asked  <- call.advanceWithDigits("timeout")
      } yield assertTrue(pressToContinue(asked).isDefined)
    },
    test("a payment that shows keys were pressed puts off asking the caller whether they are there") {
      val payThenMenu                         = new CallTree.Pay.OneTime("Order") {
        override def handle(paymentResult: PaymentResult): CallTree.Callback = ZIO.succeed(menu)
      }
      def isAskedAfter(result: PaymentResult) =
        for {
          call <- TestCall(payThenMenu, presenceCheck = Some(5.minutes))
          _    <- call.advance
          _    <- TestClock.adjust(5.minutes)
          next <- call.advanceWithPaymentResult(result)
        } yield pressToContinue(next).isDefined
      for {
        paid        <- isAskedAfter(PaymentResult.Success("token", None, None, None, None, None))
        interrupted <- isAskedAfter(PaymentResult.Failure.CallerInterruptedWithStar)
        failed      <- isAskedAfter(PaymentResult.Failure.TooManyFailedAttempts)
      } yield assertTrue(!paid, !interrupted, failed)
    },
    test("pressing a key other than the one asked for ends the call") {
      for {
        call  <- TestCall(menu, presenceCheck = Some(5.minutes))
        _     <- call.advance
        _     <- TestClock.adjust(5.minutes)
        asked <- call.advance
        last  <- call.advanceWithDigits(pressToContinue(asked).map(key => (key.toInt % 9 + 1).toString).mkString)
      } yield assertTrue(last == say("Goodbye."))
    },
    test("a key press puts off asking the caller whether they are there") {
      for {
        call    <- TestCall(menu, presenceCheck = Some(5.minutes))
        _       <- call.advance
        _       <- TestClock.adjust(4.minutes)
        _       <- call.advanceWithDigits("9")
        _       <- TestClock.adjust(4.minutes)
        repeats <- call.advance
      } yield assertTrue(pressToContinue(repeats).isEmpty)
    },
    test("without a presence check, a silent caller is never asked") {
      for {
        call    <- TestCall(menu)
        _       <- call.advance
        _       <- TestClock.adjust(1.day)
        repeats <- call.advance
      } yield assertTrue(pressToContinue(repeats).isEmpty, asksForDigits(repeats))
    }
  ) @@ TestAspect.timeout(30.seconds)
}
