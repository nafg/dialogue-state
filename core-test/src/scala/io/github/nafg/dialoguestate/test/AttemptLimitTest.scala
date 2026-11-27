package io.github.nafg.dialoguestate.test

import io.github.nafg.dialoguestate.CallTree

import zio.ZIO
import zio.test.*

object AttemptLimitTest extends ZIOSpecDefault {

  /** A question no answer satisfies */
  private class Unanswerable(limit: Option[Int]) extends CallTree.Gather {
    override def message: CallTree.NoContinuation    = CallTree.Say("Enter the secret code.")
    override def handle: String => CallTree.Callback = _ => ZIO.fail(Left("Wrong code."))
    override def maxAttempts: Option[Int]            = limit
    override def tooManyAttempts: CallTree           = CallTree.Say("Too many tries. Goodbye.")
  }

  override def spec: Spec[Any, Throwable] = suite("Attempt limits")(
    test("after the last allowed failure, tooManyAttempts follows instead of asking again") {
      for {
        tester <- CallTreeTester(new Unanswerable(Some(2)))
        _      <- tester.sendDigits("1")
        _      <- tester.expect("Wrong code.", "Enter the secret code.")
        _      <- tester.sendDigits("2")
        _      <- tester.expect("Wrong code.", "Too many tries. Goodbye.")
        _      <- tester.expectEnded
      } yield assertCompletes
    },
    test("without a limit, the question is asked again after every failure") {
      for {
        tester <- CallTreeTester(new Unanswerable(None))
        _      <- ZIO.foreachDiscard(1 to 5)(n => tester.sendDigits(n.toString) *> tester.expect("Wrong code."))
        _      <- tester.expect("Enter the secret code.")
      } yield assertCompletes
    }
  )
}
