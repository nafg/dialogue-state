package io.github.nafg.dialoguestate.test

import io.github.nafg.dialoguestate.{CallTree, NumberEntry, ToSay}

import zio.ZIO
import zio.test.*

object NumberEntryTest extends ZIOSpecDefault {
  private class AskChildren(readBackWith: Option[ToSay[Int]] = None)
      extends NumberEntry(CallTree.Say("How many children?"), min = Some(1), max = Some(16)) {
    override protected def readBack: Option[ToSay[Int]] = readBackWith

    override protected def handleNumber(number: Int): CallTree.Callback =
      ZIO.succeed(CallTree.Say(s"Got $number"))
  }

  /** The text of the next thing said */
  private def nextSay(tester: CallTreeTester) =
    tester.search("anything said") {
      case CallTreeTester.Node.Say(text) :: rest =>
        CallTreeTester.SearchState.Found(List(CallTreeTester.Node.Say(text)), rest, text)
      case _                                     => CallTreeTester.SearchState.Continue
    }

  override def spec: Spec[Any, Throwable] = suite("NumberEntry")(
    test("a valid number is passed on") {
      for {
        tester <- CallTreeTester(new AskChildren)
        _      <- tester.sendDigits("12")
        _      <- tester.expect("Got 12")
      } yield assertCompletes
    },
    test("a number out of range is refused, and asked again") {
      for {
        tester <- CallTreeTester(new AskChildren)
        _      <- tester.sendDigits("20")
        _      <- tester.expect("too high", "How many children?")
        _      <- tester.sendDigits("0")
        _      <- tester.expect("too low", "How many children?")
        _      <- tester.sendDigits("3")
        _      <- tester.expect("Got 3")
      } yield assertCompletes
    },
    test("an entry that is not a number is refused, and asked again") {
      for {
        tester <- CallTreeTester(new AskChildren)
        _      <- tester.sendDigits("1*2")
        _      <- tester.expect("not a valid number", "How many children?")
      } yield assertCompletes
    },
    test("an empty entry asks again without an error") {
      for {
        tester <- CallTreeTester(new AskChildren)
        _      <- tester.sendDigits("")
        said   <- nextSay(tester)
      } yield assertTrue(said == "How many children?")
    },
    test("read-back: no asks again, yes passes the number on") {
      for {
        tester <- CallTreeTester(new AskChildren(readBackWith = Some(ToSay.digitByDigit.contramap(_.toString))))
        _      <- tester.sendDigits("12")
        _      <- tester.expect("You entered 1 2, is that correct?")
        _      <- tester.choose("No")
        _      <- tester.expect("How many children?")
        _      <- tester.sendDigits("13")
        _      <- tester.expect("You entered 1 3, is that correct?")
        _      <- tester.choose("Yes")
        _      <- tester.expect("Got 13")
      } yield assertCompletes
    }
  )
}
