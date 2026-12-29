package io.github.nafg.dialoguestate.test

import io.github.nafg.dialoguestate.{CallTree, Menu}

import zio.ZIO
import zio.prelude.NonEmptyList
import zio.test.*

object MenuExtraKeysTest extends ZIOSpecDefault {
  private def colorMenu =
    new Menu[String](CallTree.Say("Pick a color."), NonEmptyList("red", "blue")) {
      override protected def extraKeys: Seq[Menu.ExtraKey] =
        List(Menu.ExtraKey('*', "to go back", ZIO.succeed(CallTree.Say("Going back"))))

      override protected def handleChoice: String => CallTree.Callback = color =>
        ZIO.succeed(CallTree.Say(s"You chose $color"))
    }

  override def spec: Spec[Any, Throwable] = suite("Menu extra keys")(
    test("the menu announces its extra keys after its choices") {
      for {
        tester <- CallTreeTester(colorMenu)
        _      <- tester.expect("Press 1 for", "red", "Press 2 for", "blue", "Press star to go back")
      } yield assertCompletes
    },
    test("pressing an extra key runs its action") {
      for {
        tester <- CallTreeTester(colorMenu)
        _      <- tester.sendDigits("*")
        _      <- tester.expect("Going back")
      } yield assertCompletes
    },
    test("numbered choices still work") {
      for {
        tester <- CallTreeTester(colorMenu)
        _      <- tester.sendDigits("2")
        _      <- tester.expect("You chose blue")
      } yield assertCompletes
    }
  )
}
