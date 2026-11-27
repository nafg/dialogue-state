package io.github.nafg.dialoguestate

import io.github.nafg.dialoguestate.ToSay.interpolator

import zio.ZIO
import zio.prelude.data.Optional

/** Asks the caller to enter a number, and passes it to `handleNumber` once it is valid and, if `readBack` is set,
  * confirmed. An entry that isn't a number or is out of range is refused with the reason and asked for again. An empty
  * entry is asked for again without a reason.
  *
  * @param min
  *   the lowest number accepted, if any
  * @param max
  *   the highest number accepted, if any
  */
abstract class NumberEntry(
  prompt: CallTree.NoContinuation,
  min: Option[Int] = None,
  max: Option[Int] = None,
  finishOnKey: Optional[DTMF] = Optional.Present('#'),
  numDigits: Optional[Int] = Optional.Absent,
  timeout: Int = 5
) extends CallTree.Gather(
      actionOnEmptyResult = true,
      finishOnKey = finishOnKey,
      numDigits = numDigits,
      timeout = timeout
    ) {

  /** How to say the entered number back to the caller to confirm it, or `None` to accept it without asking */
  protected def readBack: Option[ToSay[Int]] = None

  protected def handleNumber(number: Int): CallTree.Callback

  override def message: CallTree.NoContinuation = prompt

  private def confirm(number: Int, toSay: ToSay[Int]) =
    new Menu.YesNo(say"You entered ${toSay.toSay(number)}, is that correct?") {
      override protected def handleChoice: Boolean => CallTree.Callback = {
        case true  => handleNumber(number)
        case false => ZIO.succeed(NumberEntry.this)
      }
    }

  override def handle: String => CallTree.Callback = {
    case ""    => ZIO.succeed(this)
    case entry =>
      entry.toIntOption match {
        case None                                   => ZIO.fail(Left("That is not a valid number."))
        case Some(number) if min.exists(number < _) =>
          ZIO.fail(Left(s"You entered $number, but that number is too low."))
        case Some(number) if max.exists(number > _) =>
          ZIO.fail(Left(s"You entered $number, but that number is too high."))
        case Some(number)                           =>
          readBack match {
            case None        => handleNumber(number)
            case Some(toSay) => ZIO.succeed(confirm(number, toSay))
          }
      }
  }
}
