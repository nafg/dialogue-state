package io.github.nafg.dialoguestate

import io.github.nafg.dialoguestate.ToSay.interpolator

import zio.ZIO
import zio.prelude.NonEmptyList

abstract class Menu[A: ToSay](
  title: CallTree.NoContinuation,
  override val choices: NonEmptyList[A],
  preposition: String = "for"
) extends Menu.Base[A](title, preposition)
//noinspection ScalaUnusedSymbol
object Menu {
  abstract class YesNo(title: CallTree.NoContinuation) extends Menu[Boolean](title, NonEmptyList(true, false))

  /** A key a menu accepts besides its numbered choices, announced after them as "Press `key` `description`".
    *
    * @param description
    *   what pressing the key does, worded to follow "Press star", e.g. "to go back"
    */
  case class ExtraKey(key: DTMF, description: String, action: CallTree.Callback)

  abstract class Base[A: ToSay](title: CallTree.NoContinuation, preposition: String = "for")
      extends CallTree.Gather.Base(actionOnEmptyResult = true, finishOnKey = None) {
    protected def choices: NonEmptyList[A]

    /** Keys accepted besides the numbered choices. None may be one of the choices' numbers. */
    protected def extraKeys: Seq[ExtraKey] = Nil

    final override def numDigits = Some((choices.length + 1).toString.length)

    private val withNums: LazyList[(String, A)] = LazyList.from(1).map(_.toString).zip(choices.toCons)

    override def message =
      title &:
        withNums.foldLeft[CallTree.NoContinuation](CallTree.empty) { case (agg, (n, d)) =>
          agg &: say"Press $n $preposition" &: CallTree.Say(d) &: CallTree.Pause()
        } &:
        CallTree.traverse(extraKeys)(extraKey => say"Press ${extraKey.key} ${extraKey.description}" &: CallTree.Pause())

    private lazy val WithNumsMap = withNums.toMap

    private lazy val ExtraKeysMap = {
      val byKey   = extraKeys.map(extraKey => extraKey.key.toString -> extraKey.action).toMap
      val clashes = byKey.keySet.intersect(WithNumsMap.keySet)
      require(clashes.isEmpty, s"Extra keys ${clashes.mkString(", ")} are also choice numbers in $getClass")
      byKey
    }

    final override def handle = {
      case ""                   => ZIO.fail(Left("Please make a selection"))
      case ExtraKeysMap(action) => action
      case WithNumsMap(a)       => handleChoice(a)
      case _                    => ZIO.fail(Left("That is not one of the choices"))
    }

    protected def handleChoice: A => CallTree.Callback
  }

  trait Options extends Enumeration {

    /** Like [[Value]] but uses [[sourcecode.Name]] for the name */
    protected def sourcecodeNamedValue(implicit name: sourcecode.Name): Value = Value(name.value)

    implicit def toSay: ToSay[Value] = ToSay { value =>
      value.toString
    }

    abstract class Menu(title: CallTree.NoContinuation, preposition: String = "for")
        extends Base[Value](title, preposition) {
      override protected lazy val choices =
        NonEmptyList
          .fromIterableOption(values.filter(handleOption.isDefinedAt(_)): @unchecked)
          .getOrElse(sys.error(s"No options are handled by $getClass.handleChoice"))

      protected def handleOption: PartialFunction[Value, CallTree.Callback]

      final override protected def handleChoice: Value => CallTree.Callback =
        handleOption
          .orElse { case _ => ZIO.fail(Left("That is not one of the choices")) }
    }
  }
}
