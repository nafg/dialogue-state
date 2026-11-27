package io.github.nafg.dialoguestate

import java.time.format.{DateTimeFormatter, FormatStyle}
import java.time.{Instant, LocalDate, LocalTime, ZoneId}

case class ToSay[-A](toSay: A => String) {
  // noinspection ScalaUnusedSymbol
  def contramap[B](f: B => A) = new ToSay[B](b => toSay(f(b)))
}

object ToSay {
  def apply[A](implicit A: ToSay[A]) = A

  def make[A](f: A => String): ToSay[A] = new ToSay(f)

  implicit val toSayBoolean: ToSay[Boolean]     = make {
    case true  => "Yes"
    case false => "No"
  }
  implicit val toSayInt: ToSay[Int]             = new ToSay(_.toString)
  implicit val toSayString: ToSay[String]       = new ToSay(identity)
  implicit val toSayLocalDate: ToSay[LocalDate] = ToSay { localDate =>
    localDate.format(DateTimeFormatter.ofLocalizedDate(FormatStyle.FULL))
  }
  implicit val toSayLocalTime: ToSay[LocalTime] =
    ToSay(_.format(DateTimeFormatter.ofLocalizedTime(FormatStyle.SHORT)))
  implicit val toSaySay: ToSay[CallTree.Say]    = new ToSay(_.text)

  /** Says each character on its own, so "1234" is said "1 2 3 4" rather than as one number */
  val digitByDigit: ToSay[String] = make(_.mkString(" "))

  /** Says an amount of money as dollars and cents, e.g. 123.1 as "123 dollars and 10 cents". Fractions of a cent are
    * dropped.
    */
  val dollarsAndCents: ToSay[BigDecimal] = make { amount =>
    val inCents = amount.setScale(2, BigDecimal.RoundingMode.DOWN)
    val dollars = inCents.toBigInt
    val cents   = ((inCents - BigDecimal(dollars)) * 100).toInt

    def count(n: BigInt, unit: String) = if (n == 1) s"$n $unit" else s"$n ${unit}s"

    if (cents == 0) count(dollars, "dollar")
    else if (dollars == 0) count(cents, "cent")
    else s"${count(dollars, "dollar")} and ${count(cents, "cent")}"
  }

  /** Says the date an instant falls on in `zone`, in the default locale's long style (e.g. "February 28, 2026") */
  def longDate(zone: ZoneId): ToSay[Instant] =
    make(instant => DateTimeFormatter.ofLocalizedDate(FormatStyle.LONG).format(instant.atZone(zone)))

  case class Said(override val toString: String) extends AnyVal
  object Said {
    implicit def convert[A](x: A)(implicit z: ToSay[A]): Said = Said(z.toSay(x))
  }

  case class Interpolator(stringContext: StringContext) extends AnyVal {
    def say(args: Said*): CallTree.Say = CallTree.Say(stringContext.s(args*))
  }

  implicit def interpolator(sc: StringContext): Interpolator = Interpolator(sc)
}
