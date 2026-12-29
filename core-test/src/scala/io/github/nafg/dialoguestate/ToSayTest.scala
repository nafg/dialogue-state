package io.github.nafg.dialoguestate

import java.time.format.{DateTimeFormatter, FormatStyle}
import java.time.{Instant, LocalDate, ZoneId}

import zio.test.*

object ToSayTest extends ZIOSpecDefault {
  override def spec: Spec[Any, Nothing] = suite("ToSay")(
    test("digitByDigit says each digit on its own") {
      assertTrue(ToSay.digitByDigit.toSay("1204") == "1 2 0 4")
    },
    test("dollarsAndCents says dollars and cents") {
      val say = ToSay.dollarsAndCents.toSay
      assertTrue(
        say(BigDecimal("123.1")) == "123 dollars and 10 cents",
        say(BigDecimal("5")) == "5 dollars",
        say(BigDecimal("1.01")) == "1 dollar and 1 cent",
        say(BigDecimal("0.5")) == "50 cents",
        say(BigDecimal("2.999")) == "2 dollars and 99 cents"
      )
    },
    test("longDate says the date in the given time zone") {
      // Already March 1st in UTC, still February 28th in New York
      val instant  = Instant.parse("2026-03-01T03:00:00Z")
      val expected = DateTimeFormatter.ofLocalizedDate(FormatStyle.LONG).format(LocalDate.of(2026, 2, 28))
      assertTrue(ToSay.longDate(ZoneId.of("America/New_York")).toSay(instant) == expected)
    }
  )
}
