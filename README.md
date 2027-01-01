# dialogue-state

Write phone menus (IVR) for Twilio and Telnyx as ordinary, composable, type-safe Scala values on ZIO — with one HTTP server that tracks where each call is.

## Why dialogue-state?

Building an IVR with raw TwiML or TeXML splits a single phone conversation across dozens of HTTP endpoints. You have to thread conversation state through query strings or a database, manually wire `<Gather>` and `<Record>` action URLs, parse form parameters by string name, and deploy to a tunnel just to test a menu branch.

`dialogue-state` turns that inside out:

- **One call flow, one Scala value.** Menus, prompts, digit prompts, recordings, and payments are immutable `CallTree` values. Local variables stay in Scala closures instead of query parameters.
- **One server manages call state.** `TwilioCallStateServer` and `TelnyxCallStateServer` expose a single webhook endpoint, track each active call's state in memory by `CallSid`, and render TwiML or TeXML for each turn.
- **Type-safe input and speech.** Menus number their own choices, `ToSay` formats domain values for speech, and `CallTree.Failure` separates caller-facing validation errors (which re-ask automatically) from unexpected failures.
- **Fast unit tests without webhooks.** `CallTreeTester` drives a `CallTree` in memory by simulating a caller: assert what was spoken, press digits, choose menu items by label, and send recordings or payment results.

## Quick start

Here is a small support line with a menu, a digit prompt that validates input, a voicemail recording, and the Twilio server that serves it:

```scala
import io.github.nafg.dialoguestate.*
import io.github.nafg.dialoguestate.ToSay.interpolator
import io.github.nafg.dialoguestate.twilio.{
  TwilioCallStateServer,
  TwilioRequestVerificationMiddlewareService
}
import io.github.nafg.dialoguestate.twilio.base.Voice
import zio.*
import zio.http.*
import zio.prelude.NonEmptyList

object SupportLine {
  val orderStatus: CallTree = new CallTree.Gather(numDigits = 4) {
    override def message: CallTree.NoContinuation = say"Please enter your 4-digit order number."
    override def handle  = {
      case digits if digits.length == 4 && digits.forall(_.isDigit) =>
        ZIO.succeed(say"Order $digits is out for delivery. Goodbye.")
      case _                                                        =>
        CallTree.invalid("That doesn't look like a 4-digit order number.")
    }
  }

  val voicemail: CallTree =
    say"Please leave a message after the beep, then press pound." &:
      new CallTree.Record() {
        override def handle(
          recordingUrl: URL,
          terminator: Option[RecordingResult.Terminator]
        ): CallTree.Callback =
          ZIO.serviceWithZIO[CallInfo] { info =>
            ZIO.logInfo(s"Voicemail from ${info.from}: ${recordingUrl.encode}")
              .as(say"Thank you. We received your message and will call you back.")
          }
      }

  val mainMenu: CallTree = new Menu(
    title = say"Welcome to Acme Support.",
    choices = NonEmptyList("order status", "leave a message"),
    preposition = "for"
  ) {
    override protected def handleChoice = {
      case "order status"    => ZIO.succeed(orderStatus)
      case "leave a message" => ZIO.succeed(voicemail)
    }
  }
}

object Main extends ZIOAppDefault {
  override def run: Task[Nothing] =
    System
      .env("TWILIO_AUTH_TOKEN")
      .someOrFail(new RuntimeException("Missing TWILIO_AUTH_TOKEN"))
      .flatMap { authToken =>
        val server = new TwilioCallStateServer(
          rootPath = Path.root / "voice",
          mainCallTree = ZIO.succeed(SupportLine.mainMenu),
          voice = Voice("Polly.Joanna"),
          requestVerificationMiddlewareService =
            new TwilioRequestVerificationMiddlewareService(authToken)
        )
        server.serve.provide(Server.defaultWithPort(8080))
      }
}
```

Point your Twilio phone number's voice webhook at `https://<your-host>/voice/call`. When a call arrives, the server evaluates `mainCallTree`, sends TwiML for the menu, stores the call's state, and handles each subsequent webhook on the same URL.

## Core concepts

### `CallTree`

Every call flow is built from two sealed branches of `CallTree`:

- **`CallTree.NoContinuation`** — actions that do not wait for caller input:
  - `CallTree.Say(text)` (or the `say"..."` interpolator) — text-to-speech.
  - `CallTree.Play(url)` — play an audio file from a `zio.http.URL`.
  - `CallTree.Pause(length)` — pause for a `java.time.Duration` (defaults to 1 second).
  - Helpers: `CallTree.empty`, `CallTree(a, b, ...)`, `CallTree.fromSeq`, `CallTree.fromOption`, `CallTree.traverse`, and `.when(cond)` / `.unless(cond)`.
- **`CallTree.HasContinuation`** — actions that wait for the caller and resume with a `CallTree.Callback`:
  - `CallTree.Gather` — speaks `message: CallTree.NoContinuation` and collects DTMF digits (`actionOnEmptyResult`, `finishOnKey`, `numDigits`, `timeout`), then calls `handle: String => CallTree.Callback`.
  - `Menu[A]` — a `Gather` subclass that takes a `title` and `NonEmptyList[A]` (with `ToSay[A]`), speaks `"Press 1 for ..."` with pauses, computes `numDigits`, and dispatches to `handleChoice: A => CallTree.Callback`. Also provides `Menu.YesNo` and `Menu.Options` (an `Enumeration` whose `Menu` only reads options handled by your partial function `handleOption`).
  - `CallTree.Record` — records caller audio (`maxLength`, `finishOnKey`, `silenceTimeout`), then calls `handle(recordingUrl: URL, terminator: Option[RecordingResult.Terminator])`, where `terminator` is `RecordingResult.Terminator.Hangup` or `RecordingResult.Terminator.Key(dtmf)`.
  - `CallTree.Record.Transcribed` — like `Record`, but also passes `transcriptionText: Option[String]` to `handle`.
  - `CallTree.Pay` (`Pay.OneTime`, `Pay.Reusable`, `Pay.PaymentMethod`) — collects payment details (Twilio only) with optional `Pay.Prompt` overrides, returning a typed `PaymentResult` (`Success` or a specific `Failure` such as `ValidationError`, `PaymentConnectorError`, `TooManyFailedAttempts`, `CallerInterruptedWithStar`, or `CallerHungUp`).
  - `CallTree.Suspend` — runs `continue: CallTree.Callback` before producing the next `CallTree`, useful for branching on `CallInfo` or async lookups.

### Sequencing with `&:`

Combine a `NoContinuation` with any `CallTree` using the right-associative `&:` operator:

```scala
val greeting: CallTree =
  say"Thanks for calling." &:
    CallTree.Pause() &:
    SupportLine.mainMenu
```

The left-hand side of `&:` must be a `NoContinuation`. You cannot put two `HasContinuation` steps side by side with `&:` — the next step after a `Gather`, `Menu`, `Record`, or `Pay` must be returned from its `handle` callback.

### Callbacks: answering, refusing, and failing

Every continuation returns a `CallTree.Callback`:

```scala
type Failure       = Either[String, Throwable]
type CallbackTo[A] = ZIO[CallInfo, Failure, A]
type Callback      = CallbackTo[CallTree]
```

- **Read call metadata** from the ZIO environment: `CallInfo(callId, from, to)` (or `CallInfo.callerId` for `from`).
- **Move forward** by returning `ZIO.succeed(nextTree)`.
- **Refuse caller input** with `CallTree.invalid("...")` (a `Left`). The server speaks the message, pauses, and automatically re-asks the same `CallTree` node — no manual retry loop is needed.
- **Fail fatally** with `CallTree.error(throwable)` or `CallTree.error("...")` (a `Right`). The server logs the error and speaks `"An error occurred"`.

### `ToSay` and `say"..."`

`ToSay[-A]` controls how values are formatted for speech. Built-in instances exist for `String`, `Int`, `Boolean` (`"Yes"` / `"No"`), `LocalDate` (full localized date), `LocalTime` (short localized time), and `CallTree.Say`.

Import `io.github.nafg.dialoguestate.ToSay.interpolator` to use `say"..."`:

```scala
import java.time.LocalDate
import io.github.nafg.dialoguestate.ToSay
import io.github.nafg.dialoguestate.ToSay.interpolator

case class Dollars(amount: Int)
implicit val toSayDollars: ToSay[Dollars] = ToSay(d => s"${d.amount} dollars")

val due = LocalDate.of(2026, 5, 1)
val prompt = say"Your balance of ${Dollars(42)} is due on $due."
```

Every interpolated value requires a `ToSay` instance, so arbitrary case classes will not silently fall back to `.toString`.

## Twilio and Telnyx servers

Both `TwilioCallStateServer` (`dialogue-state-twilio` module) and `TelnyxCallStateServer` (`dialogue-state-telnyx` module) extend `TwilioBaseCallStateServer` and expose ZIO HTTP `routes`, `app`, and `serve`:

- Webhook endpoint: `<rootPath>/call` (plus internal recording/transcription callback routes under `<rootPath>`).
- Abandoned calls: by default, a call can go on for as long as the line stays up, even if nobody is there. With `presenceCheck = Some(5.minutes)`, once there has been no key press for 5 minutes, the caller is asked to press a random digit before the call goes on, and the call ends if they don't. The question comes between steps, so a long recording or playback finishes first.
- Optional debug page: pass `serveCallsPage = true` (development only) to inspect active call states at `GET <rootPath>/calls`.
- **Browser simulator:** responses are polyglot XML/HTML. Twilio and Telnyx parse them as TwiML/TeXML, while opening `<rootPath>/call?CallSid=1&From=%2B15551234567&To=%2B15559876543` in a browser (with `RequestVerificationMiddlewareService.NoVerification`) renders clickable menu buttons, digit inputs, and recording/payment triggers for local testing.

### Differences between Twilio and Telnyx

| Feature | `TwilioCallStateServer` | `TelnyxCallStateServer` |
|---|---|---|
| Request verification | Pass `new TwilioRequestVerificationMiddlewareService(authToken)` (validates `X-Twilio-Signature`) or `NoVerification` | Uses `NoVerification` (no built-in signature middleware) |
| Payments (`CallTree.Pay`) | Supported (set `paymentConnector` if needed) | Not supported (throws `UnsupportedOperationException`) |
| `Record` `silenceTimeout = None` | Provider default (5 seconds) | Provider default (never ends on silence) |
| `Record` `silenceTimeout = Some(Duration.ZERO)` | Disables silence timeout | Disables silence timeout (non-zero timeouts only start after speech begins) |
| Downloading recordings | Use `TwilioRecordingsClient` with `TwilioCredentials` (restricts auth header to `https://api.twilio.com`) | Public recording URLs |

### Custom transcription

By default, `CallTree.Record.Transcribed` uses `Transcriber.StatusRoutes.BuiltIn` (the provider's built-in transcription callback). To run your own transcriber instead, pass a `Transcriber[URL]` (implicitly lifted via `Transcriber.StatusRoutes.Custom`) as `transcriberStatusRoutes`. `Transcriber.downloading(client)(transcriber)` downloads the recording first and passes the HTTP `Response` to your transcriber.

## Testing call flows with `CallTreeTester`

`CallTreeTester` lives in `dialogue-state-testkit` (`io.github.nafg.dialoguestate.test.CallTreeTester`). It runs a `CallTree` directly in ZIO Test without starting a server:

```scala
import io.github.nafg.dialoguestate.test.CallTreeTester
import zio.http.TestClient
import zio.test.*

object SupportLineSpec extends ZIOSpecDefault {
  override def spec: Spec[TestEnvironment, Any] = suite("SupportLine")(
    test("checks order status and retries invalid input") {
      for {
        tester <- CallTreeTester(SupportLine.mainMenu)
        _      <- tester.expect("Welcome to Acme Support.")
        _      <- tester.choose("order status")
        _      <- tester.expect("Please enter your 4-digit order number.")
        _      <- tester.sendDigits("12")
        _      <- tester.expect("That doesn't look like a 4-digit order number.")
        _      <- tester.sendDigits("4821")
        _      <- tester.expect("Order 4821 is out for delivery.")
        _      <- tester.expectEnded
      } yield assertCompletes
    },
    test("records a voicemail") {
      for {
        tester <- CallTreeTester(SupportLine.mainMenu, from = "+15550001111")
        _      <- tester.choose("leave a message")
        _      <- tester.expect("Please leave a message after the beep")
        _      <- tester.sendRecording()
        _      <- tester.expect("We received your message")
        _      <- tester.expectEnded
      } yield assertCompletes
    }
  ).provide(TestClient.layer)
}
```

Key `CallTreeTester` methods:

- `expect(texts*)` / `nextSayWith(text)` — assert spoken text in order (substring match).
- `sendDigits(digits)` / `expectAndSend(texts*)(digits)` — send DTMF input.
- `choose(option)` — find a `Menu` option matching `option` and send its assigned digit.
- `sendRecording(audio, terminator)` — complete a `Record`. `audio` is empty unless given.
- `sendTranscribedRecording(text, audio, terminator)` — complete a `Record.Transcribed`: `Some("...")` is what the caller said, `Some("")` is silence, and `None` is speech that couldn't be transcribed. `audio` is empty unless given.
- `sendPayment(result)` — complete a `Pay`.
- `expectEnded` — assert the call reached the end with no pending continuation.

Sending a recording needs zio-http-testkit's `TestClient.layer`. A call tree that downloads its recordings can download them with the `Client` from that layer ([example](core-test/src/scala/io/github/nafg/dialoguestate/test/VoicemailExampleTest.scala)). If it downloads them with `TwilioRecordingsClient`, also pass `recordingUrls = TestTwilioRecordingUrls`, from `dialogue-state-twilio-testkit`, to `CallTreeTester`.

See [`core-test`](core-test/src/scala/io/github/nafg/dialoguestate/test) for more examples covering `Menu.Options`, `Record.Transcribed`, `Pay`, `Suspend`, and error handling.

## Installation

Published to Maven Central for Scala 2.13 and Scala 3 (JVM 17+, built on ZIO 2 and ZIO HTTP 3).

**sbt:**

```scala
// Core CallTree, Menu, ToSay, and CallStateServer
libraryDependencies += "io.github.nafg.dialogue-state" %% "dialogue-state-core" % "0.26.0"

// Pick the provider(s) you need (each brings in dialogue-state-core):
libraryDependencies += "io.github.nafg.dialogue-state" %% "dialogue-state-twilio" % "0.26.0"
libraryDependencies += "io.github.nafg.dialogue-state" %% "dialogue-state-telnyx" % "0.26.0"

// CallTreeTester, for your tests:
libraryDependencies += "io.github.nafg.dialogue-state" %% "dialogue-state-testkit" % "0.26.0" % Test

// For tests of call trees that download recordings with TwilioRecordingsClient (brings in dialogue-state-testkit):
libraryDependencies += "io.github.nafg.dialogue-state" %% "dialogue-state-twilio-testkit" % "0.26.0" % Test
```

**Bleep / Mill / Scala CLI:**

```yaml
- io.github.nafg.dialogue-state::dialogue-state-core:0.26.0
- io.github.nafg.dialogue-state::dialogue-state-twilio:0.26.0
- io.github.nafg.dialogue-state::dialogue-state-telnyx:0.26.0
- io.github.nafg.dialogue-state::dialogue-state-testkit:0.26.0 # for tests
- io.github.nafg.dialogue-state::dialogue-state-twilio-testkit:0.26.0 # for tests of call trees that download recordings with TwilioRecordingsClient
```

## Building from source

This repository uses [Bleep](https://bleep.build) and cross-compiles for Scala 2.13 and Scala 3:

```bash
bleep compile                                  # compile all projects
bleep test                                     # run all test suites
bleep test dialogue-state-core-test@scala3     # run one project on Scala 3
bleep test --only SimpleMenuExampleTest        # run a single test class
```

## License

Apache 2.0. See [LICENSE](LICENSE).
