package io.github.nafg.dialoguestate.test

import io.github.nafg.dialoguestate.*
import io.github.nafg.dialoguestate.ToSay.interpolator

import zio.*
import zio.http.*
import zio.test.*

/** Test demonstrating CallTree recording functionality
  */
object VoicemailExampleTest extends ZIOSpecDefault {
  private class Voicemail(client: StrictClient, val savedMessage: Ref[Chunk[Byte]]) {
    private def save(recordingUrl: URL) =
      client.get(recordingUrl).flatMap(_.body.asChunk).flatMap(savedMessage.set).asRightError

    object VoicemailTree extends CallTree.Gather(numDigits = 1, timeout = 10) {
      override def message: CallTree.NoContinuation =
        CallTree.Say(
          "Welcome to the voicemail system. " +
            "Press 1 to leave a message, 2 to leave an urgent message, or 3 to leave feedback."
        )

      override def handle: String => CallTree.Callback = {
        case "1" => ZIO.succeed(standardRecording)
        case "2" => ZIO.succeed(urgentRecording)
        case "3" => ZIO.succeed(feedbackRecording)
        case _   => ZIO.succeed(say"Invalid selection. Please try again." &: this)
      }
    }

    private val standardRecording: CallTree = {
      object record extends CallTree.Record {
        override def handle(recordingUrl: URL, terminator: Option[RecordingResult.Terminator]): CallTree.Callback =
          save(recordingUrl).as(
            say"Thank you for your message. It was recorded at ${recordingUrl.encode}." &:
              say"Your message will be delivered to the recipient." &:
              confirmationMenu
          )
      }

      say"Please leave your message after the tone. Press # when you are finished." &: record
    }

    private val urgentRecording: CallTree = {
      object record extends CallTree.Record {
        override def handle(recordingUrl: URL, terminator: Option[RecordingResult.Terminator]): CallTree.Callback =
          save(recordingUrl).as(
            say"Thank you for your urgent message. It was recorded at ${recordingUrl.encode}." &:
              say"Your message will be marked as urgent and delivered immediately." &:
              confirmationMenu
          )
      }

      say"Please leave your urgent message after the tone. Press # when you are finished." &: record
    }

    private val feedbackRecording: CallTree = {
      object record extends CallTree.Record {
        override def handle(recordingUrl: URL, terminator: Option[RecordingResult.Terminator]): CallTree.Callback =
          save(recordingUrl).as(
            say"Thank you for your feedback. It was recorded at ${recordingUrl.encode}." &:
              say"Your feedback will be reviewed by our team." &:
              confirmationMenu
          )
      }

      say"Please leave your feedback after the tone. Press # when you are finished." &: record
    }

    private object confirmationMenu extends CallTree.Gather(numDigits = 1, timeout = 10) {
      override def message: CallTree.NoContinuation =
        say"Press 1 to listen to your recording, 2 to re-record, or 3 to finish."

      override def handle: String => CallTree.Callback = {
        case "1" => ZIO.succeed(say"This feature is not implemented in this example." &: this)
        case "2" => ZIO.succeed(say"Let's try again." &: VoicemailTree)
        case "3" => ZIO.succeed(say"Thank you for using our voicemail system. Goodbye.")
        case _   => ZIO.succeed(say"Invalid selection. Please try again." &: this)
      }
    }
  }
  private object Voicemail                                                          {
    val layer = ZLayer {
      for {
        client       <- ZIO.serviceWith[Client](StrictClient(_))
        savedMessage <- Ref.make(Chunk.empty[Byte])
      } yield new Voicemail(client, savedMessage)
    }
  }

  private val makeTester = ZIO.serviceWithZIO[Voicemail](voicemail => CallTreeTester(voicemail.VoicemailTree))

  override def spec: Spec[TestEnvironment, Any] = suite("Recording Test")(
    test("can leave a standard message") {
      for {
        tester <- makeTester
        _      <- tester.expect("Welcome to the voicemail system")
        _      <- tester.sendDigits("1")
        _      <- tester.expect("Please leave your message after the tone")
        _      <- tester.sendRecording()
        _      <- tester.expect("Thank you for your message", "Your message will be delivered", "Press 1 to listen")
        _      <- tester.sendDigits("3") // Finish
        _      <- tester.expect("Thank you for using our voicemail system")
      } yield assertCompletes
    },
    test("can leave an urgent message") {
      for {
        tester <- makeTester
        _      <- tester.expect("Welcome to the voicemail system")
        _      <- tester.sendDigits("2")
        _      <- tester.expect("Please leave your urgent message")
        _      <- tester.sendRecording()
        _      <- tester.expect(
                    "Thank you for your urgent message",
                    "Your message will be marked as urgent",
                    "Press 1 to listen"
                  )
        _      <- tester.sendDigits("3") // Finish
        _      <- tester.expect("Thank you for using our voicemail system")
      } yield assertCompletes
    },
    test("can leave feedback") {
      for {
        tester <- makeTester
        _      <- tester.expect("Welcome to the voicemail system")
        _      <- tester.sendDigits("3")
        _      <- tester.expect("Please leave your feedback")
        _      <- tester.sendRecording()
        _      <- tester.expect("Thank you for your feedback", "Your feedback will be reviewed", "Press 1 to listen")
        _      <- tester.sendDigits("3") // Finish
        _      <- tester.expect("Thank you for using our voicemail system")
      } yield assertCompletes
    },
    test("can choose to re-record a message") {
      val firstMessage  = Chunk[Byte](1, 2, 3)
      val secondMessage = Chunk[Byte](4, 5)
      for {
        tester <- makeTester
        _      <- tester.expect("Welcome to the voicemail system")
        _      <- tester.sendDigits("1")
        _      <- tester.expect("Please leave your message")
        _      <- tester.sendRecording(firstMessage)
        _      <- tester.expect("Thank you for your message", "Press 1 to listen")
        _      <- tester.sendDigits("2")                                              // Re-record
        _      <- tester.expect("Let's try again", "Welcome to the voicemail system") // Back to the main menu
        _      <- tester.sendDigits("1")                                              // Choose standard recording again
        _      <- tester.expect("Please leave your message")
        _      <- tester.sendRecording(secondMessage)
        _      <- tester.expect("Thank you for your message")
        _      <- tester.sendDigits("3")                                              // Finish
        _      <- tester.expect("Thank you for using our voicemail system")
        saved  <- ZIO.serviceWithZIO[Voicemail](_.savedMessage.get)
      } yield assertTrue(saved == secondMessage)
    }
  ).provide(TestClient.layer, Voicemail.layer)
}
