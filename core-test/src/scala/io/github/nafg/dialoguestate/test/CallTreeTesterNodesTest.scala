package io.github.nafg.dialoguestate.test

import io.github.nafg.dialoguestate.{CallTree, RecordingResult}

import zio.http.*
import zio.test.*
import zio.{ZIO, durationInt}

object CallTreeTesterNodesTest extends ZIOSpecDefault {

  /** The next node `f` matches */
  private def next[A](tester: CallTreeTester)(f: PartialFunction[CallTreeTester.Node, A]) =
    tester.search("a matching node") {
      case node :: rest if f.isDefinedAt(node) => CallTreeTester.SearchState.Found(List(node), rest, f(node))
      case _                                   => CallTreeTester.SearchState.Continue
    }

  override def spec: Spec[Any, Throwable] = suite("CallTreeTester nodes")(
    test("a Play node has the URL played") {
      val recording = url"https://example.com/recording.mp3"
      for {
        tester <- CallTreeTester(CallTree.Say("Here is what you said:") &: CallTree.Play(recording))
        played <- next(tester) { case CallTreeTester.Node.Play(url) => url }
      } yield assertTrue(played == recording)
    },
    test("a Record node has the recording's settings") {
      val question = new CallTree.Record.Transcribed(silenceTimeout = Some(3.seconds)) {
        override def handle(
          recordingUrl: URL,
          transcriptionText: Option[String],
          terminator: Option[RecordingResult.Terminator]
        ): CallTree.Callback = ZIO.succeed(CallTree.empty)
      }
      for {
        tester <- CallTreeTester(question)
        record <- next(tester) { case record: CallTreeTester.Node.Record => record }
      } yield assertTrue(record.silenceTimeout.contains(3.seconds))
    }
  )
}
