package io.github.nafg.dialoguestate.probes

import java.nio.file.{Files, Path}
import java.time.LocalDate

import scala.collection.immutable.ListMap

import org.yaml.snakeyaml.DumperOptions.FlowStyle
import zio.json.*
import zio.json.yaml.*
import zio.{Task, ZIO}

/** What the last run of a scenario saw with one provider
  *
  * @param facts
  *   for each fact, each value seen, with the number of calls it was seen in
  */
final case class ScenarioResults(
  @jsonField("last run") lastRun: LocalDate,
  @jsonField("account settings") accountSettings: Option[String],
  calls: Int,
  facts: ListMap[String, ListMap[String, Int]]
) derives JsonCodec

/** The results files, one per provider, and the report rendered from them */
object Results {
  private val directory = Path.of("provider-probes")

  private def file(provider: String) = directory.resolve("results").resolve(s"$provider.yaml")

  private def read(provider: String): Task[ListMap[String, ScenarioResults]] =
    ZIO.attemptBlocking(Option.when(Files.exists(file(provider)))(Files.readString(file(provider)))).flatMap {
      case None       => ZIO.succeed(ListMap.empty)
      case Some(text) => ZIO.fromEither(text.fromYaml[ListMap[String, ScenarioResults]]).mapError(RuntimeException(_))
    }

  def of(calls: Seq[ObservedCall], scenario: Scenario, accountSettings: Option[String], date: LocalDate) = {
    val facts = calls.flatMap(scenario.facts)
    ScenarioResults(
      date,
      accountSettings,
      calls.size,
      ListMap.from(facts.map(_._1).distinct.map { name =>
        val values = facts.collect { case (`name`, value) => value }
        name -> ListMap.from(values.distinct.map(value => value -> values.count(_ == value)).sortBy(-_._2))
      })
    )
  }

  /** Replaces the results of the scenarios in `results`, keeping the others, and renders the report again */
  def update(provider: String, results: Seq[(String, ScenarioResults)]): Task[Unit] =
    for {
      existing <- read(provider)
      order     = Scenario.all.map(_.name).zipWithIndex.toMap
      merged    = ListMap.from((existing ++ results).toSeq.sortBy((name, _) => order.getOrElse(name, Int.MaxValue)))
      yaml     <-
        ZIO
          .fromEither(merged.toYaml(YamlOptions.default.copy(maxScalarWidth = None, flowStyle = _ => FlowStyle.BLOCK)))
          .mapError(RuntimeException(_))
      _        <- ZIO.attemptBlocking {
                    Files.createDirectories(file(provider).getParent)
                    Files.writeString(file(provider), yaml)
                  }
      all      <- ZIO.foreach(Provider.kinds)(kind => read(kind.name).map(kind.title -> _))
      _        <- ZIO.attemptBlocking(Files.writeString(directory.resolve("REPORT.md"), report(all)))
    } yield ()

  private def report(byProvider: List[(String, ListMap[String, ScenarioResults])]) = {
    def row(cells: Seq[String]) = cells.mkString("| ", " | ", " |")
    val sections                = Scenario.all.map { scenario =>
      val results                                               = byProvider.map(_._2.get(scenario.name))
      def rowOf(label: String)(cell: ScenarioResults => String) = row(label +: results.map(_.fold("not run")(cell)))
      val steps                                                 = scenario.caller.map(_.description)
      val facts                                                 = results.flatten.flatMap(_.facts.keys).distinct
      List(
        s"## ${scenario.title}",
        "",
        s"${scenario.appDescription} The caller ${steps.init.mkString(", ")} and ${steps.last}.",
        "",
        row("" +: byProvider.map(_._1)),
        row("---" +: byProvider.map(_ => "---"))
      ) ++ facts.map(fact =>
        rowOf(fact)(r => r.facts.getOrElse(fact, Nil).map((value, n) => s"$value ($n of ${r.calls})").mkString("; "))
      ) ++ List(
        rowOf("Last run")(r => s"${r.lastRun}, ${r.calls} call${if (r.calls == 1) "" else "s"}"),
        rowOf("Account settings")(_.accountSettings.getOrElse("not checked")),
        ""
      )
    }
    (List(
      "# How voice providers behave",
      "",
      "Seen in test calls made from a browser, by `provider-probes`. Rendered from the files in `results`; don't edit it",
      "by hand. A count shows that something happens, not that it always will.",
      ""
    ) ++ sections.flatten).mkString("\n")
  }
}
