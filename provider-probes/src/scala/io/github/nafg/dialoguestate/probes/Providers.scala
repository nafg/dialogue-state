package io.github.nafg.dialoguestate.probes

import java.net.URLDecoder
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.security.SecureRandom
import java.time.{Instant, ZoneOffset}
import java.util.HexFormat

import scala.jdk.CollectionConverters.*

import io.github.nafg.dialoguestate.telnyx.TelnyxCallStateServer
import io.github.nafg.dialoguestate.twilio.TwilioCallStateServer
import io.github.nafg.dialoguestate.twilio.base.Voice
import io.github.nafg.dialoguestate.{CallStateServer, CallTree, RequestVerificationMiddlewareService}

import com.twilio.http.{HttpMethod, TwilioRestClient}
import com.twilio.jwt.accesstoken.{AccessToken, VoiceGrant}
import com.twilio.rest.api.v2010.account.recording.Transcription
import com.twilio.rest.api.v2010.account.{Application, Recording}
import com.twilio.rest.monitor.v1.Alert
import zio.http.*
import zio.json.*
import zio.json.ast.Json
import zio.{Console, Scope, Task, ZIO, durationInt}

/** What it takes to make calls with one provider */
trait Provider {
  def kind: Provider.Kind

  def server(mainCallTree: CallTree.Callback): CallStateServer

  /** Settings of the account that can change how the provider behaves, without any IDs, or None if there are none to
    * check
    */
  def accountSettings: ZIO[Client, Throwable, Option[String]]

  /** Creates a temporary app that requests `voiceUrl` when it is called, and deletes it when the scope closes
    *
    * @return
    *   what `connect` in `caller.html` needs to call the app
    */
  def app(voiceUrl: String): ZIO[Client & Scope, Throwable, Json]

  /** Deletes a recording that a call made, with its transcriptions */
  def removeRecording(id: String): ZIO[Client, Throwable, Unit]

  /** The errors and warnings that the provider logged since `since`, by call ID, oldest first, or None if it has none
    * to check
    */
  def alerts(since: Instant): ZIO[Client, Throwable, Option[Map[String, List[ProviderAlert]]]]
}

object Provider {
  val voice: Voice = Voice("Polly.Joanna")

  /** A provider before it has credentials */
  trait Kind {

    /** Names the provider on the command line, its results file, and its function in `connect` in `caller.html` */
    def name: String
    def title: String

    /** How to give it its credentials, for the usage message */
    def usage: String

    /** The provider, if `options` has its credentials */
    def fromOptions(options: Map[String, String]): Option[Task[Provider]]
  }

  /** In the order of the report's columns */
  val kinds: List[Kind] = List(TwilioProvider, TelnyxProvider)

  /** Runs `action`, and if it fails, says loudly what is left behind, without failing */
  def cleanUp[R](what: String)(action: ZIO[R, Throwable, Any]): ZIO[R, Nothing, Unit] =
    action.unit.catchAll(error => Console.printLineError(s"NOT CLEANED UP, $what: ${error.getMessage}").orDie)

  def decode[A: JsonDecoder](text: String): Task[A] = ZIO.fromEither(text.fromJson[A]).mapError(RuntimeException(_))
}

final class TwilioProvider(credentials: TwilioProvider.Credentials) extends Provider {
  private val client =
    new TwilioRestClient.Builder(credentials.apiKey, credentials.apiSecret).accountSid(credentials.accountSid).build()

  override def kind = TwilioProvider

  override def server(mainCallTree: CallTree.Callback) =
    new TwilioCallStateServer(
      zio.http.Path.root,
      mainCallTree,
      Provider.voice,
      RequestVerificationMiddlewareService.NoVerification
    )

  /** The account's webhook retry settings and rules */
  override def accountSettings =
    ZIO
      .foreach(List("Settings", "Rules")) { name =>
        val url = s"https://webhooks.twilio.com/v1/Webhooks/$name"
        ZIO
          .attemptBlocking {
            val response = client.request(new com.twilio.http.Request(HttpMethod.GET, url))
            if (response.getStatusCode / 100 != 2)
              throw RuntimeException(s"GET $url: ${response.getStatusCode} ${response.getContent}")
            response.getContent
          }
          .flatMap(Provider.decode[Map[String, Json]])
          .flatMap(json =>
            ZIO.fromOption(json.get(name.toLowerCase)).orElseFail(RuntimeException(s"No ${name.toLowerCase} in $json"))
          )
          .map(list => Option.when(list != Json.Arr())(s"webhook ${name.toLowerCase}: ${list.toJson}"))
      }
      .map(found => Some(found.flatten.mkString("; ")).filter(_.nonEmpty).orElse(Some("none, so Twilio's defaults")))

  override def app(voiceUrl: String) =
    ZIO
      .acquireRelease(
        ZIO.attemptBlocking(
          Application
            .creator()
            .setFriendlyName("temporary probe caller")
            .setVoiceUrl(voiceUrl)
            .setVoiceMethod(HttpMethod.POST)
            .create(client)
        )
      )(app =>
        Provider
          .cleanUp(s"Twilio app ${app.getSid}")(ZIO.attemptBlocking(Application.deleter(app.getSid).delete(client)))
      )
      .map { app =>
        val token = new AccessToken.Builder(credentials.accountSid, credentials.apiKey, credentials.apiSecret.getBytes)
          .identity("probe-caller")
          .grant(new VoiceGrant().setOutgoingApplicationSid(app.getSid))
          .build()
        Json.Obj("token" -> Json.Str(token.toJwt))
      }

  override def removeRecording(id: String) =
    ZIO.attemptBlocking {
      for (transcription <- Transcription.reader(id).read(client).asScala)
        Transcription.deleter(id, transcription.getSid).delete(client)
      Recording.deleter(id).delete(client)
    }.unit

  /** The Debugger's alerts. An alert's text is a form, with its message in `Msg` and the address it is about in `url`.
    * The API may leave out an alert's date and text.
    */
  override def alerts(since: Instant) =
    ZIO.attemptBlocking {
      val alerts = Alert.reader().setStartDate(since.atZone(ZoneOffset.UTC)).read(client).asScala.toList
      Some(alerts.sortBy(alert => Option(alert.getDateCreated).map(_.toInstant)).groupMap(_.getResourceSid) { alert =>
        val alertText = Option(alert.getAlertText).getOrElse("")
        val text      = alertText
          .split('&')
          .map(_.split("=", 2))
          .collect { case Array(key, value) =>
            key -> URLDecoder.decode(value, UTF_8)
          }
          .toMap
        ProviderAlert(alert.getErrorCode, text.getOrElse("Msg", alertText), text.get("url"))
      })
    }
}

object TwilioProvider extends Provider.Kind {
  override def name  = "twilio"
  override def title = "Twilio"
  override def usage = "--twilio-profile <the Twilio CLI profile of the account to use>"

  override def fromOptions(options: Map[String, String]) = options.get("twilio-profile").map(fromCliProfile)

  final case class Credentials(accountSid: String, apiKey: String, apiSecret: String) derives JsonDecoder

  private final case class CliConfig(profiles: Map[String, Credentials]) derives JsonDecoder

  private def fromCliProfile(profile: String) =
    for {
      text   <- ZIO.attemptBlocking(Files.readString(Path.of(sys.props("user.home"), ".twilio-cli", "config.json")))
      config <- Provider.decode[CliConfig](text)
      credentials <- ZIO.fromOption(config.profiles.get(profile)).orElseFail(RuntimeException(s"No profile $profile"))
    } yield TwilioProvider(credentials)
}

final class TelnyxProvider(apiKey: String) extends Provider {
  import TelnyxProvider.{Data, Id, Profile}

  override def kind = TelnyxProvider

  override def server(mainCallTree: CallTree.Callback) =
    new TelnyxCallStateServer(zio.http.Path.root, mainCallTree, Provider.voice)

  override def accountSettings = ZIO.none

  override def alerts(since: Instant) = ZIO.none

  private def send(method: Method, path: String, body: Option[Json] = None) =
    for {
      url      <- ZIO.fromEither(URL.decode(s"https://api.telnyx.com/v2$path"))
      headers   = Headers("authorization", s"Bearer $apiKey") ++ Headers("content-type", "application/json")
      response <- ZClient.batched(
                    Request(
                      method = method,
                      url = url,
                      headers = headers,
                      body = body.fold(Body.empty)(json => Body.fromString(json.toJson))
                    )
                  )
      text     <- response.body.asString
      _        <- ZIO.unless(response.status.isSuccess)(
                    ZIO.fail(RuntimeException(s"$method $path: ${response.status.code} $text"))
                  )
    } yield text

  /** The API wraps what it returns in `data` */
  private def api[A: JsonDecoder](method: Method, path: String, body: Option[Json] = None) =
    send(method, path, body).flatMap(Provider.decode[Data[A]]).map(_.data)

  private def created(what: String, path: String, body: (String, Json)*) =
    ZIO.acquireRelease(api[Id](Method.POST, path, Some(Json.Obj(body*))).map(_.id))(id =>
      Provider.cleanUp(s"Telnyx $what $id")(send(Method.DELETE, s"$path/$id"))
    )

  private def randomHex(bytes: Int) = {
    val array = new Array[Byte](bytes)
    SecureRandom().nextBytes(array)
    HexFormat.of().formatHex(array)
  }

  /** A TeXML app that a SIP subdomain calls, and a credential that may call it from the browser */
  override def app(voiceUrl: String) = {
    val random = randomHex(8)
    for {
      _          <- created(
                      "TeXML app",
                      "/texml_applications",
                      "friendly_name" -> Json.Str(s"temporary probe caller $random"),
                      "voice_url"     -> Json.Str(voiceUrl),
                      "voice_method"  -> Json.Str("post"),
                      "active"        -> Json.Bool(true),
                      "inbound"       -> Json.Obj(
                        "sip_subdomain"                  -> Json.Str(s"caller-$random"),
                        "sip_subdomain_receive_settings" -> Json.Str("only_my_connections")
                      )
                    )
      // Without an outbound voice profile, Telnyx doesn't count the connection as one of the account's own, and refuses
      // its calls to the app
      profiles   <- api[List[Profile]](Method.GET, "/outbound_voice_profiles")
      profile    <-
        ZIO.fromOption(profiles.find(_.enabled)).orElseFail(RuntimeException("No enabled outbound voice profile"))
      connection <- created(
                      "credential connection",
                      "/credential_connections",
                      "connection_name" -> Json.Str(s"temporary-probe-caller-$random"),
                      "active"          -> Json.Bool(true),
                      "user_name"       -> Json.Str(s"caller$random"),
                      "password"        -> Json.Str(randomHex(16)),
                      "outbound"        -> Json.Obj("outbound_voice_profile_id" -> Json.Str(profile.id))
                    )
      credential <- created("credential", "/telephony_credentials", "connection_id" -> Json.Str(connection))
      _          <- ZIO.sleep(10.seconds) // a login right after the credential is created is refused
      token      <- send(Method.POST, s"/telephony_credentials/$credential/token")
    } yield Json.Obj("token" -> Json.Str(token), "domain" -> Json.Str(s"caller-$random.sip.telnyx.com"))
  }

  override def removeRecording(id: String) =
    for {
      transcriptions <- api[List[Id]](Method.GET, s"/recording_transcriptions?filter%5Brecording_id%5D=$id")
      _ <- ZIO.foreachDiscard(transcriptions)(t => send(Method.DELETE, s"/recording_transcriptions/${t.id}"))
      _ <- send(Method.DELETE, s"/recordings/$id")
    } yield ()
}

object TelnyxProvider extends Provider.Kind {
  override def name  = "telnyx"
  override def title = "Telnyx"
  override def usage = "(with the API key in TELNYX_API_KEY)"

  override def fromOptions(options: Map[String, String]) =
    sys.env.get("TELNYX_API_KEY").map(key => ZIO.succeed(TelnyxProvider(key)))

  private final case class Data[A](data: A)
  private object Data {
    given [A: JsonDecoder]: JsonDecoder[Data[A]] = DeriveJsonDecoder.gen
  }

  private final case class Id(id: String) derives JsonDecoder

  private final case class Profile(id: String, enabled: Boolean) derives JsonDecoder
}
