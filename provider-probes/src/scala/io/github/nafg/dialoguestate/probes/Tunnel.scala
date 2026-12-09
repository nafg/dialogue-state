package io.github.nafg.dialoguestate.probes

import java.nio.file.{Files, Path}

import com.ngrok.Session
import zio.json.*
import zio.json.yaml.*
import zio.{Scope, ULayer, ZIO, ZLayer}

/** A public address for a port on this machine, which the provider can send requests to */
trait Tunnel {

  /** The address, which forwards to `port` until the scope closes */
  def open(port: Int): ZIO[Scope, Throwable, String]
}

object Tunnel {
  private final case class NgrokConfig(authtoken: String) derives JsonDecoder

  /** ngrok, with the account's token from `NGROK_AUTHTOKEN`, or else from the `ngrok` command's configuration */
  val ngrok: ULayer[Tunnel] = ZLayer.succeed(new Tunnel {
    private val token =
      ZIO
        .attemptBlocking(sys.env.get("NGROK_AUTHTOKEN"))
        .someOrElseZIO(
          ZIO
            .attemptBlocking(Files.readString(Path.of(sys.props("user.home"), ".config", "ngrok", "ngrok.yml")))
            .flatMap(text => ZIO.fromEither(text.fromYaml[NgrokConfig]).mapError(RuntimeException(_)))
            .map(_.authtoken)
        )

    override def open(port: Int) =
      for {
        token     <- token
        session   <- ZIO.fromAutoCloseable(ZIO.attemptBlocking(Session.connect(Session.withAuthtoken(token))))
        forwarder <- ZIO.fromAutoCloseable(
                       ZIO.attemptBlocking(
                         session.forwardHttp(session.httpEndpoint(), java.net.URI(s"http://localhost:$port").toURL)
                       )
                     )
      } yield forwarder.getUrl
  })
}
