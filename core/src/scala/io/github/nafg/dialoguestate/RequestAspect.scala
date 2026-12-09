package io.github.nafg.dialoguestate

import zio.http.*
import zio.{Scope, Trace, ZIO}

/** A client aspect that changes how a request's URL and headers are sent, leaving everything else about it as is. A
  * WebSocket's handshake is a request too.
  */
sealed abstract class RequestAspect
    extends ZClientAspect[Nothing, Any, Nothing, Body, Throwable, Throwable, Nothing, Response] {
  protected def request[R](url: URL, headers: Headers, send: (URL, Headers) => ZIO[R, Throwable, Response])(implicit
    trace: Trace
  ): ZIO[R, Throwable, Response]

  override def apply[
    ReqEnv,
    Env >: Nothing <: Any,
    In >: Nothing <: Body,
    Err >: Throwable <: Throwable,
    Out >: Nothing <: Response
  ](client: ZClient[Env, ReqEnv, In, Err, Out]): ZClient[Env, ReqEnv, In, Err, Out] = {
    val driver = new ZClient.Driver[Env, ReqEnv, Err] {
      override def request(
        version: Version,
        method: Method,
        url: URL,
        headers: Headers,
        body: Body,
        sslConfig: Option[ClientSSLConfig],
        proxy: Option[Proxy]
      )(implicit trace: Trace): ZIO[Env & ReqEnv, Err, Response] =
        RequestAspect.this.request[Env & ReqEnv](
          url,
          headers,
          (url, headers) => client.driver.request(version, method, url, headers, body, sslConfig, proxy)
        )

      override def socket[Env1 <: Env](version: Version, url: URL, headers: Headers, app: WebSocketApp[Env1])(implicit
        trace: Trace,
        ev: ReqEnv =:= Scope
      ): ZIO[Env1 & ReqEnv, Throwable, Response] =
        RequestAspect.this
          .request[Env1 & ReqEnv](url, headers, (url, headers) => client.driver.socket(version, url, headers, app))
    }

    client.transform(client.bodyEncoder, client.bodyDecoder, driver)
  }
}
object RequestAspect                                                                            {

  /** Makes a client fail with [[RequireSuccess.Error]] when a response's status isn't a success (2xx) */
  object RequireSuccess extends RequestAspect {

    /** A response to a request for `url` had a status other than a success (2xx) */
    case class Error(url: URL, status: Status, body: String)
        extends Exception(s"${url.encode} responded with $status: $body")

    override protected def request[R](url: URL, headers: Headers, send: (URL, Headers) => ZIO[R, Throwable, Response])(
      implicit trace: Trace
    ): ZIO[R, Throwable, Response] =
      send(url, headers).flatMap { response =>
        if (!response.status.isSuccess)
          response.body.asString.flatMap(text => ZIO.fail(Error(url, response.status, text)))
        else
          ZIO.succeed(response)
      }
  }

  /** Makes a client fail with [[AuthorizationOnlyTo.Error]], sending nothing, when a request with an `Authorization`
    * header is for another origin (scheme, host or port) than `allowed`'s
    */
  case class AuthorizationOnlyTo(allowed: URL) extends RequestAspect {
    override protected def request[R](url: URL, headers: Headers, send: (URL, Headers) => ZIO[R, Throwable, Response])(
      implicit trace: Trace
    ): ZIO[R, Throwable, Response] =
      if (headers.contains(Header.Authorization.name) && origin(url) != origin(allowed))
        ZIO.fail(AuthorizationOnlyTo.Error(url, allowed))
      else
        send(url, headers)
  }
  object AuthorizationOnlyTo {

    /** A request for `url` had credentials that are only for `allowed`'s origin, so it wasn't sent */
    case class Error(url: URL, allowed: URL)
        extends Exception(
          s"Didn't send a request for ${url.encode}, because its credentials are only for ${allowed.encode}"
        )
  }

  private def origin(url: URL) = (url.scheme, url.host, url.portOrDefault)
}
