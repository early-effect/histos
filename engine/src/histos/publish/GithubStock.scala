package histos.publish

import heddle.client.Client
import heddle.http.{Body, Method, Request, Scheme, Url}
import heddle.http.header.{BasicCredentials, Headers}
import histos.central.TransportFaults
import histos.{FollowUp, Github, GithubPublish, PublishFault, PublishReceipt, PublishRequest, StagedModule}

import java.nio.file.{Files, Path}

import zio.{Chunk, IO, Scope, UIO, ZIO, ZLayer}

/** PUTs staged Maven files to GitHub Packages. Credentials come from the environment. */
object GithubStock:
  def layer(env: Map[String, String], note: String => UIO[Unit]): ZLayer[Any, Nothing, GithubPublish] =
    ZLayer.succeed(stock(env, note))

  private def stock(env: Map[String, String], note: String => UIO[Unit]): GithubPublish =
    new GithubPublish:
      def publish(request: PublishRequest): IO[PublishFault, PublishReceipt] =
        credentials(env) match
          case Left(fault)  => ZIO.fail(fault)
          case Right(ready) =>
            ZIO.scoped:
              client.flatMap: http =>
                ZIO
                  .foreach(request.modules)(module => publishOne(http, ready, note, module))
                  .map(lines => PublishReceipt(lines, Chunk.empty))

      def secretNames: List[String] = Github.secrets
      def followUp: FollowUp        = FollowUp.Finished

  private final case class Ready(actor: String, token: String, owner: String, repo: String)

  private def credentials(env: Map[String, String]): Either[PublishFault, Ready] =
    (env.get("GITHUB_ACTOR"), env.get("GITHUB_TOKEN").orElse(env.get("GH_TOKEN")), env.get("GITHUB_REPOSITORY")) match
      case (Some(actor), Some(token), Some(repository)) if actor.nonEmpty && token.nonEmpty =>
        repository.split("/", 2).toList match
          case owner :: name :: Nil if owner.nonEmpty && name.nonEmpty => Right(Ready(actor, token, owner, name))
          case _                                                       => Left(missing)
      case _ => Left(missing)

  private val missing: PublishFault =
    PublishFault.Refused("GITHUB_ACTOR, GITHUB_TOKEN, and GITHUB_REPOSITORY are required")

  private def client: ZIO[Scope, PublishFault, Client] =
    (ZLayer.succeed(Client.Config.default) >>> Client.layer).build
      .mapError(error => PublishFault.Transport(TransportFaults.from(error).message))
      .map(_.get[Client])

  private def publishOne(
      http: Client,
      ready: Ready,
      note: String => UIO[Unit],
      module: StagedModule,
  ): IO[PublishFault, String] =
    note(s"uploading ${module.artifact} ${module.revision}") *>
      ZIO
        .foreachDiscard(files(module))((name, path) => put(http, ready, module, name, path))
        .as(s"${module.group.value} ${module.artifact} ${module.revision}")

  private def files(module: StagedModule): List[(String, Path)] =
    val base = s"${module.artifact}-${module.revision}"
    List(s"$base.jar" -> module.jar, s"$base.pom" -> module.pom) ++
      module.sources.toList.map(path => s"$base-sources.jar" -> path) ++
      module.javadoc.toList.map(path => s"$base-javadoc.jar" -> path)

  private def put(
      http: Client,
      ready: Ready,
      module: StagedModule,
      name: String,
      path: Path,
  ): IO[PublishFault, Unit] =
    val segments =
      ready.owner :: ready.repo :: module.group.value.split('.').toList :::
        List(module.artifact, module.revision, name)
    val url = Url(
      segments.foldLeft(heddle.http.Path.root)(_ / _),
      scheme = Some(Scheme.Https),
      host = Some("maven.pkg.github.com"),
    )
    for
      bytes <- ZIO
        .attemptBlocking(Chunk.fromArray(Files.readAllBytes(path)))
        .mapError(_ => PublishFault.Write(path.toString))
      _ <- send(http, ready, url, bytes)
    yield ()

  private def send(http: Client, ready: Ready, url: Url, bytes: Chunk[Byte]): IO[PublishFault, Unit] =
    val headers =
      Headers.empty
        .add("Authorization", "Basic " + BasicCredentials.render(ready.actor, ready.token))
        .add("User-Agent", "histos")
        .add("Content-Type", "application/octet-stream")
    http
      .batched(Request(Method.PUT, url, headers, Body.fromBytes(bytes)))
      .mapError(error => PublishFault.Transport(TransportFaults.from(error).message))
      .flatMap: response =>
        response.status.code match
          case 200 | 201 | 204 => ZIO.unit
          case 401 | 403       => ZIO.fail(PublishFault.Refused("GitHub Packages rejected the credentials"))
          case code            => ZIO.fail(PublishFault.Status(code))
end GithubStock
