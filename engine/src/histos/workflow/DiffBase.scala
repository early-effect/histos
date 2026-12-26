package histos.workflow

import histos.supply.{BranchName, RepoName}
import histos.version.CommitSha

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Path

import zio.{Config, ConfigProvider, UIO, ZIO}

private[histos] enum DiffBase:
  case All
  case Explicit(ref: String)
  case Commit(sha: CommitSha)

  def refName: Option[String] = this match
    case All           => None
    case Explicit(ref) => Some(ref)
    case Commit(sha)   => Some(sha.value)
end DiffBase

private[histos] object DiffBase:
  private enum Event:
    case PullRequest(base: CommitSha)
    case Push(repository: RepoName, branch: BranchName)
    case Other

  private def field[A](name: String)(read: String => Option[A]): Config[Option[A]] =
    Config.string(name).optional.map(_.flatMap(read))

  private val pullBase = field("PR_BASE")(CommitSha.from(_).toOption)
  private val pushRef  =
    field("GITHUB_REPOSITORY")(RepoName.from(_).toOption) ++ field("GITHUB_REF_NAME")(BranchName.from(_).toOption)

  private def event(config: ConfigProvider): UIO[Event] =
    config
      .load(Config.string("GITHUB_EVENT_NAME").optional)
      .flatMap:
        case Some("pull_request") =>
          config.load(pullBase).map(_.fold(Event.Other)(Event.PullRequest(_)))
        case Some("push") =>
          config.load(pushRef).map { case (repo, branch) =>
            (for name <- repo; ref <- branch yield Event.Push(name, ref)).getOrElse(Event.Other)
          }
        case _ => ZIO.succeed(Event.Other)
      .orElseSucceed(Event.Other)

  def resolve(repo: Path, explicit: Option[String]): UIO[DiffBase] =
    ZIO
      .systemWith(_.envs)
      .orElseSucceed(Map.empty)
      .flatMap: env =>
        resolve(
          explicit,
          ConfigProvider.fromMap(env),
          (repository, branch) => lastSuccessfulPush(repo, repository, branch),
          sha => command(repo, List("git", "merge-base", "--is-ancestor", sha.value, "HEAD")).map(_.isDefined),
        )

  private[workflow] def resolve(
      explicit: Option[String],
      config: ConfigProvider,
      lastSuccessfulPush: (RepoName, BranchName) => UIO[Option[CommitSha]],
      isAncestor: CommitSha => UIO[Boolean],
  ): UIO[DiffBase] =
    explicit match
      case Some("all") => ZIO.succeed(All)
      case Some(ref)   => ZIO.succeed(Explicit(ref))
      case None        =>
        event(config).flatMap:
          case Event.PullRequest(base)        => ZIO.succeed(Commit(base))
          case Event.Push(repository, branch) =>
            lastSuccessfulPush(repository, branch).flatMap:
              case None      => ZIO.succeed(All)
              case Some(sha) => isAncestor(sha).map(yes => if yes then Commit(sha) else All)
          case Event.Other => ZIO.succeed(All)

  private def lastSuccessfulPush(repo: Path, repository: RepoName, branch: BranchName): UIO[Option[CommitSha]] =
    command(
      repo,
      List(
        "gh",
        "api",
        "--method",
        "GET",
        s"repos/${repository.value}/actions/workflows/${Workflow.fileName}/runs",
        "-f",
        "event=push",
        "-f",
        "status=success",
        "-f",
        s"branch=${branch.value}",
        "-F",
        "per_page=1",
        "--jq",
        ".workflow_runs[0].head_sha // empty",
      ),
    ).map(_.flatMap(out => CommitSha.from(out.trim).toOption))

  private def command(repo: Path, argv: List[String]): UIO[Option[String]] =
    ZIO
      .systemWith(_.envs)
      .orElseSucceed(Map.empty)
      .flatMap: env =>
        ZIO
          .acquireReleaseWith(
            ZIO.attemptBlocking {
              val built =
                new ProcessBuilder(argv*).directory(repo.toFile).redirectError(ProcessBuilder.Redirect.DISCARD)
              val dest = built.environment()
              dest.clear()
              env.foreach((key, value) => dest.put(key, value))
              built.start()
            }
          )(process => ZIO.succeed(process.destroyForcibly())) { process =>
            ZIO.scoped:
              ZIO.fromAutoCloseable(ZIO.succeed(process.getInputStream)).flatMap { output =>
                ZIO.attemptBlockingCancelable {
                  val text = String(output.readAllBytes(), UTF_8)
                  Option.when(process.waitFor() == 0)(text)
                }(ZIO.succeed(process.destroyForcibly()))
              }
          }
          .orElseSucceed(None)
end DiffBase
