package histos.client

import histos.central.DeploymentId
import histos.publish.PublishToken
import histos.server.{Call, ProofAsk}

/** The publish family. `--base` is a [[ProofAsk.Base]] the daemon resolves. */
private[client] object BatchPublish:
  def parse(args: List[String], preview: Boolean): Either[String, Call] =
    args match
      case "publish" :: rest if !preview             => command(rest, preview = false)
      case "preview" :: "publish" :: rest if preview => command(rest, preview = true)
      case _                                         => Left("publish needs a place")

  private def command(args: List[String], preview: Boolean): Either[String, Call] =
    args match
      case Nil                         => Left("publish needs a place")
      case "check" :: rest if !preview =>
        base(rest).flatMap: (asked, tokens) =>
          publishTokens(tokens).map(found => Call.PublishCheck(found, ProofAsk.Base(asked)))
      case "local" :: rest =>
        if preview then publishTokens(rest).map(Call.PreviewPublishLocal(_))
        else
          base(rest).flatMap: (asked, tokens) =>
            publishTokens(tokens).map(found => Call.PublishLocal(found, ProofAsk.Base(asked)))
      case "withdraw" :: Nil if !preview => Right(Call.PublishWithdraw)
      case "snapshots" :: rest           =>
        BatchWords
          .option(rest, "--base")
          .flatMap: (_, tokens) =>
            BatchWords
              .unknown(tokens)
              .map: _ =>
                if preview then Call.PreviewPublishSnapshots(tokens)
                else Call.PublishSnapshots(tokens)
      case "github" :: rest if !preview =>
        BatchWords.unknown(rest).map(_ => Call.PublishGithub(rest))
      case "release" :: rest if !preview =>
        val (automatic, tokens) = BatchWords.flag(rest, "--automatic")
        BatchWords
          .option(tokens, "--base")
          .flatMap: (_, kept) =>
            BatchWords.unknown(kept).map(_ => Call.PublishRelease(kept, automatic))
      case "promote" :: id :: Nil if !preview =>
        DeploymentId.from(id).left.map(_.message).map(Call.PublishPromote(_))
      case "drop" :: id :: Nil if !preview =>
        DeploymentId.from(id).left.map(_.message).map(Call.PublishDrop(_))
      case "assets" :: rest if !preview =>
        BatchWords.unknown(rest).map(_ => Call.PublishAssets(rest))
      case other :: _ => Left(s"publish $other is not a place")

  private def base(args: List[String]): Either[String, (Option[String], List[String])] =
    BatchWords.option(args, "--base")

  private def publishTokens(raw: List[String]): Either[String, List[PublishToken]] =
    raw.foldLeft[Either[String, List[PublishToken]]](Right(Nil)): (acc, token) =>
      acc.flatMap(have => PublishToken.from(token).left.map(_.message).map(found => have :+ found))
end BatchPublish
