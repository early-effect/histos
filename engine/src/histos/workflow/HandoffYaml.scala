package histos.workflow

import histos.TaskTransfer
import histos.build.HandoffStore

private[workflow] object HandoffYaml:
  private val Step = "verify-tasks"

  def outputs(cuts: List[TaskTransfer]): List[String] =
    if cuts.isEmpty then Nil
    else
      "    outputs:" :: cuts.flatMap: transfer =>
        val id = transfer.token
        List(
          s"      $id-id: $${{ steps.$id.outputs.artifact-id }}",
          s"      $id-sha: $${{ steps.$Step.outputs.$id-sha }}",
        )

  def upload(transfer: TaskTransfer): List[String] =
    val id = transfer.token
    List(
      s"      - uses: ${ActionPins.uploadArtifact.line}",
      s"        id: $id",
      "        with:",
      s"          name: histos-$id-$${{ github.run_id }}-$${{ github.run_attempt }}",
      s"          path: ${HandoffStore.exported(transfer)}",
      "          if-no-files-found: error",
      "          include-hidden-files: true",
      "          retention-days: 1",
    )

  def download(transfer: TaskTransfer): List[String] = List(
    s"      - uses: ${ActionPins.downloadArtifact.line}",
    "        with:",
    s"          artifact-ids: $${{ needs.${transfer.from.value}.outputs.${transfer.token}-id }}",
    s"          path: ${HandoffStore.downloaded(transfer)}",
  )

  def environment(cuts: List[TaskTransfer]): List[String] = cuts.map: transfer =>
    s"          ${HandoffStore.digestConfig(transfer)}: $${{ needs.${transfer.from.value}.outputs.${transfer.token}-sha }}"

  def step(cuts: List[TaskTransfer]): List[String] = if cuts.isEmpty then Nil else List(s"        id: $Step")
end HandoffYaml
