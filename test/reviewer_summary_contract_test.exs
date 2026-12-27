# SPDX-License-Identifier: MPL-2.0
defmodule Hypatia.ReviewerSummaryContractTest do
  use ExUnit.Case, async: true

  alias Hypatia.{Kyaml, Workflow}

  @workflows Path.expand("../.github/workflows", __DIR__)
  @standards "metadatastician/standards/.github/workflows/"

  defp workflow(file) do
    assert {:ok, %Workflow{} = parsed} = Workflow.read(Path.join(@workflows, file))
    parsed
  end

  defp job(workflow, id) do
    found = Enum.find(workflow.jobs, &(&1.id == id))
    assert %Workflow.Job{} = found
    found
  end

  defp field(node, key), do: node |> Kyaml.get(key) |> Workflow.text()
  defp fields(node), do: Map.new(Workflow.entries(node), &{&1.key.value, Workflow.text(&1.value)})
  defp items(node), do: node |> Workflow.items() |> Enum.map(&Workflow.text/1)
  defp compact(text), do: text |> String.split() |> Enum.join(" ")

  defp standards_pin do
    caller = workflow("governance.yml") |> job("governance")
    [source, pin] = String.split(caller.uses, "@")
    assert source == @standards <> "governance-reusable.yml"
    assert pin =~ ~r/\A[0-9a-f]{40}\z/
    pin
  end

  test "summary consumes the existing scan's result and artifact on every PR outcome" do
    scan = workflow("hypatia-scan.yml")
    assert Enum.sort(Enum.map(scan.jobs, & &1.id)) == ["hypatia", "verdict"]
    assert Enum.sort(scan.triggers) == ["pull_request", "push", "schedule", "workflow_dispatch"]
    summary = job(scan, "verdict")

    assert summary.uses == @standards <> "fork-governance-reusable.yml@" <> standards_pin()
    assert items(Kyaml.get(summary.node, "needs")) == ["hypatia"]
    assert summary.if == "${{ always() && github.event_name == 'pull_request' }}"

    inputs = fields(Kyaml.get(summary.node, "with"))
    assert inputs["pr-number"] == "${{ format('{0}', github.event.pull_request.number) }}"
    assert inputs["hypatia-result"] == "${{ needs.hypatia.result }}"
    assert inputs["hypatia-verdict"] == "${{ needs.hypatia.outputs.verdict }}"
    assert inputs["hypatia-advisory"] == "${{ needs.hypatia.outputs.advisory }}"
    assert inputs["hypatia-artifact"] == "verdict-grid"
    # Omission keeps the renderer pinned to the reusable's own commit.
    refute Map.has_key?(inputs, "canon-ref")
  end

  test "undeployed DEED and K9 lanes cannot borrow another check's success" do
    summary = workflow("hypatia-scan.yml") |> job("verdict")
    inputs = fields(Kyaml.get(summary.node, "with"))

    for input <- ["deed-result", "k9-result", "k9-verdict", "k9-artifact"] do
      assert Map.fetch!(inputs, input) == ""
    end
  end

  test "comment writer has no scanner PAT or security-events write permission" do
    scan = workflow("hypatia-scan.yml")
    scanner = job(scan, "hypatia")
    summary = job(scan, "verdict")

    assert fields(scan.permissions) == %{
             "actions" => "read",
             "contents" => "read",
             "security-events" => "write"
           }

    assert fields(Kyaml.get(scanner.node, "secrets")) == %{
             "HYPATIA_SCAN_PAT" => "${{ secrets.HYPATIA_SCAN_PAT }}"
           }

    assert field(Kyaml.get(scanner.node, "with"), "hypatia-ref") ==
             "${{ github.event.pull_request.base.sha || github.sha }}"

    assert fields(summary.permissions) == %{
             "actions" => "read",
             "contents" => "read",
             "pull-requests" => "write"
           }

    assert Kyaml.get(summary.node, "secrets") == nil
    assert summary.steps == []
  end

  test "fork publisher accepts only the completed scan workflow's fork PR route" do
    scan = workflow("hypatia-scan.yml")
    publisher = workflow("fork-governance-publish.yml")
    assert publisher.triggers == ["workflow_run"]
    event = publisher.doc |> Kyaml.get("on") |> Kyaml.get("workflow_run")
    assert items(Kyaml.get(event, "workflows")) == [field(scan.doc, "name")]
    assert items(Kyaml.get(event, "types")) == ["completed"]
    assert [%Workflow.Job{id: "publish"} = publish] = publisher.jobs

    assert compact(publish.if) ==
             "${{ github.event.workflow_run.event == 'pull_request' && github.event.workflow_run.head_repository.full_name != github.repository }}"

    assert publish.uses ==
             @standards <> "fork-governance-publish-reusable.yml@" <> standards_pin()
  end

  test "privileged publisher delegates to the pinned data-only callee without fork checkout" do
    publisher = workflow("fork-governance-publish.yml")
    publish = job(publisher, "publish")
    assert fields(publisher.permissions) == %{}
    assert fields(publish.permissions) == %{"actions" => "read", "pull-requests" => "write"}
    assert Kyaml.get(publish.node, "secrets") == nil
    assert Kyaml.get(publish.node, "with") == nil
    assert publish.steps == []
    assert publish.runs_on == nil
  end
end
