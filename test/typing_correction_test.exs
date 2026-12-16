# SPDX-License-Identifier: MPL-2.0

defmodule Hypatia.TypingCorrectionTest do
  use ExUnit.Case, async: true

  alias Hypatia.DecisionEvidenceGraph
  alias Hypatia.TypingCorrection
  alias Hypatia.WithdrawalReason

  setup do
    root =
      Path.join(
        System.tmp_dir!(),
        "hypatia-corrections-#{System.unique_integer([:positive])}"
      )

    File.mkdir_p!(root)
    on_exit(fn -> File.rm_rf!(root) end)
    %{root: root, graph: graph()}
  end

  defp graph do
    {:ok, withdrawn} = WithdrawalReason.new(["duplicate"], :row)

    {:ok, graph} =
      DecisionEvidenceGraph.new(
        %{
          "finding" => %{kind: :finding, claim: :any},
          "row-1" => %{kind: :outcome_row, claim: :any, state: withdrawn},
          "row-2" => %{kind: :outcome_row, claim: :any}
        },
        [
          %{from: "finding", to: "row-1", transfer_scope: :row},
          %{from: "finding", to: "row-2", transfer_scope: :row}
        ]
      )

    graph
  end

  defp correction(overrides) do
    Map.merge(
      %{
        id: "corr-1",
        node: "finding",
        field: :claim,
        to: :threshold,
        by: "Jonathan"
      },
      overrides
    )
  end

  test "incoming alone changes nothing; counts separate pending", %{
    root: root,
    graph: graph
  } do
    {:ok, %{states: before}} = DecisionEvidenceGraph.propagate(graph)

    assert {:ok, :incoming} = TypingCorrection.record_incoming(correction(%{}), root)

    {:ok, %{states: after_incoming}} = DecisionEvidenceGraph.propagate(graph)
    assert after_incoming == before
    assert graph.nodes["finding"].claim == :any

    assert {:ok, %{incoming_pending: 1, processed: 0, refused: 0, entries: 1}} =
             TypingCorrection.counts(root)
  end

  test "processed applies, propagates, records before/after; incoming kept", %{
    root: root,
    graph: graph
  } do
    assert {:ok, :incoming} = TypingCorrection.record_incoming(correction(%{}), root)

    assert {:ok, :processed, new_graph, report} =
             TypingCorrection.process("corr-1", graph, root)

    assert new_graph.nodes["finding"].claim == :threshold
    assert DecisionEvidenceGraph.survives?(graph, report.before, "finding")
    refute DecisionEvidenceGraph.survives?(new_graph, report.after, "finding")

    assert {:ok, entries} = TypingCorrection.audit(root)
    assert Enum.map(entries, & &1["stage"]) == ["incoming", "processed"]
    assert hd(entries)["correction"]["to"] == "threshold"

    assert {:ok, %{incoming_pending: 0, processed: 1, refused: 0, entries: 2}} =
             TypingCorrection.counts(root)
  end

  test "refused changes nothing but logs, with reason", %{root: root, graph: graph} do
    assert {:ok, :incoming} =
             TypingCorrection.record_incoming(correction(%{to: :sometimes}), root)

    assert {:error, :refused, {:unknown_claim, "sometimes"}} =
             TypingCorrection.process("corr-1", graph, root)

    assert graph.nodes["finding"].claim == :any

    assert {:ok, entries} = TypingCorrection.audit(root)
    assert Enum.map(entries, & &1["stage"]) == ["incoming", "refused"]
    assert List.last(entries)["reason"] =~ "unknown_claim"

    assert {:ok, %{incoming_pending: 0, processed: 0, refused: 1}} =
             TypingCorrection.counts(root)
  end

  test "weakening retype is refused", %{root: root} do
    {:ok, graph} =
      DecisionEvidenceGraph.new(
        %{"finding" => %{kind: :finding, claim: :threshold}},
        []
      )

    assert {:ok, :incoming} =
             TypingCorrection.record_incoming(correction(%{to: :any}), root)

    assert {:error, :refused, :weakening_claim} =
             TypingCorrection.process("corr-1", graph, root)
  end

  test "duplicate incoming is idempotent; conflicting id is refused", %{root: root} do
    assert {:ok, :incoming} = TypingCorrection.record_incoming(correction(%{}), root)
    assert {:ok, :duplicate_incoming} = TypingCorrection.record_incoming(correction(%{}), root)

    assert {:error, :correction_id_conflict} =
             TypingCorrection.record_incoming(correction(%{to: :any}), root)

    assert {:ok, %{entries: 1}} = TypingCorrection.counts(root)
  end

  test "processing twice: second is already_processed, logged, state unchanged", %{
    root: root,
    graph: graph
  } do
    assert {:ok, :incoming} = TypingCorrection.record_incoming(correction(%{}), root)

    assert {:ok, :processed, new_graph, _report} =
             TypingCorrection.process("corr-1", graph, root)

    assert {:ok, :already_processed, ^new_graph} =
             TypingCorrection.process("corr-1", new_graph, root)

    assert {:ok, entries} = TypingCorrection.audit(root)

    assert Enum.map(entries, & &1["stage"]) == [
             "incoming",
             "processed",
             "already_processed"
           ]
  end

  test "relabel preserves fibres; silent witness drop refused; explicit drop processed",
       %{root: root, graph: graph} do
    # Relabel kind: witnesses unchanged.
    assert {:ok, :incoming} =
             TypingCorrection.record_incoming(
               correction(%{id: "corr-kind", field: :kind, to: :decision}),
               root
             )

    assert {:ok, :processed, relabelled, _} =
             TypingCorrection.process("corr-kind", graph, root)

    assert DecisionEvidenceGraph.witnesses(relabelled) ==
             DecisionEvidenceGraph.witnesses(graph)

    # Support replacement dropping row-2 silently: refused.
    assert {:ok, :incoming} =
             TypingCorrection.record_incoming(
               correction(%{id: "corr-drop", field: :support, to: ["row-1"]}),
               root
             )

    assert {:error, :refused, {:unrecorded_fibre_change, %{dropped: ["row-2"]}}} =
             TypingCorrection.process("corr-drop", graph, root)

    # Same drop, declared with its witness mapping: processed.
    assert {:ok, :incoming} =
             TypingCorrection.record_incoming(
               correction(%{
                 id: "corr-drop-declared",
                 field: :support,
                 to: ["row-1"],
                 fibre_change: %{drop: ["row-2"], add: []}
               }),
               root
             )

    assert {:ok, :processed, dropped_graph, _} =
             TypingCorrection.process("corr-drop-declared", graph, root)

    assert DecisionEvidenceGraph.fibre(dropped_graph, "row-2") == MapSet.new()
    assert DecisionEvidenceGraph.fibre(dropped_graph, "row-1") == MapSet.new(["finding"])
  end

  test "propagation unions fibre witnesses, never discards", %{graph: graph} do
    {:ok, %{witnesses: witnesses}} = DecisionEvidenceGraph.propagate(graph)
    assert witnesses["finding"] == MapSet.new(["row-1"])
    assert witnesses["row-1"] == MapSet.new(["row-1"])
    assert witnesses["row-2"] == MapSet.new()
  end
end
