# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.DecisionEvidenceGraphTest do
  @moduledoc """
  E0-07: decision evidence graph constraint propagation.

  Receipts: chain/diamond/cycle fixed points, threshold hyperedge
  vs any-claim survivor, scope widening, confluence over every
  edge permutation, monotonicity, idempotence, soundness, and
  leastness against brute-force enumeration. A mutant propagation
  that drops an edge, or a non-monotone update that replaces
  instead of joining, fails these tests (checked by hand against
  both mutants; see the pull request).
  """

  use ExUnit.Case, async: true

  alias Hypatia.DecisionEvidenceGraph, as: Graph
  alias Hypatia.WithdrawalReason

  defp element(grounds, scope \\ :row) do
    {:ok, element} = WithdrawalReason.new(grounds, scope)
    element
  end

  defp graph!(nodes, edges) do
    {:ok, graph} = Graph.new(nodes, edges)
    graph
  end

  defp propagate!(graph, opts \\ []) do
    {:ok, result} = Graph.propagate(graph, opts)
    result
  end

  test "chain: a withdrawal propagates along rests-on edges to the decision" do
    graph =
      graph!(
        %{
          "decision" => %{kind: :decision},
          "finding" => %{kind: :finding, claim: :threshold},
          "row-1" => %{kind: :outcome_row, state: element(["duplicate"])}
        },
        [
          %{from: "decision", to: "finding"},
          %{from: "finding", to: "row-1"}
        ]
      )

    %{states: states, steps: steps, bound: bound} = propagate!(graph)

    assert states["finding"].grounds == MapSet.new(["duplicate"])
    assert states["decision"].grounds == MapSet.new(["duplicate"])
    assert Graph.withdrawn?(states, "decision")
    refute Graph.survives?(graph, states, "finding")
    assert steps <= bound
    assert Graph.sound?(graph, states)
  end

  test "diamond: grounds from both supports join at the dependent" do
    graph =
      graph!(
        %{
          "recipe" => %{kind: :recipe, claim: :threshold},
          "row-1" => %{kind: :outcome_row, state: element(["duplicate"])},
          "row-2" => %{kind: :outcome_row, state: element(["superseded"])}
        },
        [
          %{from: "recipe", to: "row-1", transfer_scope: :recipe},
          %{from: "recipe", to: "row-2", transfer_scope: :recipe}
        ]
      )

    %{states: states} = propagate!(graph)

    assert states["recipe"].grounds == MapSet.new(["duplicate", "superseded"])
    # Scope widened along the edges: a row withdrawal reaches the
    # recipe at recipe scope.
    assert states["recipe"].scope == :recipe
    assert Graph.sound?(graph, states)
  end

  test "cycle: mutual support reaches a fixed point and falls together" do
    graph =
      graph!(
        %{
          "a" => %{kind: :finding, claim: :threshold},
          "b" => %{kind: :finding, claim: :threshold, state: element(["verification_invalid"])}
        },
        [
          %{from: "a", to: "b"},
          %{from: "b", to: "a"}
        ]
      )

    %{states: states} = propagate!(graph)

    assert states["a"].grounds == MapSet.new(["verification_invalid"])
    assert states["b"].grounds == MapSet.new(["verification_invalid"])
    refute Graph.survives?(graph, states, "a")
    refute Graph.survives?(graph, states, "b")
    assert Graph.sound?(graph, states)
  end

  test "any claim survives through one intact support; threshold falls" do
    nodes = %{
      "any-finding" => %{kind: :finding, claim: :any},
      "threshold-finding" => %{kind: :finding, claim: :threshold},
      "row-1" => %{kind: :outcome_row, state: element(["duplicate"])},
      "row-2" => %{kind: :outcome_row}
    }

    edges = [
      %{from: "any-finding", to: "row-1"},
      %{from: "any-finding", to: "row-2"},
      %{from: "threshold-finding", to: "row-1"},
      %{from: "threshold-finding", to: "row-2"}
    ]

    graph = graph!(nodes, edges)
    %{states: states} = propagate!(graph)

    assert Graph.survives?(graph, states, "any-finding")
    refute Graph.survives?(graph, states, "threshold-finding")

    # The joined state still records the withdrawn support, so a
    # dependent above the surviving finding inherits the constraint.
    assert states["any-finding"].grounds == MapSet.new(["duplicate"])
  end

  test "intact support propagates nothing" do
    graph =
      graph!(
        %{
          "finding" => %{kind: :finding},
          "row-1" => %{kind: :outcome_row}
        },
        [%{from: "finding", to: "row-1", transfer_scope: :fleet}]
      )

    %{states: states} = propagate!(graph)
    assert states["finding"] == WithdrawalReason.bottom()
    assert Graph.survives?(graph, states, "finding")
  end

  test "confluence: every edge permutation gives identical final states" do
    graph =
      graph!(
        %{
          "decision" => %{kind: :decision},
          "finding-a" => %{kind: :finding, claim: :threshold},
          "finding-b" => %{kind: :finding, claim: :any},
          "row-1" => %{kind: :outcome_row, state: element(["duplicate"])},
          "row-2" => %{kind: :outcome_row, state: element(["superseded"], :recipe)}
        },
        [
          %{from: "decision", to: "finding-a"},
          %{from: "decision", to: "finding-b"},
          %{from: "finding-a", to: "row-1", transfer_scope: :recipe},
          %{from: "finding-a", to: "row-2"},
          %{from: "finding-b", to: "row-2"},
          %{from: "finding-b", to: "finding-a"}
        ]
      )

    expected = propagate!(graph).states

    for permutation <- permutations(graph.edges) do
      assert propagate!(graph, edge_order: permutation).states == expected
    end
  end

  defp permutations([]), do: [[]]

  defp permutations(list) do
    for item <- list, rest <- permutations(list -- [item]), do: [item | rest]
  end

  test "monotonicity: stronger initial withdrawals yield pointwise " <>
         "greater-or-equal final states" do
    build = fn row_state ->
      graph!(
        %{
          "finding" => %{kind: :finding, claim: :threshold},
          "row-1" => %{kind: :outcome_row, state: row_state}
        },
        [%{from: "finding", to: "row-1", transfer_scope: :recipe}]
      )
    end

    weaker = propagate!(build.(element(["duplicate"]))).states
    stronger = propagate!(build.(element(["duplicate", "superseded"]))).states

    for id <- ["finding", "row-1"] do
      assert WithdrawalReason.leq?(weaker[id], stronger[id])
    end

    refute WithdrawalReason.leq?(stronger["finding"], weaker["finding"])
  end

  test "idempotence: propagating a fixed point changes nothing" do
    graph =
      graph!(
        %{
          "a" => %{kind: :finding},
          "b" => %{kind: :finding, state: element(["duplicate"])},
          "c" => %{kind: :outcome_row, state: element(["superseded"])}
        },
        [
          %{from: "a", to: "b"},
          %{from: "b", to: "c"},
          %{from: "a", to: "c"}
        ]
      )

    %{states: states} = propagate!(graph)

    fixed =
      graph!(
        Map.new(graph.nodes, fn {id, node} -> {id, %{node | state: states[id]}} end),
        graph.edges
      )

    assert propagate!(fixed).states == states
  end

  test "leastness: no smaller state assignment satisfies the constraints " <>
         "(brute force over the relevant sublattice)" do
    graph =
      graph!(
        %{
          "a" => %{kind: :finding},
          "b" => %{kind: :finding},
          "row-1" => %{kind: :outcome_row, state: element(["duplicate"])}
        },
        [
          %{from: "a", to: "b"},
          %{from: "b", to: "row-1", transfer_scope: :recipe}
        ]
      )

    %{states: states} = propagate!(graph)
    assert Graph.sound?(graph, states)

    # Every assignment of the sublattice generated by the grounds
    # and scopes in play, checked against the same soundness
    # receipt: none that satisfies the constraints is pointwise
    # smaller than the fixed point.
    candidates =
      for grounds <- [[], ["duplicate"], ["superseded"], ["duplicate", "superseded"]],
          scope <- [:row, :recipe] do
        element(grounds, scope)
      end

    for a <- candidates, b <- candidates, row <- candidates do
      assignment = %{"a" => a, "b" => b, "row-1" => row}

      if Graph.sound?(graph, assignment) do
        for id <- ["a", "b", "row-1"] do
          assert WithdrawalReason.leq?(states[id], assignment[id]),
                 "assignment #{inspect(assignment)} is smaller at #{id}"
        end
      end
    end
  end

  test "unknown grounds, kinds, claims, scopes and endpoints are refused" do
    assert {:error, {:unknown_grounds, ["other"], _atoms}} =
             Graph.new(%{"row-1" => %{kind: :outcome_row, state: "other"}}, [])

    assert {:error, {:invalid_node, "x", _node}} =
             Graph.new(%{"x" => %{kind: :widget}}, [])

    assert {:error, {:invalid_node, "x", _node}} =
             Graph.new(%{"x" => %{kind: :finding, claim: :most}}, [])

    assert {:error, {:unknown_edge_endpoint, "ghost"}} =
             Graph.new(%{"x" => %{kind: :finding}}, [%{from: "x", to: "ghost"}])

    assert {:error, {:unknown_scope, :estate, _scopes}} =
             Graph.new(
               %{"x" => %{kind: :finding}, "y" => %{kind: :outcome_row}},
               [%{from: "x", to: "y", transfer_scope: :estate}]
             )
  end

  test "from_findings bridges E0-32 tokens and withdrawn elements" do
    findings = [
      %{
        id: "finding-1",
        claim: :threshold,
        evidence: [%{outcomes: ["row-1", "row-2"]}]
      },
      %{id: "finding-2", claim: :any, evidence: [%{outcomes: ["row-1", "row-2"]}]}
    ]

    withdrawn = %{"row-1" => element(["recorded_in_error"])}

    assert {:ok, graph} = Graph.from_findings(findings, withdrawn)
    %{states: states} = propagate!(graph)

    refute Graph.survives?(graph, states, "finding-1")
    assert Graph.survives?(graph, states, "finding-2")
    assert states["finding-1"].grounds == MapSet.new(["recorded_in_error"])
  end
end
