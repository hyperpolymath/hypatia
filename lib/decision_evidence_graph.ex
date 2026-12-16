# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.DecisionEvidenceGraph do
  @moduledoc """
  Decision evidence graph with constraint propagation (E0-07, owner
  direction 2026-12-16). Builds on the withdrawal-reason hybrid
  lattice (`Hypatia.WithdrawalReason`) and E0-32 outcome support.
  The Idris mirror is `src/Hypatia/ABI/DecisionEvidenceGraph.idr`.

  Nodes are decisions, findings, outcome rows and recipes. An edge
  `from -> to` says "from rests on to" and carries a transfer scope:
  the constraint propagated along it is the support node's element
  with its grounds unchanged and its scope widened to at least the
  edge's transfer scope (a row withdrawal reaches a recipe-tier
  fact at recipe scope). Bottom propagates nothing: intact support
  constrains nobody.

  Propagation is Kleene iteration to the least fixed point: repeat
  `state[from] := state[from] join transfer(state[to])` over every
  edge until nothing changes. The lattice is finite (4 ground atoms,
  4 scopes; height 7), updates only join, so each round either
  reaches the fixed point or strictly raises some node, and the
  iteration terminates within `nodes * height + 1` rounds; the
  bound is asserted in code, not assumed. Because join is
  commutative, associative and idempotent, the fixed point is
  independent of edge iteration order (confluence), starting from
  stronger withdrawals yields pointwise greater-or-equal states
  (monotonicity), and propagating a fixed point changes nothing
  (idempotence). The tests check all three, plus soundness (the
  result satisfies every edge constraint) and leastness against
  brute-force enumeration on small graphs.

  A node's state is the joined constraint on it, which is what
  dependents above it inherit. Whether the node itself survives is
  its claim, as in E0-32: `:any` survives while at least one
  support edge transfers bottom (per-edge independence);
  `:threshold` is a hyperedge and falls when any cited support
  transfers a non-bottom element. A node with non-bottom grounds of
  its own is withdrawn whatever its claim. State and survival are
  kept distinct on purpose: an `:any` finding can survive through
  one token while its joined state still records that another
  support was withdrawn, and a dependent resting on the finding
  inherits that constraint conservatively.

  Pure functions over an immutable graph map; no process state. The
  store and loader are E0-07's (`Hypatia.OutcomeTracker`). Dispatch
  is the first caller (E0-33): `Hypatia.DispatchManifest` propagates
  the recipe-tier fact over its outcome fibre at recipe scope before
  emitting it. E0-35 receipts before/after states.
  """

  alias Hypatia.WithdrawalReason

  @kinds [:decision, :finding, :outcome_row, :recipe]
  @claims [:any, :threshold]

  # Height of the product lattice: 4 ground atoms can be added one
  # at a time, and scope can rise 3 times.
  @height 7

  @type node_id :: String.t()
  @type graph_node :: %{
          kind: :decision | :finding | :outcome_row | :recipe,
          claim: :any | :threshold,
          state: WithdrawalReason.t()
        }
  @type edge :: %{
          from: node_id(),
          to: node_id(),
          transfer_scope: WithdrawalReason.scope(),
          provenance: [term()]
        }
  @type t :: %{nodes: %{node_id() => graph_node()}, edges: [edge()]}

  @doc "The node kinds."
  def kinds, do: @kinds

  @doc "The closed claim set."
  def claims, do: @claims

  @doc """
  Build a graph from nodes (`%{id => %{kind, claim, state}}`, claim
  defaulting to `:any` and state to bottom) and edges
  (`%{from, to, transfer_scope, provenance}`, transfer scope
  defaulting to `:row`). Unknown kinds, claims, scopes, grounds or
  edge endpoints are refused.
  """
  @spec new(map(), [map()]) :: {:ok, t()} | {:error, term()}
  def new(nodes, edges) when is_map(nodes) and is_list(edges) do
    with {:ok, nodes} <- build_nodes(nodes),
         {:ok, edges} <- build_edges(edges, nodes) do
      {:ok, %{nodes: nodes, edges: edges}}
    end
  end

  defp build_nodes(nodes) do
    Enum.reduce_while(nodes, {:ok, %{}}, fn {id, node}, {:ok, acc} ->
      kind = Map.get(node, :kind)
      claim = Map.get(node, :claim, :any)

      with true <- is_binary(id) and id != "",
           true <- kind in @kinds,
           true <- claim in @claims,
           {:ok, state} <- node_state(Map.get(node, :state)) do
        built = %{kind: kind, claim: claim, state: state}
        {:cont, {:ok, Map.put(acc, id, built)}}
      else
        {:error, _} = error -> {:halt, error}
        _ -> {:halt, {:error, {:invalid_node, id, node}}}
      end
    end)
  end

  defp node_state(nil), do: {:ok, WithdrawalReason.bottom()}
  defp node_state(%{grounds: _, scope: _} = element), do: WithdrawalReason.parse(element)
  defp node_state(reason), do: WithdrawalReason.parse(reason)

  defp build_edges(edges, nodes) do
    Enum.reduce_while(edges, {:ok, []}, fn edge, {:ok, acc} ->
      from = Map.get(edge, :from)
      to = Map.get(edge, :to)
      scope = Map.get(edge, :transfer_scope, :row)
      scope = if is_binary(scope), do: scope_atom(scope), else: scope

      cond do
        not Map.has_key?(nodes, from) ->
          {:halt, {:error, {:unknown_edge_endpoint, from}}}

        not Map.has_key?(nodes, to) ->
          {:halt, {:error, {:unknown_edge_endpoint, to}}}

        scope not in WithdrawalReason.scopes() ->
          {:halt, {:error, {:unknown_scope, scope, WithdrawalReason.scopes()}}}

        true ->
          built = %{
            from: from,
            to: to,
            transfer_scope: scope,
            provenance: Map.get(edge, :provenance, [])
          }

          {:cont, {:ok, acc ++ [built]}}
      end
    end)
  end

  defp scope_atom("row"), do: :row
  defp scope_atom("outcome_set"), do: :outcome_set
  defp scope_atom("recipe"), do: :recipe
  defp scope_atom("fleet"), do: :fleet
  defp scope_atom(other), do: other

  @doc """
  The constraint an edge propagates from a support state: grounds
  unchanged, scope widened to at least the edge's transfer scope.
  Bottom transfers bottom.
  """
  @spec transfer(WithdrawalReason.t(), edge()) :: WithdrawalReason.t()
  def transfer(state, edge) do
    if WithdrawalReason.bottom?(state) do
      WithdrawalReason.bottom()
    else
      {:ok, widened} =
        WithdrawalReason.new(MapSet.to_list(state.grounds), edge.transfer_scope)

      WithdrawalReason.join(state, widened)
    end
  end

  @doc """
  Propagate constraints to the least fixed point.

  Answers `{:ok, %{states, steps, bound}}`: the fixed-point state
  of every node, the rounds taken, and the asserted bound
  (`nodes * height + 1`). The `:edge_order` option permutes edge
  iteration; the result must not depend on it (confluence), which
  the tests check over every permutation of small graphs.
  """
  @spec propagate(t(), keyword()) :: {:ok, map()} | {:error, term()}
  def propagate(graph, opts \\ []) do
    edges = Keyword.get(opts, :edge_order, graph.edges)
    states = Map.new(graph.nodes, fn {id, node} -> {id, node.state} end)

    # Fibre witnesses travel with the state: a node's witness set
    # is itself when its own element is non-bottom, plus every
    # support whose transferred element contributed, transitively.
    # Join unions witnesses, never discards them, so which evidence
    # supported a strengthened state stays reconstructible.
    witnesses =
      Map.new(graph.nodes, fn {id, node} ->
        if WithdrawalReason.bottom?(node.state),
          do: {id, MapSet.new()},
          else: {id, MapSet.new([id])}
      end)

    bound = map_size(graph.nodes) * @height + 1

    iterate(graph, edges, states, witnesses, 0, bound)
  end

  defp iterate(_graph, _edges, _states, _witnesses, steps, bound)
       when steps > bound do
    {:error, {:bound_exceeded, bound}}
  end

  defp iterate(graph, edges, states, witnesses, steps, bound) do
    {next, next_witnesses} =
      Enum.reduce(edges, {states, witnesses}, fn edge, {acc, wacc} ->
        constraint = transfer(Map.fetch!(acc, edge.to), edge)
        acc = Map.update!(acc, edge.from, &WithdrawalReason.join(&1, constraint))

        wacc =
          if WithdrawalReason.bottom?(constraint) do
            wacc
          else
            contributed =
              wacc |> Map.fetch!(edge.to) |> MapSet.put(edge.to)

            Map.update!(wacc, edge.from, &MapSet.union(&1, contributed))
          end

        {acc, wacc}
      end)

    if next == states and next_witnesses == witnesses do
      {:ok, %{states: states, witnesses: witnesses, steps: steps + 1, bound: bound}}
    else
      iterate(graph, edges, next, next_witnesses, steps + 1, bound)
    end
  end

  @doc """
  The fibre (echo witnesses) over a node: every node that rests
  directly on it. Withdrawing a node enumerates its dependents
  through this fibre, not by scanning and hoping; a threshold
  claim over a fibre requires the whole fibre intact.
  """
  def fibre(graph, node_id) do
    graph.edges
    |> Enum.filter(&(&1.to == node_id))
    |> MapSet.new(& &1.from)
  end

  @doc """
  The witness set of every node: its support closure, the echo
  witnesses whose evidence the node rests on, itself included.
  Retyping or correcting a node must preserve this set unless the
  change is explicit and recorded (see
  `Hypatia.TypingCorrection`).
  """
  def witnesses(graph) do
    Map.new(graph.nodes, fn {id, _node} -> {id, support_closure(graph, id)} end)
  end

  defp support_closure(graph, id), do: support_closure(graph, [id], MapSet.new())

  defp support_closure(_graph, [], seen), do: seen

  defp support_closure(graph, [id | rest], seen) do
    if MapSet.member?(seen, id) do
      support_closure(graph, rest, seen)
    else
      supports =
        graph.edges
        |> Enum.filter(&(&1.from == id))
        |> Enum.map(& &1.to)

      support_closure(graph, supports ++ rest, MapSet.put(seen, id))
    end
  end

  @doc """
  Soundness receipt: do these states satisfy every edge constraint
  (`state[from] >= transfer(state[to])`) and cover every node at
  least at its initial state?
  """
  @spec sound?(t(), %{node_id() => WithdrawalReason.t()}) :: boolean()
  def sound?(graph, states) do
    Enum.all?(graph.nodes, fn {id, node} ->
      case Map.fetch(states, id) do
        {:ok, state} -> WithdrawalReason.leq?(node.state, state)
        :error -> false
      end
    end) and
      Enum.all?(graph.edges, fn edge ->
        WithdrawalReason.leq?(
          transfer(Map.fetch!(states, edge.to), edge),
          Map.fetch!(states, edge.from)
        )
      end)
  end

  @doc "Is the node withdrawn at these states (non-bottom grounds)?"
  @spec withdrawn?(%{node_id() => WithdrawalReason.t()}, node_id()) :: boolean()
  def withdrawn?(states, id) do
    not WithdrawalReason.bottom?(Map.fetch!(states, id))
  end

  @doc """
  Does the node survive at these states, by its claim? Its own
  non-bottom grounds withdraw it whatever the claim. Otherwise
  `:any` needs one support edge transferring bottom, `:threshold`
  needs every support edge to transfer bottom. A node with no
  support edges survives on its own state alone.
  """
  @spec survives?(t(), %{node_id() => WithdrawalReason.t()}, node_id()) :: boolean()
  def survives?(graph, states, id) do
    node = Map.fetch!(graph.nodes, id)
    support = Enum.filter(graph.edges, &(&1.from == id))

    cond do
      not WithdrawalReason.bottom?(node.state) ->
        false

      support == [] ->
        true

      node.claim == :any ->
        Enum.any?(support, fn edge ->
          WithdrawalReason.bottom?(transfer(Map.fetch!(states, edge.to), edge))
        end)

      node.claim == :threshold ->
        Enum.all?(support, fn edge ->
          WithdrawalReason.bottom?(transfer(Map.fetch!(states, edge.to), edge))
        end)
    end
  end

  @doc """
  Build the graph of findings resting on outcome rows (E0-32
  tokens), with each row's withdrawal element as its state.
  `findings` are maps with `:id`, optional `:claim`, and
  `:evidence` tokens carrying `:outcomes` row ids;
  `withdrawn_elements` is `Hypatia.OutcomeTracker.withdrawn_elements/1`'s
  map. Dispatch's recipe-tier graph is built by
  `Hypatia.DispatchManifest.recipe_tier_graph/3` instead, because a
  threshold fact cites its set by digest, not by row id; this bridge
  remains for findings that cite rows directly.
  """
  @spec from_findings([map()], %{node_id() => WithdrawalReason.t()}) ::
          {:ok, t()} | {:error, term()}
  def from_findings(findings, withdrawn_elements) do
    row_ids =
      findings
      |> Enum.flat_map(fn finding ->
        finding
        |> Map.get(:evidence, [])
        |> Enum.flat_map(&Map.get(&1, :outcomes, []))
      end)
      |> Enum.uniq()

    nodes =
      Map.merge(
        Map.new(findings, fn finding ->
          {finding.id, %{kind: :finding, claim: Map.get(finding, :claim, :any)}}
        end),
        Map.new(row_ids, fn row_id ->
          {row_id,
           %{
             kind: :outcome_row,
             state: Map.get(withdrawn_elements, row_id, WithdrawalReason.bottom())
           }}
        end)
      )

    edges =
      Enum.flat_map(findings, fn finding ->
        finding
        |> Map.get(:evidence, [])
        |> Enum.flat_map(&Map.get(&1, :outcomes, []))
        |> Enum.uniq()
        |> Enum.map(&%{from: finding.id, to: &1})
      end)

    new(nodes, edges)
  end
end
