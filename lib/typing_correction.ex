# SPDX-License-Identifier: MPL-2.0

defmodule Hypatia.TypingCorrection do
  @moduledoc """
  Typing corrections to the decision evidence graph, with an
  incoming/processed/refused lifecycle (E0-07).

  A typing correction reclassifies a node's kind or claim type,
  strengthens its withdrawal element (grounds/scope, by join), or
  replaces its support edges. Receipt is never conflated with
  effect:

  1. **Incoming** — `record_incoming/3` records the correction
     verbatim, with provenance and timestamp, in the append-only
     hash-chained audit log `corrections/audit.jsonl` under the
     data root. Graph state and propagation are unchanged. A
     pending incoming correction is not evidence anything changed.
  2. **Processed** — `process/3` validates the correction against
     the closed kind/claim/scope/grounds sets, applies it, re-runs
     propagation to its fixed point, and appends a processed entry
     referencing the incoming one, with before/after states and
     affected nodes. The incoming record is never overwritten.
  3. **Refused** — an invalid type, a weakening retype (threshold
     claim to any, narrower scope), or unrecorded fibre loss is
     logged with its reason; state is unchanged.

  Idempotence follows the double-withdrawal pattern: a duplicate
  incoming correction (same id and content) is a no-op receipt,
  and processing an already-processed correction answers
  `:already_processed`, state unchanged, attempt still logged.

  ## Fibres

  Every correction must preserve fibres: the witness set of each
  node (its support closure, the echo witnesses it rests on) is
  compared before and after. A relabel preserves fibres by
  construction and the check proves it. A support replacement
  that drops, merges or splits witnesses is refused unless the
  correction explicitly declares the fibre change
  (`fibre_change: %{drop: [...], add: [...]}`) matching the actual
  delta, so the echo over each affected point remains
  reconstructible from the audit log.

  Counts are always separated — incoming-pending, processed,
  refused — never aggregated into one "corrections" number; see
  `counts/1`.
  """

  alias Hypatia.DecisionEvidenceGraph
  alias Hypatia.WithdrawalReason

  @fields ~w(kind claim grounds scope support)
  @genesis String.duplicate("0", 64)

  @doc """
  Record a correction as incoming, verbatim. The correction is a
  map with `:id`, `:node`, `:field`, `:to` and `:by`, and optional
  `:evidence` and `:fibre_change`. Nothing is validated against
  the closed type sets here and nothing is applied: that is what
  processing is for. A duplicate (same id, same content) answers
  `{:ok, :duplicate_incoming}` and appends nothing; the same id
  with different content is `{:error, :correction_id_conflict}`.
  """
  def record_incoming(correction, data_root) when is_map(correction) do
    with {:ok, id} <- fetch_string(correction, :id),
         {:ok, _by} <- fetch_string(correction, :by),
         {:ok, entries} <- audit(data_root) do
      verbatim = verbatim(correction)

      case Enum.find(entries, &(&1["correction_id"] == id and &1["stage"] == "incoming")) do
        nil ->
          append(data_root, %{
            "stage" => "incoming",
            "correction_id" => id,
            "correction" => verbatim
          })
          |> case do
            :ok -> {:ok, :incoming}
            error -> error
          end

        %{"correction" => ^verbatim} ->
          {:ok, :duplicate_incoming}

        _other ->
          {:error, :correction_id_conflict}
      end
    end
  end

  @doc """
  Process an incoming correction against a graph.

  Answers `{:ok, :processed, new_graph, report}` where the report
  carries `:before` and `:after` fixed-point states and the
  `:affected` node ids; `{:ok, :already_processed, graph}` for a
  repeat; `{:error, :refused, reason}` when validation, weakening
  or fibre checks refuse it (logged, state unchanged); and
  `{:error, :not_found}` when no incoming correction has that id.
  """
  def process(id, graph, data_root) when is_binary(id) do
    with {:ok, entries} <- audit(data_root),
         {:ok, incoming} <- fetch_incoming(entries, id) do
      cond do
        Enum.any?(entries, &(&1["correction_id"] == id and &1["stage"] == "processed")) ->
          :ok =
            append(data_root, %{
              "stage" => "already_processed",
              "correction_id" => id
            })

          {:ok, :already_processed, graph}

        Enum.any?(entries, &(&1["correction_id"] == id and &1["stage"] == "refused")) ->
          {:error, :refused, :already_refused}

        true ->
          apply_correction(id, incoming["correction"], graph, data_root)
      end
    end
  end

  @doc """
  The correction audit log: every stage entry, in order, hash
  chain verified. A tampered entry is an error.
  """
  def audit(data_root) do
    path = audit_path(data_root)

    case File.read(path) do
      {:ok, data} ->
        data
        |> String.split("\n", trim: true)
        |> Enum.reduce_while({:ok, [], @genesis}, fn line, {:ok, entries, prev} ->
          with {:ok, %{"prev_sha256" => ^prev, "entry_sha256" => digest} = entry} <-
                 Jason.decode(line),
               true <- digest == digest_of(Map.delete(entry, "entry_sha256")) do
            {:cont, {:ok, entries ++ [entry], digest}}
          else
            _ -> {:halt, {:error, {:invalid_correction_record, path}}}
          end
        end)
        |> case do
          {:ok, entries, _prev} -> {:ok, entries}
          error -> error
        end

      {:error, :enoent} ->
        {:ok, []}

      {:error, reason} ->
        {:error, {:correction_log_read, path, reason}}
    end
  end

  @doc """
  Correction counts, always separated: `%{incoming_pending: n,
  processed: n, refused: n, entries: total}`. Pending incoming
  corrections are not evidence state changed.
  """
  def counts(data_root) do
    case audit(data_root) do
      {:ok, entries} ->
        ids = fn stage ->
          entries
          |> Enum.filter(&(&1["stage"] == stage))
          |> MapSet.new(& &1["correction_id"])
        end

        incoming = ids.("incoming")
        processed = ids.("processed")
        refused = ids.("refused")

        {:ok,
         %{
           incoming_pending:
             incoming
             |> MapSet.difference(processed)
             |> MapSet.difference(refused)
             |> MapSet.size(),
           processed: MapSet.size(processed),
           refused: MapSet.size(refused),
           entries: length(entries)
         }}

      error ->
        error
    end
  end

  defp apply_correction(id, correction, graph, data_root) do
    case validate_and_apply(correction, graph) do
      {:ok, new_graph} ->
        {:ok, %{states: before}} = DecisionEvidenceGraph.propagate(graph)
        {:ok, %{states: after_states}} = DecisionEvidenceGraph.propagate(new_graph)

        affected =
          before
          |> Enum.filter(fn {node, state} -> Map.fetch!(after_states, node) != state end)
          |> Enum.map(&elem(&1, 0))
          |> Enum.sort()

        :ok =
          append(data_root, %{
            "stage" => "processed",
            "correction_id" => id,
            "affected" => affected,
            "before" => encode_states(before),
            "after" => encode_states(after_states)
          })

        {:ok, :processed, new_graph, %{before: before, after: after_states, affected: affected}}

      {:error, reason} ->
        :ok =
          append(data_root, %{
            "stage" => "refused",
            "correction_id" => id,
            "reason" => inspect(reason)
          })

        {:error, :refused, reason}
    end
  end

  defp validate_and_apply(correction, graph) do
    node_id = correction["node"]
    field = correction["field"]
    to = correction["to"]

    with :ok <- check_field(field),
         {:ok, node} <- fetch_node(graph, node_id),
         {:ok, new_graph} <- apply_field(graph, node_id, node, field, to),
         :ok <- check_fibres(graph, new_graph, correction) do
      {:ok, new_graph}
    end
  end

  defp check_field(field) when field in @fields, do: :ok
  defp check_field(field), do: {:error, {:unknown_field, field}}

  defp fetch_node(graph, node_id) do
    case Map.fetch(graph.nodes, node_id) do
      {:ok, node} -> {:ok, node}
      :error -> {:error, {:unknown_node, node_id}}
    end
  end

  defp apply_field(graph, node_id, node, "kind", to) do
    if to in Enum.map(DecisionEvidenceGraph.kinds(), &Atom.to_string/1) do
      put_node(graph, node_id, %{node | kind: String.to_existing_atom(to)})
    else
      {:error, {:unknown_kind, to}}
    end
  end

  defp apply_field(graph, node_id, node, "claim", to) do
    cond do
      to not in Enum.map(DecisionEvidenceGraph.claims(), &Atom.to_string/1) ->
        {:error, {:unknown_claim, to}}

      node.claim == :threshold and to == "any" ->
        {:error, :weakening_claim}

      true ->
        put_node(graph, node_id, %{node | claim: String.to_existing_atom(to)})
    end
  end

  defp apply_field(graph, node_id, node, "grounds", to) when is_list(to) do
    case WithdrawalReason.new(to, Atom.to_string(node.state.scope)) do
      {:ok, element} ->
        put_node(graph, node_id, %{node | state: WithdrawalReason.join(node.state, element)})

      {:error, reason} ->
        {:error, reason}
    end
  end

  defp apply_field(_graph, _node_id, _node, "grounds", to), do: {:error, {:invalid_grounds, to}}

  defp apply_field(graph, node_id, node, "scope", to) do
    case WithdrawalReason.new(MapSet.to_list(node.state.grounds), to) do
      {:ok, element} ->
        if WithdrawalReason.leq?(node.state, WithdrawalReason.join(node.state, element)) and
             scope_rank(to) >= scope_rank(Atom.to_string(node.state.scope)) do
          put_node(graph, node_id, %{node | state: WithdrawalReason.join(node.state, element)})
        else
          {:error, :weakening_scope}
        end

      {:error, reason} ->
        {:error, reason}
    end
  end

  defp apply_field(graph, node_id, _node, "support", to) when is_list(to) do
    if Enum.all?(to, &Map.has_key?(graph.nodes, &1)) do
      kept = Enum.reject(graph.edges, &(&1.from == node_id))

      edges =
        kept ++
          Enum.map(to, fn support ->
            %{from: node_id, to: support, transfer_scope: :row, provenance: "typing-correction"}
          end)

      DecisionEvidenceGraph.new(graph.nodes, edges)
    else
      {:error, {:unknown_support, to}}
    end
  end

  defp apply_field(_graph, _node_id, _node, "support", to), do: {:error, {:invalid_support, to}}

  defp scope_rank(scope),
    do: Enum.find_index(WithdrawalReason.scopes(), &(Atom.to_string(&1) == scope))

  defp put_node(graph, node_id, node) do
    DecisionEvidenceGraph.new(Map.put(graph.nodes, node_id, node), graph.edges)
  end

  # Fibre preservation: witness sets before/after must match,
  # unless the correction declares the exact drop/add delta.
  defp check_fibres(graph, new_graph, correction) do
    before = DecisionEvidenceGraph.witnesses(graph)
    after_witnesses = DecisionEvidenceGraph.witnesses(new_graph)

    dropped =
      before
      |> Enum.flat_map(fn {id, set} ->
        set |> MapSet.difference(Map.fetch!(after_witnesses, id)) |> MapSet.to_list()
      end)
      |> Enum.uniq()
      |> Enum.sort()

    added =
      after_witnesses
      |> Enum.flat_map(fn {id, set} ->
        set |> MapSet.difference(Map.fetch!(before, id)) |> MapSet.to_list()
      end)
      |> Enum.uniq()
      |> Enum.sort()

    declared = correction["fibre_change"] || %{}
    declared_drop = Enum.sort(declared["drop"] || [])
    declared_add = Enum.sort(declared["add"] || [])

    if dropped == declared_drop and added == declared_add do
      :ok
    else
      {:error, {:unrecorded_fibre_change, %{dropped: dropped, added: added}}}
    end
  end

  defp fetch_incoming(entries, id) do
    case Enum.find(entries, &(&1["correction_id"] == id and &1["stage"] == "incoming")) do
      nil -> {:error, :not_found}
      entry -> {:ok, entry}
    end
  end

  defp fetch_string(map, key) do
    case Map.get(map, key) || Map.get(map, Atom.to_string(key)) do
      value when is_binary(value) and value != "" -> {:ok, value}
      _ -> {:error, {:missing, key}}
    end
  end

  # The correction exactly as received, JSON-safe: atom keys and
  # values become strings, sets become sorted lists. Nothing is
  # validated or normalised against the closed sets here.
  defp verbatim(correction) do
    Map.new(correction, fn {key, value} -> {to_string(key), verbatim_value(value)} end)
  end

  defp verbatim_value(value) when is_atom(value), do: Atom.to_string(value)

  defp verbatim_value(%MapSet{} = set),
    do: set |> MapSet.to_list() |> Enum.sort() |> Enum.map(&verbatim_value/1)

  defp verbatim_value(value) when is_list(value), do: Enum.map(value, &verbatim_value/1)

  defp verbatim_value(value) when is_map(value),
    do: Map.new(value, fn {key, v} -> {to_string(key), verbatim_value(v)} end)

  defp verbatim_value(value), do: value

  defp encode_states(states) do
    Map.new(states, fn {id, element} ->
      {id, WithdrawalReason.to_record_fields(element)}
    end)
  end

  defp audit_path(data_root) do
    Path.join([Path.expand(data_root), "corrections", "audit.jsonl"])
  end

  defp append(data_root, entry) do
    with {:ok, entries} <- audit(data_root) do
      prev =
        case List.last(entries) do
          nil -> @genesis
          last -> last["entry_sha256"]
        end

      entry =
        entry
        |> Map.put("prev_sha256", prev)
        |> Map.put("recorded_at", DateTime.to_iso8601(DateTime.utc_now()))

      entry = Map.put(entry, "entry_sha256", digest_of(entry))
      path = audit_path(data_root)

      with :ok <- File.mkdir_p(Path.dirname(path)) do
        File.write(path, canonical_json(entry) <> "\n", [:append, :utf8])
      end
    end
  end

  defp digest_of(entry) do
    :crypto.hash(:sha256, canonical_json(entry)) |> Base.encode16(case: :lower)
  end

  defp canonical_json(value) when is_map(value) do
    inner =
      value
      |> Enum.sort_by(fn {key, _} -> key end)
      |> Enum.map_join(",", fn {key, v} ->
        Jason.encode!(key) <> ":" <> canonical_json(v)
      end)

    "{" <> inner <> "}"
  end

  defp canonical_json(value) when is_list(value) do
    "[" <> Enum.map_join(value, ",", &canonical_json/1) <> "]"
  end

  defp canonical_json(value), do: Jason.encode!(value)
end
