# SPDX-License-Identifier: MPL-2.0

defmodule Hypatia.DispatchManifest do
  @moduledoc """
  Writes dispatch manifests (JSONL files) from routed actions.

  The manifest is the bridge between hypatia's decision layer (Elixir)
  and the execution layer (robot-repo-automaton CLI + fleet fix scripts).

  Each line is a JSON object describing one action to execute:
  - tier: "eliminate" | "substitute" | "control"
  - strategy: "auto_execute" | "review" | "report_only"
  - recipe_id, confidence, fix_script (for eliminate)
  - proven_module (for substitute)
  - pattern_id, category, description, repo, severity
  - facts: the verdict records the step derives from (HYP-01)
  - neural_decision: what the neural step did to the strategy (`from`, `to`) and
    its `cause`, when that step ran

  Facts derive workflows, never the reverse (HYP-01). Every step names the
  fact it was derived from: the pattern it acts on, that pattern's support
  (`observed` with the fleet occurrence count, or `pattern`) and the level
  derived from them (`Hypatia.Verdict.level/2`). A step that can name no
  fact is refused, and so is the whole manifest: `compile/1` returns
  `{:error, {:factless_steps, steps}}` and `write/2` writes nothing, so
  dispatch-runner.sh never sees a step that rests on nothing. A step's
  Bayesian `confidence` is belief and stays in its own field; it is never a
  fact.

  An eliminate step whose recipe has qualified, non-withdrawn outcomes
  carries a second fact (E0-33): the recipe's stage and tier as a
  `:threshold` claim naming that outcome set by its SHA-256 digest
  (`outcome_set_digest`, `Hypatia.OutcomeTracker.outcome_set/2`), never
  by listing its row ids, so the fact stays a fixed size however many
  rows the tier rests on. The fact is not a gate: it never changes a
  step's strategy. Before a fact is emitted, dispatch propagates the
  decision evidence graph over its fibre -- the threshold fact resting
  on every row of the set at recipe transfer scope
  (`recipe_tier_graph/3`) -- and withholds the fact if any witness is
  withdrawn. No fleet module reads the fact yet; a reader maps it to a
  `:threshold` finding (`fact_to_finding/1`) and runs
  `Hypatia.Verdict.Retraction.retract/3` against the current digest
  (`retract_stale_recipe_tier_facts/2`) before executing the step.
  """

  alias Hypatia.DecisionEvidenceGraph
  alias Hypatia.OutcomeTracker
  alias Hypatia.Paths
  alias Hypatia.TriangleRouter
  alias Hypatia.Verdict
  alias Hypatia.Verdict.Retraction
  alias Hypatia.WithdrawalReason

  require Logger

  @verisimdb_path Application.compile_env(:hypatia, :verisimdb_data_path, "data/verisim")
  @fix_scripts_dir Application.compile_env(:hypatia, :fix_scripts_dir, "scripts/fix-scripts")

  @doc """
  Compile routed actions into manifest steps, each naming its facts.

  Returns `{:ok, steps}`, or `{:error, {:factless_steps, steps}}` naming
  every step (its position, tier and pattern id) that could name no
  pattern fact. A `recipe_tier` fact (E0-33) never rescues a step whose
  pattern names no fact: the step derives from the pattern, and the
  recipe fact only names what its tier rests on.

  Options: `:data_root` is the outcome store the recipe-tier facts are
  built from (default `Hypatia.Paths.verisimdb_data/0`);
  `:withdrawn_elements` overrides the withdrawal snapshot the graph
  propagation checks the fact's fibre against (default: read from the
  store), for a caller that already holds one.
  """
  @spec compile(list(), keyword()) ::
          {:ok, [map()]} | {:error, {:factless_steps, [map()]}}
  def compile(routed_actions, opts \\ []) do
    context = recipe_tier_context(routed_actions, opts)

    lines =
      Enum.flat_map(routed_actions, fn action ->
        case action_to_manifest_entry(action, context) do
          nil -> []
          entries when is_list(entries) -> entries
          entry -> [entry]
        end
      end)

    factless =
      lines
      |> Enum.with_index()
      |> Enum.filter(fn {entry, _} ->
        not Enum.any?(entry["facts"], &Map.has_key?(&1, "pattern_id"))
      end)
      |> Enum.map(fn {entry, index} ->
        %{"step" => index, "tier" => entry["tier"], "pattern_id" => entry["pattern_id"]}
      end)

    case factless do
      [] -> {:ok, lines}
      steps -> {:error, {:factless_steps, steps}}
    end
  end

  @doc """
  Write a dispatch manifest from a list of routed actions.

  Returns `{:ok, path, stats}`, or `{:error, {:factless_steps, steps}}`
  without writing anything when a step names no fact (`compile/1`).
  `opts[:dispatch_dir]` overrides the directory (default
  `<verisimdb_data_path>/dispatch`); `:data_root` and
  `:withdrawn_elements` are `compile/2`'s options.
  """
  def write(routed_actions, opts \\ []) do
    case compile(routed_actions, Keyword.take(opts, [:data_root, :withdrawn_elements])) do
      {:ok, lines} ->
        write_lines(
          lines,
          Keyword.get(opts, :dispatch_dir, Path.join(@verisimdb_path, "dispatch"))
        )

      {:error, {:factless_steps, steps}} = refused ->
        Logger.error(
          "Dispatch manifest REFUSED: #{length(steps)} step(s) name no fact " <>
            "(#{inspect(Enum.take(steps, 5))}); nothing written"
        )

        refused
    end
  end

  @doc """
  The `recipe_tier` fact of a manifest step (E0-33), or `nil` when the
  step carries none: a substitute or control step, or an eliminate
  step whose recipe has no qualified, non-withdrawn outcomes.
  """
  @spec recipe_tier_fact(map()) :: map() | nil
  def recipe_tier_fact(step) when is_map(step) do
    step
    |> Map.get("facts", [])
    |> Enum.find(&(Map.get(&1, "kind") == "recipe_tier"))
  end

  @doc """
  The fact-to-token mapping (E0-33): a `recipe_tier` fact as the
  finding `Hypatia.Verdict.Retraction.retract/3` judges.

  The finding's claim is `:threshold` -- the stage and tier are a
  function of the whole cited set -- and its one evidence token
  carries `outcome_set: %{recipe_id, digest}` from the fact, resting
  on the rule `recipe_tier/<recipe_id>`. It cites no row id: the
  digest is the citation, and `retract/3`'s `:digest_of` predicate
  (`Hypatia.OutcomeTracker.outcome_set_digest/2`) decides whether the
  set it names is still the set there is. A fact that is not a
  well-formed `recipe_tier` threshold fact maps to `nil`.
  """
  @spec fact_to_finding(map()) :: map() | nil
  def fact_to_finding(%{
        "kind" => "recipe_tier",
        "claim" => "threshold",
        "recipe_id" => recipe_id,
        "outcome_set_digest" => digest
      })
      when is_binary(recipe_id) and recipe_id != "" and is_binary(digest) and
             digest != "" do
    %{
      id: "recipe_tier:" <> recipe_id,
      claim: :threshold,
      evidence: [
        %{
          rule: "recipe_tier/" <> recipe_id,
          outcome_set: %{recipe_id: recipe_id, digest: digest}
        }
      ]
    }
  end

  def fact_to_finding(_fact), do: nil

  @doc """
  Split manifest steps into those whose `recipe_tier` fact still
  holds and those whose fact is stale (E0-33), as `{kept, stale}`.

  Each fact is judged by the real `Retraction.retract/3`, through
  `fact_to_finding/1`, against the withdrawn outcome rows and the
  current outcome-set digest under `:data_root` (default
  `Hypatia.Paths.verisimdb_data/0`). A step with no `recipe_tier`
  fact is kept untouched; a stale step is returned with
  `"retracted_by"` naming what retracted it
  (`"outcome_set:<recipe_id>"` for a moved digest). A malformed
  `recipe_tier` fact is stale, never kept on trust. This is the check
  a fleet reader runs before executing a step whose tier evidence
  may have been withdrawn since the manifest was written.
  """
  @spec retract_stale_recipe_tier_facts([map()], keyword()) :: {[map()], [map()]}
  def retract_stale_recipe_tier_facts(steps, opts \\ []) when is_list(steps) do
    data_root = Keyword.get(opts, :data_root, Paths.verisimdb_data())

    {findings, malformed} =
      steps
      |> Enum.with_index()
      |> Enum.reduce({[], MapSet.new()}, fn {step, index}, {findings, malformed} ->
        case recipe_tier_fact(step) do
          nil ->
            {findings, malformed}

          fact ->
            case fact_to_finding(fact) do
              nil ->
                {findings, MapSet.put(malformed, index)}

              finding ->
                {[Map.put(finding, :id, "recipe_tier_step:#{index}") | findings], malformed}
            end
        end
      end)

    retracted_assumptions =
      case OutcomeTracker.withdrawn_ids(data_root) do
        {:ok, ids} -> MapSet.new(ids, &{:outcome, &1})
        # The digest predicate below already fails closed on an
        # unreadable store (no row is credited, so every cited set
        # has moved); naming no assumption here hides nothing.
        {:error, _reason} -> MapSet.new()
      end

    {_kept, retracted} =
      Retraction.retract(findings, retracted_assumptions, %{
        digest_of: &OutcomeTracker.outcome_set_digest(&1, data_root)
      })

    stale_by =
      Map.new(retracted, fn finding ->
        {"recipe_tier_step:" <> index, by} = {finding.id, finding.retracted_by}
        {String.to_integer(index), by}
      end)

    steps
    |> Enum.with_index()
    |> Enum.reduce({[], []}, fn {step, index}, {kept, stale} ->
      cond do
        MapSet.member?(malformed, index) ->
          {kept, stale ++ [Map.put(step, "retracted_by", ["recipe_tier:malformed_fact"])]}

        Map.has_key?(stale_by, index) ->
          {kept, stale ++ [Map.put(step, "retracted_by", Map.fetch!(stale_by, index))]}

        true ->
          {kept ++ [step], stale}
      end
    end)
  end

  @doc """
  The decision evidence graph of a recipe-tier fact (E0-33): the
  `:threshold` fact node `recipe_tier:<recipe_id>` resting on every
  outcome row of its fibre, each edge transferring at `:recipe`
  scope, with each row's withdrawal element as its state.

  The fibre is the whole qualified set the digest names, witnesses
  included: withdrawing any one row propagates its grounds to the
  fact at recipe scope and the threshold claim falls, which is what
  `compile/2` checks before emitting the fact. Typing corrections
  over this graph keep their incoming/processed lifecycle
  (`Hypatia.TypingCorrection`): an incoming correction changes
  nothing here until it is processed, and processing must preserve
  the fibre witness set.
  """
  @spec recipe_tier_graph(String.t(), [String.t()], map()) ::
          {:ok, DecisionEvidenceGraph.t()} | {:error, term()}
  def recipe_tier_graph(recipe_id, row_ids, withdrawn_elements)
      when is_binary(recipe_id) and is_list(row_ids) and is_map(withdrawn_elements) do
    fact_id = "recipe_tier:" <> recipe_id

    if fact_id in row_ids do
      {:error, {:row_id_collides_with_fact, fact_id}}
    else
      nodes =
        row_ids
        |> Enum.uniq()
        |> Map.new(fn row_id ->
          {row_id,
           %{
             kind: :outcome_row,
             state: Map.get(withdrawn_elements, row_id, WithdrawalReason.bottom())
           }}
        end)
        |> Map.put(fact_id, %{kind: :finding, claim: :threshold})

      edges =
        row_ids
        |> Enum.uniq()
        |> Enum.map(fn row_id ->
          %{
            from: fact_id,
            to: row_id,
            transfer_scope: :recipe,
            provenance: ["e0-33:outcome_set"]
          }
        end)

      DecisionEvidenceGraph.new(nodes, edges)
    end
  end

  defp write_lines(lines, dispatch_dir) do
    File.mkdir_p!(dispatch_dir)

    manifest_path = Path.join(dispatch_dir, "pending.jsonl")

    # Also add to the archive of the day. It is the record of every decision, so a
    # later run on the same day must not replace what an earlier one decided.
    archive_name = "dispatch-#{Date.utc_today() |> Date.to_iso8601()}.jsonl"
    archive_path = Path.join(dispatch_dir, archive_name)

    content =
      Enum.map_join(lines, "\n", fn entry ->
        {:ok, json} = Jason.encode(entry)
        json
      end)

    # Add trailing newline if content is not empty
    content = if content != "", do: content <> "\n", else: ""

    File.write!(manifest_path, content)
    File.write!(archive_path, content, [:append])

    stats = %{
      total: length(lines),
      auto_execute: Enum.count(lines, &(&1["strategy"] == "auto_execute")),
      review: Enum.count(lines, &(&1["strategy"] == "review")),
      report_only: Enum.count(lines, &(&1["strategy"] == "report_only")),
      by_tier: %{
        eliminate: Enum.count(lines, &(&1["tier"] == "eliminate")),
        substitute: Enum.count(lines, &(&1["tier"] == "substitute")),
        control: Enum.count(lines, &(&1["tier"] == "control"))
      }
    }

    Logger.info(
      "Dispatch manifest written: #{stats.total} actions " <>
        "(#{stats.auto_execute} auto, #{stats.review} review, #{stats.report_only} report) " <>
        "to #{manifest_path}"
    )

    {:ok, manifest_path, stats}
  end

  @doc """
  The dispatch strategy of a routed action, as its manifest step names it:
  `"auto_execute"`, `"review"` or `"report_only"`.
  """
  @spec strategy(tuple()) :: String.t()
  def strategy({:eliminate, recipe, pattern}) do
    # Capped actions (owner ruling R1, and the licence cap on the recipe or
    # the finding) are report_only whatever their confidence.
    recipe |> TriangleRouter.action_strategy(pattern) |> Atom.to_string()
  end

  def strategy({:substitute, recipe, pattern}),
    do: if(TriangleRouter.ownership_cap(recipe, pattern), do: "report_only", else: "review")

  def strategy({:control, _pattern}), do: "report_only"

  # --- Private ---

  # What the neural step did to the strategy, when it ran (PatternAnalyzer).
  defp with_neural_decision(entry, %{"neural_decision" => %{} = record}),
    do: Map.put(entry, "neural_decision", record)

  defp with_neural_decision(entry, _pattern), do: entry

  # What the outcome head read around the finding before the fix. The runner hands
  # it back with the outcome, because the fix changes the file.
  defp with_code_context(entry, %{"code_context" => %{} = context}),
    do: Map.put(entry, "code_context", context)

  defp with_code_context(entry, _pattern), do: entry

  defp action_to_manifest_entry({:eliminate, recipe, pattern} = action, context) do
    confidence = Map.get(recipe, "confidence", 0.0)
    # Capped actions (owner ruling R1, and the licence cap on the recipe or
    # the finding) are report_only whatever their confidence.
    cap = TriangleRouter.ownership_cap(recipe, pattern)
    repo = get_repo(pattern)

    %{
      "tier" => "eliminate",
      "strategy" => strategy(action),
      "pattern_id" => Map.get(pattern, "id", "unknown"),
      "match_kind" => Map.get(pattern, "match_kind"),
      "category" => Map.get(pattern, "category", "unknown"),
      "description" => Map.get(pattern, "description", ""),
      "severity" => Map.get(pattern, "severity", "Medium"),
      "repo" => repo,
      "program_path" => resolve_program_path(pattern, repo),
      "recipe_id" => Map.get(recipe, "id"),
      "confidence" => confidence,
      "auto_fixable" => cap == nil and Map.get(recipe, "auto_fixable", false),
      "ownership_cap" => cap && Atom.to_string(cap),
      "fix_script" => resolve_fix_script(Map.get(recipe, "fix_script")),
      "action" => Map.get(recipe, "action", "unknown"),
      "match" => Map.get(recipe, "match"),
      "replacement" => Map.get(recipe, "replacement"),
      "proven_module" => Map.get(recipe, "proven_module"),
      "facts" => facts_for(pattern) ++ recipe_tier_facts(recipe, context),
      "timestamp" => DateTime.utc_now() |> DateTime.to_iso8601()
    }
    |> with_code_context(pattern)
    |> with_neural_decision(pattern)
  end

  defp action_to_manifest_entry({:substitute, recipe, pattern} = action, _context) do
    confidence = Map.get(recipe, "confidence", 0.0)
    repo = get_repo(pattern)

    %{
      "tier" => "substitute",
      "strategy" => strategy(action),
      "ownership_cap" => cap_name(recipe, pattern),
      "pattern_id" => Map.get(pattern, "id", "unknown"),
      "match_kind" => Map.get(pattern, "match_kind"),
      "category" => Map.get(pattern, "category", "unknown"),
      "description" => Map.get(pattern, "description", ""),
      "severity" => Map.get(pattern, "severity", "Medium"),
      "repo" => repo,
      "program_path" => resolve_program_path(pattern, repo),
      "recipe_id" => Map.get(recipe, "id"),
      "confidence" => confidence,
      "auto_fixable" => false,
      "proven_module" => Map.get(recipe, "proven_module"),
      "proven_modules" => Map.get(recipe, "proven_modules", []),
      "formally_proven" => Map.get(recipe, "formally_proven", false),
      "facts" => facts_for(pattern),
      "timestamp" => DateTime.utc_now() |> DateTime.to_iso8601()
    }
    |> with_code_context(pattern)
    |> with_neural_decision(pattern)
  end

  defp action_to_manifest_entry({:control, finding}, _context) do
    repo = get_repo(finding)

    %{
      "tier" => "control",
      "strategy" => "report_only",
      "pattern_id" => Map.get(finding, "id", "unknown"),
      "category" => Map.get(finding, "category", "unknown"),
      "description" => Map.get(finding, "description", ""),
      "severity" => Map.get(finding, "severity", "Medium"),
      "repo" => repo,
      "program_path" => resolve_program_path(finding, repo),
      "recipe_id" => nil,
      "confidence" => 0.0,
      "auto_fixable" => false,
      "facts" => facts_for(finding),
      "timestamp" => DateTime.utc_now() |> DateTime.to_iso8601()
    }
    |> with_neural_decision(finding)
  end

  defp action_to_manifest_entry(_, _context), do: nil

  # The verdict a step derives from. A registry pattern is evidence that a
  # pattern matched, `occurrences` times across the fleet: `observed` support
  # at level epi. Without a pattern id there is nothing to name, and the step
  # is factless (compile/1 refuses the manifest).
  defp cap_name(recipe, pattern) do
    case TriangleRouter.ownership_cap(recipe, pattern) do
      nil -> nil
      cap -> Atom.to_string(cap)
    end
  end

  # The recipe-tier context of one compile: each eliminate recipe's
  # outcome set, read once however many steps name the recipe, and
  # the withdrawal snapshot their fibres are propagated against.
  defp recipe_tier_context(routed_actions, opts) do
    data_root = Keyword.get(opts, :data_root, Paths.verisimdb_data())

    outcome_sets =
      routed_actions
      |> Enum.flat_map(fn
        {:eliminate, recipe, _pattern} ->
          case Map.get(recipe, "id") do
            id when is_binary(id) and id != "" -> [id]
            _ -> []
          end

        _action ->
          []
      end)
      |> Enum.uniq()
      |> Map.new(&{&1, OutcomeTracker.outcome_set(&1, data_root)})

    withdrawn_elements =
      cond do
        Keyword.has_key?(opts, :withdrawn_elements) ->
          Keyword.get(opts, :withdrawn_elements)

        Enum.any?(outcome_sets, fn {_id, set} -> set.count > 0 end) ->
          case OutcomeTracker.withdrawn_elements(data_root) do
            {:ok, elements} -> elements
            {:error, _reason} -> :unreadable
          end

        true ->
          %{}
      end

    %{outcome_sets: outcome_sets, withdrawn_elements: withdrawn_elements}
  end

  # The second fact of an eliminate step (E0-33), or none: no
  # qualified outcomes, no fact; a fibre the propagation shows
  # withdrawn, no fact. Withholding the fact never changes the
  # step's strategy -- the fact names evidence, it is not a gate.
  defp recipe_tier_facts(recipe, context) do
    with id when is_binary(id) and id != "" <- Map.get(recipe, "id"),
         %{count: count} = set when count > 0 <- Map.get(context.outcome_sets, id),
         true <- recipe_tier_survives?(set, context.withdrawn_elements) do
      [
        %{
          "kind" => "recipe_tier",
          "claim" => "threshold",
          "recipe_id" => id,
          "stage" => Atom.to_string(set.stage),
          "tier" => Atom.to_string(set.tier),
          "count" => set.count,
          "outcome_set_digest" => set.digest
        }
      ]
    else
      _ -> []
    end
  end

  # Dispatch is the caller E0-07 left missing: propagate the decision
  # evidence graph over the fact's fibre and emit the fact only while
  # its threshold claim survives. An unreadable withdrawal store, a
  # graph that will not build, or a propagation that will not settle
  # withholds the fact (fail closed for the fact, not the manifest).
  defp recipe_tier_survives?(_set, :unreadable) do
    Logger.warning("Dispatch manifest: withdrawal store unreadable; recipe_tier fact withheld")

    false
  end

  defp recipe_tier_survives?(set, withdrawn_elements) do
    fact_id = "recipe_tier:" <> set.recipe_id

    with {:ok, graph} <-
           recipe_tier_graph(set.recipe_id, set.row_ids, withdrawn_elements),
         {:ok, %{states: states}} <- DecisionEvidenceGraph.propagate(graph) do
      survives = DecisionEvidenceGraph.survives?(graph, states, fact_id)

      unless survives do
        Logger.warning(
          "Dispatch manifest: recipe_tier fact for #{set.recipe_id} withheld; " <>
            "its outcome fibre is withdrawn at recipe scope"
        )
      end

      survives
    else
      {:error, reason} ->
        Logger.warning(
          "Dispatch manifest: recipe_tier propagation for #{set.recipe_id} " <>
            "failed (#{inspect(reason)}); fact withheld"
        )

        false
    end
  end

  defp facts_for(source) do
    case Map.get(source, "id") do
      id when is_binary(id) and id not in ["", "unknown"] ->
        {support, observations} =
          case Map.get(source, "occurrences") do
            n when is_integer(n) and n > 0 -> {%{kind: "observed", observations: n}, n}
            _ -> {%{kind: "pattern"}, 1}
          end

        evidence = [
          %{
            rule: "pattern_registry/#{id}",
            rule_version: Verdict.rule_version(),
            observations: observations
          }
        ]

        [
          %{
            "pattern_id" => id,
            "support" => Map.new(support, fn {k, v} -> {Atom.to_string(k), v} end),
            "evidence" =>
              Enum.map(evidence, &Map.new(&1, fn {k, v} -> {Atom.to_string(k), v} end)),
            "level" => Verdict.level(support, evidence)
          }
        ]

      _ ->
        []
    end
  end

  defp get_repo(pattern_or_finding) do
    Map.get(pattern_or_finding, "routed_repo") ||
      case Map.get(pattern_or_finding, "repos_affected_list", []) do
        [r | _] -> r
        _ -> "unknown"
      end
  end

  defp resolve_program_path(pattern_or_finding, repo) do
    # Try repo_paths map first (from PatternRegistry), fall back to repo-paths.json, then standard
    path =
      case Map.get(pattern_or_finding, "repo_paths", %{}) do
        paths when is_map(paths) and map_size(paths) > 0 ->
          Map.get(paths, repo)

        _ ->
          nil
      end

    cond do
      is_binary(path) and path != "" and path != "." -> path
      true -> resolve_from_index(repo)
    end
  end

  @doc false
  defp resolve_fix_script(nil), do: nil
  defp resolve_fix_script(""), do: nil

  defp resolve_fix_script(script_name) do
    # Resolve bare script names (e.g. "fix-unpinned-actions.sh") to full paths
    # under the fix-scripts directory. Already-absolute paths pass through.
    cond do
      String.starts_with?(script_name, "/") ->
        script_name

      true ->
        full_path = Path.join(@fix_scripts_dir, script_name)

        if File.exists?(full_path) do
          Path.expand(full_path)
        else
          Logger.warning("Fix script not found: #{full_path} -- passing through raw name")
          script_name
        end
    end
  end

  @repo_paths_file Path.join(@verisimdb_path, "repo-paths.json")

  defp resolve_from_index(repo) do
    repos_dir = System.get_env("HYPATIA_REPOS_DIR", File.cwd!())
    default_path = Path.join(repos_dir, repo)

    case File.read(@repo_paths_file) do
      {:ok, content} ->
        case Jason.decode(content) do
          {:ok, map} -> Map.get(map, repo, default_path)
          _ -> default_path
        end

      _ ->
        default_path
    end
  end
end
