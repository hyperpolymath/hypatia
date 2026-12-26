# SPDX-License-Identifier: MPL-2.0

defmodule Hypatia.PatternAnalyzer do
  @moduledoc """
  Analyzes scan results from verisim, detects patterns, routes through
  the safety triangle, and dispatches to the gitbot-fleet.

  Pipeline:
  1. Fetch scans from verisim-data
  2. Sync pattern registry (deduplicate findings into canonical patterns)
  3. For each pattern+repo, route through safety triangle
  4. Dispatch routed actions to fleet bots
  5. Write dispatch manifest (JSONL for execution layer)
  6. Return summary
  """

  alias Hypatia.VerisimConnector
  alias Hypatia.PatternRegistry
  alias Hypatia.RecipeMatcher
  alias Hypatia.TriangleRouter
  alias Hypatia.FleetDispatcher
  alias Hypatia.DispatchManifest
  alias Hypatia.HistoricalTrends
  alias Hypatia.Neural.Coordinator, as: NeuralCoordinator
  alias Hypatia.Neural.DispatchGuard
  alias Hypatia.Neural.FixOutcome
  alias Hypatia.ScorecardIngestor
  alias Hypatia.FleetEnrolmentIngestor

  require Logger

  @doc """
  Run the full analysis pipeline: scan → patterns → triangle → dispatch.
  """
  def analyze_all_scans do
    scans = VerisimConnector.fetch_all_scans()
    Logger.info("Loaded #{length(scans)} scan results")

    # Step 0: Record scan snapshot to scan-history. Append-only; no failure
    # here should block the pipeline — the rest of the run is still useful
    # even if history write is skipped.
    case HistoricalTrends.record_scan_snapshot(scans) do
      {:ok, scan_id, _} -> Logger.info("Recorded scan snapshot #{scan_id}")
      other -> Logger.warning("Scan snapshot not recorded: #{inspect(other)}")
    end

    # Step 1: Sync pattern registry from scan data
    {:ok, registry} = PatternRegistry.sync_from_scans(scans)
    patterns = Map.get(registry, "patterns", %{}) |> Map.values()
    Logger.info("Pattern registry: #{length(patterns)} canonical patterns")

    # Step 2: Build repo→language map from scans
    repo_languages = build_language_map(scans)

    # Step 2b: Run Scorecard local checks against scanned repos.
    # Ingests OpenSSF's 20 well-documented checks directly rather than
    # rediscovering them from first principles.
    scorecard_patterns = run_scorecard_checks(scans)
    patterns = patterns ++ scorecard_patterns

    Logger.info(
      "Scorecard: #{length(scorecard_patterns)} repo-level findings added (#{length(patterns)} total)"
    )

    # Step 2c: Repos that render the verdict grid without a gitbot-fleet
    # enrolment manifest (gitbot-fleet docs/REPORT-BACK.adoc section 6).
    enrolment_patterns = run_fleet_enrolment_checks(scans)
    patterns = patterns ++ enrolment_patterns

    # Step 3: Route each pattern+repo through the safety triangle.
    # Tag each pattern with its routed_repo so manifest entries name one repo.
    route = router(scans, repo_languages)

    routed =
      Enum.flat_map(patterns, fn pattern ->
        pattern |> Map.get("repos_affected_list", []) |> Enum.flat_map(&route.(pattern, &1))
      end)

    # Step 4: Enhance dispatch decisions with neural intelligence.
    # The coordinator provides novelty detection, trust-weighted routing,
    # and confidence from locally trained components with valid outputs.
    routed = enhance_with_neural(routed)

    # Steps 5-6: Dispatch routed actions to the fleet and write the dispatch
    # manifest (JSONL -- executable by dispatch-runner.sh). Both happen only
    # when every step names its fact (HYP-01): a refused manifest dispatches
    # nothing.
    {manifest_path, manifest_stats} = dispatch_and_write(routed)

    Logger.info(
      "Manifest: #{manifest_stats.auto_execute} auto, #{manifest_stats.review} review, " <>
        "#{manifest_stats.report_only} report → #{manifest_path}"
    )

    # Step 7: Generate and return summary
    summary = generate_summary(routed, scans) |> Map.put(:manifest_path, manifest_path)
    Logger.info("Pipeline complete: #{summary.total_actions} actions dispatched")

    {:ok, summary}
  end

  @doc """
  Run the analysis pipeline in configurable batches.

  Options:
    - `:batch_size` -- number of repos to process per batch (default: 50)
    - `:max_concurrency` -- parallel workers per batch (default: 4)
    - `:on_batch_complete` -- callback `fn batch_num, batch_result -> :ok` (optional)
    - `:repos` -- specific repo list to process (default: all from scans)

  Returns `{:ok, %{batches: N, total_actions: N, summary: ...}}`.
  """
  def analyze_batch(opts \\ []) do
    batch_size = Keyword.get(opts, :batch_size, 50)
    max_concurrency = Keyword.get(opts, :max_concurrency, 4)
    on_complete = Keyword.get(opts, :on_batch_complete, fn _n, _r -> :ok end)
    repo_filter = Keyword.get(opts, :repos, nil)

    scans = VerisimConnector.fetch_all_scans()
    Logger.info("[Batch] Loaded #{length(scans)} scan results")

    # Filter repos if specified
    scans =
      if repo_filter do
        Enum.filter(scans, fn s -> Map.get(s, :repo, "") in repo_filter end)
      else
        scans
      end

    # Build shared state
    {:ok, registry} = PatternRegistry.sync_from_scans(scans)
    patterns = Map.get(registry, "patterns", %{}) |> Map.values()
    repo_languages = build_language_map(scans)
    scorecard_patterns = run_scorecard_checks(scans)
    all_patterns = patterns ++ scorecard_patterns ++ run_fleet_enrolment_checks(scans)

    route = router(scans, repo_languages)

    # Chunk repos and process in batches
    all_repos =
      all_patterns
      |> Enum.flat_map(fn p -> Map.get(p, "repos_affected_list", []) end)
      |> Enum.uniq()

    batches = Enum.chunk_every(all_repos, batch_size)

    Logger.info(
      "[Batch] Processing #{length(all_repos)} repos in #{length(batches)} batches (size=#{batch_size}, workers=#{max_concurrency})"
    )

    all_routed =
      batches
      |> Enum.with_index(1)
      |> Enum.flat_map(fn {batch_repos, batch_num} ->
        Logger.info(
          "[Batch #{batch_num}/#{length(batches)}] Processing #{length(batch_repos)} repos"
        )

        # Filter patterns to those affecting this batch's repos
        batch_patterns =
          Enum.filter(all_patterns, fn p ->
            repos = Map.get(p, "repos_affected_list", [])
            Enum.any?(repos, &(&1 in batch_repos))
          end)

        # Process repos in parallel within the batch
        routed =
          batch_patterns
          |> Task.async_stream(
            fn pattern ->
              repos =
                Map.get(pattern, "repos_affected_list", [])
                |> Enum.filter(&(&1 in batch_repos))

              Enum.flat_map(repos, &route.(pattern, &1))
            end,
            max_concurrency: max_concurrency,
            timeout: 30_000,
            on_timeout: :kill_task
          )
          |> Enum.flat_map(fn
            {:ok, results} -> results
            {:exit, _reason} -> []
          end)

        on_complete.(batch_num, %{repo_count: length(batch_repos), actions: length(routed)})
        routed
      end)

    # Neural enhancement + dispatch
    all_routed = enhance_with_neural(all_routed)
    {manifest_path, manifest_stats} = dispatch_and_write(all_routed)

    summary =
      generate_summary(all_routed, scans)
      |> Map.merge(%{
        manifest_path: manifest_path,
        batches: length(batches),
        batch_size: batch_size,
        manifest_stats: manifest_stats
      })

    Logger.info("[Batch] Complete: #{length(batches)} batches, #{summary.total_actions} actions")
    {:ok, summary}
  end

  @doc """
  Generate a summary of the analysis pipeline results.
  """
  def generate_summary(routed_actions, scans) do
    eliminate_count =
      Enum.count(routed_actions, fn
        {:eliminate, _, _} -> true
        _ -> false
      end)

    substitute_count =
      Enum.count(routed_actions, fn
        {:substitute, _, _} -> true
        _ -> false
      end)

    control_count =
      Enum.count(routed_actions, fn
        {:control, _} -> true
        _ -> false
      end)

    total_weak_points =
      scans
      |> Enum.map(fn scan ->
        Map.get(scan.scan, "weak_points", []) |> length()
      end)
      |> Enum.sum()

    auto_execute =
      Enum.count(routed_actions, fn
        {:eliminate, recipe, _} ->
          Map.get(recipe, "confidence", 0) >= 0.95

        _ ->
          false
      end)

    %{
      total_repos: length(scans),
      total_weak_points: total_weak_points,
      total_actions: length(routed_actions),
      triangle_breakdown: %{
        eliminate: eliminate_count,
        substitute: substitute_count,
        control: control_count
      },
      auto_executable: auto_execute,
      review_required: eliminate_count + substitute_count - auto_execute
    }
  end

  @doc """
  Process findings through the fleet dispatcher (legacy compatibility).
  """
  def process_findings(findings) do
    Enum.each(findings, fn finding ->
      case FleetDispatcher.dispatch_finding(finding) do
        {:ok, _} -> :ok
        {:error, reason} -> Logger.error("Dispatch failed: #{inspect(reason)}")
      end
    end)
  end

  # --- Private ---

  # Enhance routed actions with neural intelligence. Consults the Neural.Coordinator
  # for each finding to get novelty detection, trust-weighted bot preferences, and
  # confidence from locally trained MoE/RBF/LSM/ESN components. Readiness here
  # describes local model bookkeeping, not corpus or deployment qualification.
  #
  # Novel findings are demoted to :control (report_only) regardless of recipe confidence.
  # For non-novel findings, the neural aggregated confidence can override the recipe's
  # static confidence when the neural prediction is lower (conservative adjustment).
  @doc false
  # Public so that the K2 replay (`Hypatia.Replay.Evaluate`) runs this function
  # and not a copy of it.
  def enhance_with_neural(routed_actions, server \\ NeuralCoordinator) do
    # One action may stand for several files, and its script changes all of them.
    # So each file is judged, and the most restrictive decision stands.
    Enum.map(routed_actions, fn action ->
      action
      |> per_finding()
      |> Enum.map(&enhance_one(&1, server))
      |> Enum.min_by(&restriction/1)
    end)
  end

  defp per_finding(action) do
    case Map.pop(extract_pattern(action), "finding_descriptions") do
      {nil, _} ->
        [action]

      {descriptions, pattern} ->
        Enum.map(descriptions, fn description ->
          replace_pattern(action, Map.put(pattern, "description", description))
        end)
    end
  end

  defp replace_pattern({:control, _}, pattern), do: {:control, pattern}
  defp replace_pattern({tier, recipe, _}, pattern), do: {tier, recipe, pattern}

  # Lower is more restrictive.
  defp restriction(action) do
    rank = %{"report_only" => 0, "review" => 1, "auto_execute" => 2}

    case action do
      {:control, _} -> {0, 0, 0.0}
      {_, recipe, _} -> {rank[DispatchManifest.strategy(action)], 1, recipe["confidence"] || 0.0}
    end
  end

  defp enhance_one(action, server) do
    action = with_code_context(action)
    pattern = DispatchGuard.recommendation_context(action)
    recommendation = neural_recommendation(pattern, server)

    enhanced =
      case recommendation do
        {:ok, rec} ->
          apply_neural_recommendation(action, rec)

        :unavailable ->
          # Missing neural checks must not leave auto-execution eligible.
          apply_neural_recommendation(action, :unavailable)
      end

    record_neural_decision(enhanced, action, recommendation)
  end

  @max_context_bytes 1_000_000

  # The outcome head reads what surrounds the thing that a finding names. The
  # scanned tree is on this machine when the finding is routed, so it is read
  # here, once. No tree, or no such file in it, is no context: the head has an
  # input for that. A context that is already there is kept.
  defp with_code_context(action) do
    pattern = extract_pattern(action)

    if Map.has_key?(pattern, "code_context"),
      do: action,
      else: put_pattern(action, "code_context", read_code_context(pattern))
  end

  defp read_code_context(pattern) do
    root = get_in(pattern, ["repo_paths", Map.get(pattern, "routed_repo")])
    file = FixOutcome.file(pattern)

    # The name comes from a scan, so it must stay inside the scanned tree.
    with true <- is_binary(root) and Path.type(root) == :absolute and file != "",
         {:ok, safe} <- Path.safe_relative(file, root),
         path = Path.join(root, safe),
         {:ok, %File.Stat{type: :regular, size: size}} when size <= @max_context_bytes <-
           File.stat(path),
         {:ok, text} <- File.read(path),
         true <- String.valid?(text) do
      FixOutcome.code_context(text, Map.get(pattern, "description"))
    else
      _ -> nil
    end
  end

  # Record what this step did to the dispatch strategy, and on what ground, so
  # that "the network changed a decision" is a count of records and not a claim.
  # `cause` separates what a network said from the symbolic gates that sit in the
  # same recommendation. DispatchManifest writes the record into the step.
  defp record_neural_decision(enhanced, action, recommendation) do
    from = DispatchManifest.strategy(action)

    record = %{
      "from" => from,
      "to" => DispatchManifest.strategy(enhanced),
      "cause" => neural_cause(recommendation, from)
    }

    record =
      case recommendation do
        {:ok, %{confidence: confidence}} when is_number(confidence) ->
          Map.put(record, "confidence", confidence)

        _ ->
          record
      end

    put_pattern(enhanced, "neural_decision", record)
  end

  defp neural_cause(:unavailable, _from), do: "coordinator_unavailable"

  defp neural_cause({:ok, rec}, from) do
    outcome_trained =
      get_in(rec, [Access.key(:confidence_readiness, %{}), Access.key(:confidence_source)]) ==
        :fix_outcome

    cond do
      not outcome_trained -> "no_outcome_trained_network"
      Map.get(rec, :is_novel) == true -> "fix_outcome_novel"
      Map.get(rec, :raw_strategy) == :report_only -> "fix_outcome_probability"
      Map.get(rec, :annealing_clamped) == true -> "outcome_maturity_gate"
      from != "auto_execute" -> "none"
      Map.get(rec, :raw_strategy) == :review -> "fix_outcome_probability"
      Map.get(rec, :advisory_clamped) == true -> "review_ceiling"
      true -> "none"
    end
  end

  defp put_pattern({tier, recipe, pattern}, key, value),
    do: {tier, recipe, Map.put(pattern, key, value)}

  defp put_pattern({:control, pattern}, key, value), do: {:control, Map.put(pattern, key, value)}

  # Get a dispatch recommendation from the neural coordinator.
  # Returns {:ok, recommendation} or :unavailable if the coordinator is down.
  defp neural_recommendation(pattern, server) do
    try do
      case NeuralCoordinator.dispatch_recommendation(pattern, server) do
        %{} = rec -> {:ok, rec}
        _ -> :unavailable
      end
    catch
      :exit, _ -> :unavailable
    end
  end

  @doc false
  # The production composition is also a pure regression-test seam. Check
  # local readiness before DispatchGuard so legacy auto-shaped replies cannot
  # preserve automatic eligibility, and the original confidence is audited once.
  # The only implemented readiness contract is advisory. A complete local
  # contract also cannot authorise automatic execution without a separately
  # reviewed capability-promotion contract; no reply flag bypasses this ceiling.
  def apply_neural_recommendation(action, rec) when is_map(rec) do
    ready = NeuralCoordinator.confidence_ready?(Map.get(rec, :confidence_readiness))

    guarded_rec =
      cond do
        Map.get(rec, :is_novel) == true -> rec
        Map.get(rec, :strategy) == :report_only -> rec
        Map.get(rec, :strategy) == :auto_execute -> Map.put(rec, :strategy, :review)
        not ready -> Map.put(rec, :strategy, :review)
        true -> rec
      end

    action
    |> DispatchGuard.enforce(guarded_rec)
    |> apply_neural_adjustment(rec, ready)
    |> record_neural_readiness(rec, ready)
  end

  def apply_neural_recommendation(action, _unavailable),
    do: DispatchGuard.enforce(action, :unavailable)

  # Apply the confidence adjustment after the dispatch/readiness ceilings.
  # - Novel findings: demote to :control (human review required)
  # - Non-novel: only ready local predictions can lower recipe confidence.
  defp apply_neural_adjustment(action, %{is_novel: true} = _rec, _ready) do
    # Novel finding -- force to control tier for human review
    pattern = extract_pattern(action)

    Logger.info(
      "Neural: novel finding detected for #{Map.get(pattern, "id", "?")}, demoting to control"
    )

    {:control, Map.put(pattern, "neural_novel", true)}
  end

  defp apply_neural_adjustment(
         {:eliminate, recipe, pattern},
         %{confidence: neural_conf} = rec,
         ready
       )
       when is_number(neural_conf) and neural_conf >= 0.0 and neural_conf <= 1.0 do
    recipe_conf = Map.get(recipe, "confidence", 0.0)
    prior_conf = Map.get(recipe, "neural_prior_confidence", recipe_conf)

    # A score's magnitude does not establish training. This remains demote-only.
    effective_conf = if ready, do: min(recipe_conf, neural_conf), else: recipe_conf

    updated_recipe =
      recipe
      |> Map.put("confidence", effective_conf)
      |> Map.put("neural_prior_confidence", prior_conf)
      |> Map.put("neural_confidence", neural_conf)
      |> Map.put("preferred_bots", Map.get(rec, :preferred_bots, []))

    {:eliminate, updated_recipe, pattern}
  end

  defp apply_neural_adjustment(
         {:substitute, recipe, pattern},
         %{confidence: neural_conf} = rec,
         _ready
       ) do
    updated_recipe =
      recipe
      |> Map.put("neural_confidence", neural_conf)
      |> Map.put("preferred_bots", Map.get(rec, :preferred_bots, []))

    {:substitute, updated_recipe, pattern}
  end

  defp apply_neural_adjustment(action, _rec, _ready), do: action

  defp record_neural_readiness({tier, recipe, pattern}, rec, ready)
       when tier in [:eliminate, :substitute] do
    {tier, readiness_audit(recipe, rec, ready), pattern}
  end

  defp record_neural_readiness({:control, pattern}, rec, ready),
    do: {:control, readiness_audit(pattern, rec, ready)}

  defp readiness_audit(record, rec, ready) do
    record
    |> Map.put("neural_confidence_ready", ready)
    |> Map.put("neural_confidence_readiness", Map.get(rec, :confidence_readiness))
  end

  defp extract_pattern({:eliminate, _recipe, pattern}), do: pattern
  defp extract_pattern({:substitute, _recipe, pattern}), do: pattern
  defp extract_pattern({:control, pattern}), do: pattern

  @doc false
  # A function that routes one pattern for one repository, on the files that the
  # scan found there.
  def router(scans, repo_languages) do
    descriptions = PatternRegistry.descriptions_by_repo(scans)
    scoped = RecipeMatcher.file_scoped_recipes()

    fn pattern, repo ->
      TriangleRouter.route_findings(
        Map.put(pattern, "routed_repo", repo),
        repo,
        Map.get(repo_languages, repo, "unknown"),
        Map.get(descriptions, {pattern["id"], repo}),
        scoped
      )
    end
  end

  defp build_language_map(scans) do
    Enum.reduce(scans, %{}, fn scan, acc ->
      language = Map.get(scan.scan, "language", "unknown")
      Map.put(acc, scan.repo, language)
    end)
  end

  # Run Scorecard local checks against all repos that have scan data.
  # Resolves repo paths from scan program_path or falls back to standard locations.
  defp run_scorecard_checks(scans) do
    repo_paths = scanned_repo_paths(scans)

    {patterns, stats} = ScorecardIngestor.batch_local_scan(repo_paths)

    Logger.info(
      "Scorecard local scan: #{stats.total_repos} repos, " <>
        "#{stats.total_findings} findings -- #{inspect(stats.by_check)}"
    )

    patterns
  end

  # The MissingFleetEnrolment check over the same repo paths.
  defp run_fleet_enrolment_checks(scans) do
    {patterns, stats} = FleetEnrolmentIngestor.batch_local_scan(scanned_repo_paths(scans))

    Logger.info(
      "Fleet enrolment: #{stats.total_findings} of #{stats.total_repos} repos render the grid without a manifest"
    )

    patterns
  end

  # Repo paths for repo-level checks, resolved from each scan's program_path
  # or HYPATIA_REPOS_DIR.
  defp scanned_repo_paths(scans) do
    scans
    |> Enum.map(fn scan ->
      path = Map.get(scan.scan, "program_path", "")

      resolved =
        if is_binary(path) and path != "" and path != "." and File.dir?(path) do
          path
        else
          Path.join(System.get_env("HYPATIA_REPOS_DIR", File.cwd!()), scan.repo)
        end

      {scan.repo, resolved}
    end)
    |> Enum.filter(fn {_repo, path} -> File.dir?(path) end)
  end

  @doc false
  # HYP-01: facts derive workflows. The manifest is compiled first, and the
  # routed actions reach the fleet (and the manifest is written) only when
  # every step names its fact. A refused manifest dispatches nothing and
  # writes nothing; it is reported as a manifest that was not written (path
  # nil, zero counts, the refused steps named) instead of crashing the
  # pipeline on a match against {:ok, _, _}. `opts[:dispatch]` (default
  # FleetDispatcher.dispatch_routed_action/1) and `opts[:dispatch_dir]` exist
  # for the tests.
  def dispatch_and_write(routed, opts \\ []) do
    dispatch = Keyword.get(opts, :dispatch, &FleetDispatcher.dispatch_routed_action/1)
    write_opts = Keyword.take(opts, [:dispatch_dir, :data_root, :withdrawn_elements])
    compile_opts = Keyword.take(opts, [:data_root, :withdrawn_elements])

    with {:ok, _steps} <- DispatchManifest.compile(routed, compile_opts),
         :ok <- Enum.each(routed, dispatch),
         {:ok, path, stats} <- DispatchManifest.write(routed, write_opts) do
      {path, stats}
    else
      {:error, {:factless_steps, steps}} ->
        Logger.error(
          "Fleet dispatch skipped: #{length(steps)} routed action(s) name no fact; " <>
            "nothing dispatched, no manifest written"
        )

        {nil,
         %{
           total: 0,
           auto_execute: 0,
           review: 0,
           report_only: 0,
           by_tier: %{eliminate: 0, substitute: 0, control: 0},
           refused: {:factless_steps, steps}
         }}
    end
  end
end
