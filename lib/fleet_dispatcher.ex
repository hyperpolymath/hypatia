# SPDX-License-Identifier: MPL-2.0

defmodule Hypatia.FleetDispatcher do
  @moduledoc """
  Routes findings to appropriate gitbot-fleet bots via GraphQL.

  Supports both:
  - Legacy dispatch_finding/1 -- routes by finding type
  - Triangle-aware dispatch_routed_action/1 -- routes by safety triangle tier
  """

  alias Hypatia.TriangleRouter
  alias Hypatia.DirectGitHubPR
  alias Hypatia.Rules.ProofObligation
  alias Hypatia.Rules.DependabotAlerts
  alias Hypatia.EchidnabotObligation
  alias Hypatia.ServiceUrl

  require Logger

  # When HYPATIA_DIRECT_PR=true, scorecard findings with supported fix scripts
  # bypass the fleet dispatch pipeline and create PRs directly via `gh` CLI.
  @direct_pr_enabled System.get_env("HYPATIA_DIRECT_PR") == "true"

  # ====================================================================
  # Triangle-Aware Dispatch (new -- from safety triangle router)
  # ====================================================================

  @doc """
  Dispatch a routed action from the triangle router.

  Handles:
  - {:eliminate, recipe, pattern} -- auto-fix or PR depending on confidence
  - {:substitute, recipe, pattern} -- PR with proven module + proof obligation
  - {:control, pattern} -- advisory report to sustainabot

  Proof obligation recipes are produced by
  `ProofObligation.obligations_from_patterns/2` and use triangle routing:
  - `:eliminate` (auto-provable, confidence >= 0.90) applies a tactic inline
  - `:eliminate` (confidence < 0.90) goes to echidnabot with an eliminate-tier hint
  - `:substitute` goes to echidnabot with a VeriSimDB-recommended prover hint
  - `:control` creates a sustainabot advisory when human review is required

  Dependabot alert recipes are produced by `DependabotAlerts.fixes_from_alerts/3`
  and use triangle routing:
  - `:eliminate` + confidence >= 0.95 auto-bumps through robot-repo-automaton
    (subject to Kin Gate, rate limiter, and exclusion registry)
  - `:eliminate` + confidence in [0.85, 0.95) opens a rhodibot PR
  - `:substitute` opens a rhodibot PR for a major or breaking bump
  - `:control` creates a sustainabot advisory when no auto-fix path is available

  An `:eliminate` or `:substitute` action with an ownership cap
  (`TriangleRouter.ownership_cap/2`, owner ruling R1) is never fixed here, by
  any path: it becomes a sustainabot advisory that refers the finding to
  cicd-squabbler, or flags it for a person (licence/SPDX). The licence cap
  reads the finding as well as the recipe, so a licence-related finding is
  flagged whatever recipe a match chose for it, and whatever its confidence.
  """
  def dispatch_routed_action({tier, recipe, pattern} = action)
      when tier in [:eliminate, :substitute] do
    case TriangleRouter.ownership_cap(recipe, pattern) do
      nil -> dispatch_uncapped(action)
      cap -> dispatch_capped(cap, recipe, pattern)
    end
  end

  def dispatch_routed_action({:control, finding}) do
    dispatch_to_sustainabot(%{
      type: :eco_score,
      repo: Map.get(finding, "routed_repo", Map.get(finding, "repo", "unknown")),
      score: Map.get(finding, "severity_score", 0.5),
      details: "Unresolved: #{Map.get(finding, "description", "")} (no safe fix available)"
    })
  end

  # ProofObligation recipes include optional prover and tactic hints.
  def dispatch_routed_action({:proof_obligation, recipe, pattern}) do
    tier = Map.get(recipe, "triangle_tier", "substitute")
    claim = Map.get(recipe, "claim", Map.get(pattern, "description", ""))
    context = Map.get(recipe, "context", "")
    repo = Map.get(recipe, "repo", get_pattern_repo(pattern))
    prover_hint = Map.get(recipe, "prover_hint")
    tactic_hint = Map.get(recipe, "tactic_hint")
    confidence = Map.get(recipe, "confidence", 0.75)

    Logger.info("ProofObligation dispatch: #{ProofObligation.summary(recipe)}")

    case tier do
      "eliminate" when confidence >= 0.90 ->
        # Auto-provable: robot-repo-automaton applies the tactic inline
        dispatch_to_robot_repo_automaton(%{
          type: :auto_fix_request,
          repo: repo,
          file: Map.get(pattern, "file", ""),
          issue: claim,
          fix_type: "proof_tactic",
          confidence: confidence,
          recipe_id: Map.get(recipe, "id"),
          suggestion: "Apply tactic: #{tactic_hint}"
        })

      "eliminate" ->
        # Eliminate-tier but below auto-execute threshold -- ask echidnabot
        dispatch_to_echidnabot(%{
          type: :proof_obligation,
          repo: repo,
          claim: claim,
          context: context,
          prover_hint_override: prover_hint,
          tactic_hint: tactic_hint
        })

      "substitute" ->
        # Standard ECHIDNA routing -- prover hint from VeriSimDB history
        dispatch_to_echidnabot(%{
          type: :proof_obligation,
          repo: repo,
          claim: claim,
          context: context,
          prover_hint_override: prover_hint
        })

      "control" ->
        # Genuinely hard -- sorry/Admitted present, human review required
        dispatch_to_sustainabot(%{
          type: :eco_score,
          repo: repo,
          score: 0.3,
          details:
            "Proof obligation requires human review: #{claim} " <>
              "(sorry/Admitted detected -- formal proof not yet possible)"
        })

      unknown ->
        Logger.warning("ProofObligation: unknown tier '#{unknown}', routing to sustainabot")
        {:error, :unknown_proof_tier}
    end
  end

  # Dependabot recipes use the standard eliminate dispatch and its safeguards.
  def dispatch_routed_action({:dependabot_fix, recipe, pattern}) do
    tier = Map.get(recipe, "triangle_tier", "control")
    confidence = Map.get(recipe, "confidence", 0.5)

    Logger.info("DependabotFix dispatch: #{DependabotAlerts.summary(recipe)}")

    case tier do
      "eliminate" ->
        dispatch_eliminate_via_fleet(
          %{
            "confidence" => confidence,
            "description" => Map.get(recipe, "description", ""),
            "id" => Map.get(recipe, "id"),
            "auto_fixable" => Map.get(recipe, "auto_fixable", false)
          },
          Map.merge(pattern, %{"dependabot_recipe" => recipe})
        )

      "substitute" ->
        dispatch_to_rhodibot(%{
          type: :fix_suggestion,
          repo: get_pattern_repo(pattern),
          file: Map.get(pattern, "file", Map.get(recipe, "manifest_path", "dependencies")),
          issue:
            "Dependabot #{Map.get(recipe, "severity", "?")} alert on " <>
              "#{Map.get(recipe, "ecosystem")}/#{Map.get(recipe, "package")}" <>
              maybe_cve(Map.get(recipe, "cve")),
          suggestion: Map.get(recipe, "description", "Bump to #{Map.get(recipe, "to_version")}")
        })

      "control" ->
        dispatch_to_sustainabot(%{
          type: :eco_score,
          repo: get_pattern_repo(pattern),
          score: Map.get(pattern, "severity_score", 0.5),
          details: Map.get(recipe, "description", "Dependabot alert requires human review")
        })

      unknown ->
        Logger.warning("DependabotFix: unknown tier '#{unknown}', routing to sustainabot")

        dispatch_to_sustainabot(%{
          type: :eco_score,
          repo: get_pattern_repo(pattern),
          score: 0.5,
          details: "Unknown dependabot_fix tier: #{unknown}"
        })
    end
  end

  defp maybe_cve(nil), do: ""
  defp maybe_cve(""), do: ""
  defp maybe_cve(cve), do: " (#{cve})"

  defp dispatch_uncapped({:eliminate, recipe, pattern}) do
    # Direct PR path: when HYPATIA_DIRECT_PR=true and the finding is a
    # scorecard check with a supported fix script, bypass the fleet pipeline
    # and create a PR directly via `gh` CLI. This is the fast path for
    # well-understood scorecard fixes (SC-013, SC-018).
    if direct_pr_enabled?() and is_direct_pr_candidate?(pattern) do
      Logger.info("Direct PR path: #{Map.get(pattern, "id", "unknown")}")
      DirectGitHubPR.create_fix_pr(pattern)
    else
      dispatch_eliminate_via_fleet(recipe, pattern)
    end
  end

  defp dispatch_uncapped({:substitute, recipe, pattern}) do
    proven_module = Map.get(recipe, "proven_module", "unknown")

    # Create a fix suggestion PR via rhodibot
    dispatch_to_rhodibot(%{
      type: :fix_suggestion,
      repo: get_pattern_repo(pattern),
      file: Map.get(pattern, "file", ""),
      issue: Map.get(pattern, "description", ""),
      suggestion: "Replace with proven/#{proven_module}"
    })

    # Request proof obligation from echidnabot
    dispatch_to_echidnabot(%{
      type: :proof_obligation,
      repo: get_pattern_repo(pattern),
      claim: "Substitution with #{proven_module} preserves behavior",
      context: Map.get(pattern, "description", "")
    })
  end

  # Owner ruling R1: no fix by Hypatia for a capped recipe, by any path
  # (fleet, direct PR or substitution PR). The finding is reported instead.
  defp dispatch_capped(cap, recipe, pattern) do
    note =
      case cap do
        :squabbler_owned -> "refer to cicd-squabbler (first-line fixer, R1)"
        :report_to_owner -> "report to owner: a repository setting no commit can fix"
        :flag_only -> "flag only: licence/SPDX findings are never auto-fixed"
      end

    Logger.info("Ownership cap #{cap}: #{Map.get(recipe, "id")} reported, not fixed")

    dispatch_to_sustainabot(%{
      type: :eco_score,
      repo: get_pattern_repo(pattern),
      score: 0.5,
      details: "#{Map.get(pattern, "description", "")} (#{Map.get(recipe, "id")}: #{note})"
    })
  end

  # --- Eliminate dispatch helpers (called after Gate approval) ---

  @doc false
  # The tier of an eliminate dispatch: the tier of the recipe's confidence, capped by the
  # kind of match that chose the recipe (E0-19). The one place where the live dispatch path
  # decides it. A recipe that no matcher chose (a dependabot fix) has no kind, and is capped.
  # An action with an ownership cap, the licence cap included, is `:report_only` here too
  # (`TriangleRouter.action_strategy/2`), so this path cannot auto-execute one even if a
  # caller reaches it without `dispatch_routed_action/1`.
  def eliminate_strategy(recipe, pattern) do
    TriangleRouter.action_strategy(recipe, pattern)
  end

  # Standard fleet dispatch path for eliminate tier.
  defp dispatch_eliminate_via_fleet(recipe, pattern) do
    confidence = Map.get(recipe, "confidence", 0.0)
    strategy = eliminate_strategy(recipe, pattern)

    bot_id =
      case strategy do
        :auto_execute -> "robot-repo-automaton"
        :review -> "rhodibot"
        :report_only -> "sustainabot"
      end

    action_type =
      case strategy do
        :auto_execute -> :commit_push
        :review -> :pr_create
        :report_only -> :advisory
      end

    # Gate review -- every action must pass through the Kin Gate
    gate_action = %{
      bot_id: bot_id,
      repo: get_pattern_repo(pattern),
      action_type: action_type,
      confidence: confidence,
      pattern_id: Map.get(pattern, "id", Map.get(pattern, "description", "")),
      scan_timestamp: Map.get(pattern, "scan_timestamp"),
      dispatch_tier: strategy
    }

    case gate_review(gate_action) do
      {:approved, _} ->
        do_eliminate_dispatch(strategy, recipe, pattern, confidence)

      {:held, reason} ->
        Logger.warning("Gate held eliminate dispatch: #{reason}")
        {:ok, :held}

      {:rejected, reason} ->
        Logger.warning("Gate rejected eliminate dispatch: #{reason}")
        {:error, :gate_rejected, reason}

      {:deferred, wait_ms} ->
        Logger.info("Gate deferred eliminate dispatch -- retry in #{div(wait_ms, 1000)}s")
        {:ok, :deferred}
    end
  end

  defp do_eliminate_dispatch(:auto_execute, recipe, pattern, confidence) do
    recipe_id = Map.get(recipe, "id")

    if recipe_id && Hypatia.OutcomeTracker.quarantined?(recipe_id) do
      # Verification-rate gate: this recipe's post-fix re-scans have been
      # failing too often to trust for auto_execute. Downgrade to :review
      # so rhodibot opens a PR for human inspection. This is the
      # closed-loop safety net: a recipe drifting toward false fixes
      # can no longer ship to repos automatically.
      Hypatia.Telemetry.quarantine_triggered(
        kind: :recipe,
        id: recipe_id,
        reason: "verification_rate",
        level: :auto_downgrade
      )

      Hypatia.Telemetry.dispatch_decision(confidence,
        strategy: :review,
        tier: :eliminate,
        recipe_id: recipe_id,
        repo: get_pattern_repo(pattern),
        quarantine_downgraded: true
      )

      do_eliminate_dispatch(:review, recipe, pattern, confidence)
    else
      Hypatia.Telemetry.dispatch_decision(confidence,
        strategy: :auto_execute,
        tier: :eliminate,
        recipe_id: recipe_id,
        repo: get_pattern_repo(pattern)
      )

      dispatch_to_robot_repo_automaton(%{
        type: :auto_fix_request,
        repo: get_pattern_repo(pattern),
        file: Map.get(pattern, "file", ""),
        issue: Map.get(pattern, "description", ""),
        fix_type: "eliminate",
        confidence: confidence,
        recipe_id: recipe_id,
        suggestion: Map.get(recipe, "description", "")
      })
    end
  end

  defp do_eliminate_dispatch(:review, recipe, pattern, _confidence) do
    dispatch_to_rhodibot(%{
      type: :fix_suggestion,
      repo: get_pattern_repo(pattern),
      file: Map.get(pattern, "file", ""),
      issue: Map.get(pattern, "description", ""),
      suggestion: Map.get(recipe, "description", "")
    })
  end

  defp do_eliminate_dispatch(:report_only, _recipe, pattern, _confidence) do
    dispatch_to_sustainabot(%{
      type: :eco_score,
      repo: get_pattern_repo(pattern),
      score: Map.get(pattern, "severity_score", 0.5),
      details: "Low-confidence eliminate: #{Map.get(pattern, "description", "")}"
    })
  end

  # ====================================================================
  # Legacy Finding Dispatch (preserved for backward compatibility)
  # ====================================================================

  @doc """
  Dispatch a finding to the appropriate bot based on type.

  Finding types:
  - :eco_score -> sustainabot
  - :proof_obligation -> echidnabot
  - :fix_suggestion -> rhodibot
  - :presentation_finding -> glambot
  - :accessibility_violation -> accessibilitybot
  - :seam_finding -> seambot
  - :crypto_finding -> cipherbot
  - :panic_finding -> panicbot (fixable → auto-fix pipeline, unfixable → deed debt register)
  - :auto_fix_request -> robot-repo-automaton
  - :completeness_finding -> finishbot
  - :fix_outcome -> learning engine
  """
  def dispatch_finding(finding) do
    case finding.type do
      :eco_score -> dispatch_to_sustainabot(finding)
      :proof_obligation -> dispatch_to_echidnabot(finding)
      :fix_suggestion -> dispatch_to_rhodibot(finding)
      :presentation_finding -> dispatch_to_glambot(finding)
      :accessibility_violation -> dispatch_to_accessibilitybot(finding)
      :seam_finding -> dispatch_to_seambot(finding)
      :crypto_finding -> dispatch_to_cipherbot(finding)
      :panic_finding -> dispatch_to_panicbot(finding)
      :completeness_finding -> dispatch_to_finishbot(finding)
      :auto_fix_request -> dispatch_to_robot_repo_automaton(finding)
      :fix_outcome -> ingest_fix_outcome(finding)
      _ -> {:error, :unknown_finding_type}
    end
  end

  # ====================================================================
  # Bot-specific dispatch functions
  # ====================================================================

  defp dispatch_to_sustainabot(finding) do
    mutation = """
    mutation {
      reportEcoScore(
        repo: "#{finding_field(finding, :repo)}",
        score: #{finding_field(finding, :score, 0.0)},
        details: "#{escape_quotes(finding_field(finding, :details, ""))}"
      ) {
        success
      }
    }
    """

    execute_graphql(mutation, "sustainabot")
  end

  # Submit a proof-obligation finding to echidnabot's submitProofObligation,
  # with the claim, context and prover hint sent as GraphQL variables.
  defp dispatch_to_echidnabot(finding) do
    # Closes the proof learning loop: classify this obligation, ask VeriSimDB
    # which prover has historically worked best on that class, and pass the
    # recommendation as a hint to echidnabot so it runs the winning prover
    # first instead of always defaulting to Lean.
    #
    # If `prover_hint_override` is already set (from ProofObligation.to_recipe/2,
    # which pre-fetches the hint), skip the VeriSimDB lookup to avoid a
    # redundant round trip.
    #
    # If VeriSimDB is unreachable or has no data for this class, dispatch
    # proceeds without a prover hint (echidnabot falls back to Lean default).
    claim = finding_field(finding, :claim, "")
    context = finding_field(finding, :context, "")

    prover_hint =
      case Map.get(finding, :prover_hint_override) do
        nil ->
          obligation_class = Hypatia.Rules.ProofStrategySelection.classify_obligation(claim)
          lookup_prover_hint(obligation_class)

        override ->
          # Already resolved by ProofObligation.to_recipe/2 -- pass through
          # the lowercase string; EchidnabotObligation.normalise_prover_hint/1
          # handles the mapping.
          override
      end

    # Claim and context travel as GraphQL variables, never spliced into the
    # document, so newlines, backslashes and quotes arrive byte for byte. A
    # hint with no echidnabot ProverKind (e.g. "idris2") omits the prover
    # field and echidnabot uses its own default.
    variables =
      EchidnabotObligation.variables(
        finding_field(finding, :repo, ""),
        claim,
        context,
        prover_hint
      )

    execute_graphql(EchidnabotObligation.mutation(), "echidnabot", variables)
  end

  # Look up the historically-best prover for an obligation class from
  # VeriSimDB's proof_attempts MV. Returns the lowercase prover name
  # (e.g. "coq") or nil if no data / VeriSimDB unreachable.
  defp lookup_prover_hint(obligation_class) do
    case Hypatia.Rules.ProofStrategySelection.recommend(obligation_class, limit: 3) do
      {:ok, [top | _]} ->
        prover = Map.get(top, "prover")
        explanation = Hypatia.Rules.ProofStrategySelection.explain_strategy([top])
        Logger.info("echidnabot strategy (#{obligation_class}): #{explanation}")
        prover

      {:ok, []} ->
        Logger.debug("echidnabot strategy (#{obligation_class}): no historical data")
        nil

      {:error, reason} ->
        Logger.debug(
          "echidnabot strategy lookup failed (#{obligation_class}): #{inspect(reason)}"
        )

        nil
    end
  end

  defp dispatch_to_rhodibot(finding) do
    mutation = """
    mutation {
      suggestFix(
        repo: "#{finding_field(finding, :repo)}",
        file: "#{finding_field(finding, :file, "")}",
        issue: "#{escape_quotes(finding_field(finding, :issue, ""))}",
        suggestion: "#{escape_quotes(finding_field(finding, :suggestion, ""))}"
      ) {
        success
        prNumber
      }
    }
    """

    execute_graphql(mutation, "rhodibot")
  end

  defp dispatch_to_glambot(finding) do
    category = finding_field(finding, :category, "presentation")

    mutation = """
    mutation {
      reportPresentationFinding(
        repo: "#{finding_field(finding, :repo)}",
        file: "#{escape_quotes(finding_field(finding, :file, ""))}",
        category: "#{escape_quotes(category)}",
        issue: "#{escape_quotes(finding_field(finding, :issue, ""))}",
        suggestion: "#{escape_quotes(finding_field(finding, :suggestion, ""))}"
      ) {
        success
        findingId
      }
    }
    """

    execute_graphql(mutation, "glambot")
  end

  defp dispatch_to_seambot(finding) do
    category = finding_field(finding, :category, "seam-analysis")

    mutation = """
    mutation {
      reportSeamFinding(
        repo: "#{finding_field(finding, :repo)}",
        file: "#{escape_quotes(finding_field(finding, :file, ""))}",
        category: "#{escape_quotes(category)}",
        issue: "#{escape_quotes(finding_field(finding, :issue, ""))}",
        driftScore: #{finding_field(finding, :drift_score, 0.0)},
        suggestion: "#{escape_quotes(finding_field(finding, :suggestion, ""))}"
      ) {
        success
        findingId
      }
    }
    """

    execute_graphql(mutation, "seambot")
  end

  defp dispatch_to_cipherbot(finding) do
    category = finding_field(finding, :category, "crypto/hashing")

    mutation = """
    mutation {
      reportCryptoFinding(
        repo: "#{finding_field(finding, :repo)}",
        file: "#{escape_quotes(finding_field(finding, :file, ""))}",
        category: "#{escape_quotes(category)}",
        algorithm: "#{escape_quotes(finding_field(finding, :algorithm, ""))}",
        issue: "#{escape_quotes(finding_field(finding, :issue, ""))}",
        pqReady: #{finding_field(finding, :pq_ready, false)},
        suggestion: "#{escape_quotes(finding_field(finding, :suggestion, ""))}"
      ) {
        success
        findingId
      }
    }
    """

    execute_graphql(mutation, "cipherbot")
  end

  defp dispatch_to_panicbot(finding) do
    # Route fixable findings to robot-repo-automaton via standard auto-fix pipeline.
    # Route unfixable findings back to panicbot for deed debt register documentation.
    fixable = finding_field(finding, :fixable, false)
    confidence = finding_field(finding, :confidence, 0.0)

    if fixable do
      # The licence cap (owner directive 2026-06-02): a licence/SPDX finding is never
      # auto-fixed or sent for a bot PR, whatever its confidence.
      strategy =
        confidence
        |> TriangleRouter.dispatch_strategy()
        |> TriangleRouter.licence_capped(finding)

      case strategy do
        :auto_execute ->
          dispatch_to_robot_repo_automaton(%{
            type: :auto_fix_request,
            repo: finding_field(finding, :repo),
            file: finding_field(finding, :file, ""),
            issue: finding_field(finding, :issue, ""),
            fix_type: "panic-finding",
            confidence: confidence,
            recipe_id: finding_field(finding, :rule_id, ""),
            suggestion: finding_field(finding, :suggestion, "")
          })

        :review ->
          dispatch_to_rhodibot(%{
            type: :fix_suggestion,
            repo: finding_field(finding, :repo),
            file: finding_field(finding, :file, ""),
            issue: finding_field(finding, :issue, ""),
            suggestion: finding_field(finding, :suggestion, "")
          })

        :report_only ->
          dispatch_to_sustainabot(%{
            type: :eco_score,
            repo: finding_field(finding, :repo),
            score: 0.5,
            details: "Low-confidence panic finding: #{finding_field(finding, :issue, "")}"
          })
      end
    else
      # Unfixable: log as advisory via sustainabot
      dispatch_to_sustainabot(%{
        type: :eco_score,
        repo: finding_field(finding, :repo),
        score: Map.get(finding, :severity_score, 0.5),
        details:
          "Unfixable (panicbot): #{finding_field(finding, :issue, "")} -- documented in .panicbot/PANICBOT-FINDINGS.deed"
      })
    end
  end

  defp dispatch_to_finishbot(finding) do
    category = finding_field(finding, :category, "completeness/release")

    mutation = """
    mutation {
      reportCompletenessFinding(
        repo: "#{finding_field(finding, :repo)}",
        file: "#{escape_quotes(finding_field(finding, :file, ""))}",
        category: "#{escape_quotes(category)}",
        issue: "#{escape_quotes(finding_field(finding, :issue, ""))}",
        suggestion: "#{escape_quotes(finding_field(finding, :suggestion, ""))}"
      ) {
        success
        findingId
      }
    }
    """

    execute_graphql(mutation, "finishbot")
  end

  defp dispatch_to_accessibilitybot(finding) do
    mutation = """
    mutation {
      reportAccessibilityViolation(
        repo: "#{finding_field(finding, :repo)}",
        file: "#{finding_field(finding, :file, "")}",
        wcagLevel: "#{escape_quotes(finding_field(finding, :wcag_level, ""))}",
        criterion: "#{escape_quotes(finding_field(finding, :criterion, ""))}",
        element: "#{escape_quotes(finding_field(finding, :element, ""))}",
        issue: "#{escape_quotes(finding_field(finding, :issue, ""))}",
        suggestion: "#{escape_quotes(finding_field(finding, :suggestion, ""))}"
      ) {
        success
        findingId
      }
    }
    """

    execute_graphql(mutation, "accessibilitybot")
  end

  defp dispatch_to_robot_repo_automaton(finding) do
    confidence = finding_field(finding, :confidence, "high")
    fix_type = finding_field(finding, :fix_type, "compliance")

    mutation = """
    mutation {
      requestAutoFix(
        repo: "#{finding_field(finding, :repo)}",
        file: "#{escape_quotes(finding_field(finding, :file, ""))}",
        issue: "#{escape_quotes(finding_field(finding, :issue, ""))}",
        fixType: "#{escape_quotes(fix_type)}",
        confidence: "#{escape_quotes(to_string(confidence))}",
        recipeId: "#{escape_quotes(finding_field(finding, :recipe_id, ""))}",
        suggestion: "#{escape_quotes(finding_field(finding, :suggestion, ""))}"
      ) {
        success
        fixApplied
        fixDecision
      }
    }
    """

    execute_graphql(mutation, "robot-repo-automaton")
  end

  # The trusted source of the verification of a fix outcome: a rescan of Hypatia
  # (`OutcomeTracker.record_and_verify/5`) or a qualified record of the fleet
  # import (`OutcomeTracker.record_fleet_outcome/7`, called by the scheduler). A
  # `:fix_outcome` finding names neither, and carries no identity (an `event_id`
  # or a `fleet_import_id`) by which the stored record could be found, so there
  # is no trusted source that this path can read today. It therefore returns
  # nil, and no outcome is learned here. The neural networks still learn from
  # qualified rows through the learning cycle (`TrainingPipeline`). A way to
  # bring a trusted verification to this path is a larger work order; the
  # place for it is this function.
  defp trusted_verification(_finding), do: nil

  # The receipt of a neural learning update (E0-09, owner ruling D2). The evidence
  # is the qualified outcome that was handed to the coordinator; there is no row
  # in a log, so the receipt names the digest of that evidence in canonical form.
  # It never raises: a receipt that cannot be written is logged as receipt_pending.
  # There is no row to rebuild it from, so nothing repairs it later.
  defp write_neural_receipt(pattern, repo, outcome, verification) do
    data_root = Path.expand(Hypatia.Paths.verisimdb_data())

    evidence = %{
      "file" => ".",
      "outcome" => outcome,
      "recipe_id" => pattern,
      "repo" => repo,
      "verification" => verification
    }

    event_id = Hypatia.EventId.generate()

    with {:ok, bytes} <- Hypatia.Receipt.encode(evidence),
         row =
           Map.merge(evidence, %{
             "event_id" => event_id,
             "event_id_source" => "hypatia",
             "source_kind" => "neural_path"
           }),
         ctx = %{
           kind: :neural_path,
           log: "neural/outcome-queue",
           line: "0",
           row_sha256: :crypto.hash(:sha256, bytes) |> Base.encode16(case: :lower)
         },
         :ok <- Hypatia.Receipt.write(data_root, row, ctx: ctx) do
      :ok
    else
      {:error, reason} ->
        Hypatia.Receipt.report_failure(event_id, reason)
    end
  rescue
    error ->
      Logger.warning("receipt_pending reason=#{Exception.message(error)}")
  end

  # :queued records a volatile source-bound submission, never completed learning.
  @doc false
  def record_neural_outcome(finding, outcome, server \\ Hypatia.Neural.Coordinator) do
    case Hypatia.Neural.Coordinator.record_outcome(finding, outcome, server) do
      :ok ->
        :queued

      {:error, reason} = error ->
        Logger.warning("Neural outcome not queued: #{inspect(reason)}")
        error

      other ->
        Logger.warning("Unexpected neural outcome queue reply: #{inspect(other)}")
        {:error, :unexpected_neural_reply}
    end
  rescue
    error ->
      Logger.warning("Neural outcome queue failed: #{Exception.message(error)}")
      {:error, :neural_unavailable}
  catch
    :exit, reason ->
      Logger.warning("Neural coordinator unavailable for outcome recording: #{inspect(reason)}")
      {:error, :neural_unavailable}
  end

  # `opts` exists for tests: `:server` is the coordinator that is called (a fake
  # in a test), `:trusted_verification` is the function that reads the trusted
  # source (see `trusted_verification/1`) and `:learning_file` is the file that
  # the observation is appended to (a temporary file in a test, so that a test
  # never writes under the real home directory). Callers outside tests do not
  # pass them.
  @doc false
  def ingest_fix_outcome(finding, opts \\ []) do
    server = Keyword.get(opts, :server, Hypatia.Neural.Coordinator)
    verification_of = Keyword.get(opts, :trusted_verification, &trusted_verification/1)

    learning_file =
      Keyword.get_lazy(opts, :learning_file, fn ->
        Path.expand(
          "~/Documents/hyperpolymath-repos/gitbot-fleet/shared-context/learning/fix-outcomes.jsonl"
        )
      end)

    pattern = finding_field(finding, :pattern, "unknown")
    success = finding_field(finding, :success, false)
    repo = finding_field(finding, :repo, "unknown")

    Logger.info(
      "Learning loop: fix outcome for pattern '#{pattern}' in #{repo} - " <>
        "success=#{success}"
    )

    # Feed outcome to neural coordinator for continuous learning, but only a
    # QUALIFIED outcome (E0-05; issue 984, step 9). The coordinator updates MoE
    # and LSM with what it receives, so an outcome that the gate would ignore
    # must not reach it. Every field of the finding is a claim of the caller:
    # `success` and any `verification` in it qualify nothing. The verification
    # comes from a trusted source, never from the finding.
    outcome_str = if success, do: "success", else: "failure"

    verification = verification_of.(finding)

    if Hypatia.OutcomeTracker.qualified_outcome?(%{
         "outcome" => outcome_str,
         "verification" => verification
       }) do
      record_neural_outcome(finding, outcome_str, server)
      write_neural_receipt(to_string(pattern), to_string(repo), outcome_str, verification)
    else
      Logger.info(
        "Learning loop: outcome for pattern '#{pattern}' in #{repo} not learned: " <>
          "no trusted verification"
      )
    end

    observation = %{
      type: pattern,
      repo: repo,
      success: success,
      fix_type: finding_field(finding, :fix_type, "unknown"),
      confidence: finding_field(finding, :confidence, "unknown"),
      observed: DateTime.utc_now() |> DateTime.to_iso8601()
    }

    case Jason.encode(observation) do
      {:ok, json_line} ->
        # :append fails :enoent on a missing dir; without mkdir_p the outcome is
        # dropped while we still log/return success. Match the write result so a
        # real failure is surfaced, not swallowed.
        File.mkdir_p!(Path.dirname(learning_file))

        case File.write(learning_file, json_line <> "\n", [:append, :utf8]) do
          :ok ->
            Logger.info("Fix outcome recorded to learning pipeline: #{learning_file}")
            {:ok, :recorded}

          {:error, reason} ->
            Logger.error("Failed to write fix outcome: #{inspect(reason)}")
            {:error, reason}
        end

      {:error, reason} ->
        Logger.error("Failed to encode fix outcome: #{inspect(reason)}")
        {:error, reason}
    end
  end

  # ====================================================================
  # Helpers
  # ====================================================================

  # Dispatch a GraphQL document to a bot: append it to the dispatch manifest,
  # then POST it live when a URL is configured.
  #
  # Returns `{:ok, :dispatched}` only when the live call succeeded (2xx and,
  # on the per-bot path, no GraphQL `errors`), `{:ok, :file_dispatched}` only
  # when no URL is configured and the manifest write succeeded, and
  # `{:error, reason}` otherwise. A configured URL that fails is an error even
  # though the manifest line was written: the caller asked for live dispatch.
  #
  # `variables` (default nil) is the GraphQL variables map for a document
  # that declares them, as echidnabot's submitProofObligation does. When
  # given, it is sent in the request's JSON envelope. The manifest line
  # records it too, except for echidnabot: an obligation's claim and context
  # can quote unpublished code and the manifest lives in a git-backed tree, so
  # that line records only a digest of the variables (`variables_sha256`).
  #
  # Only the per-bot echidnabot path (HYPATIA_ECHIDNABOT_URL) carries
  # echidnabot's bearer credential; the fleet coordinator never sees it.
  defp execute_graphql(query, bot_name, variables \\ nil) do
    # Dual dispatch: file-based (immediate) + HTTP (when fleet API available)
    dispatch_record =
      %{
        "bot" => bot_name,
        "query" => query,
        "dispatched_at" => DateTime.utc_now() |> DateTime.to_iso8601(),
        "status" => "pending"
      }
      |> manifest_variables(bot_name, variables)

    # 1. Always write to dispatch manifest (dispatch-runner.sh reads this)
    manifest_result = write_manifest(dispatch_record)

    # 2. Attempt HTTP dispatch (graceful degradation if unavailable).
    #
    # URL resolution precedence:
    #   a. HYPATIA_{BOT}_URL      → POST {url}/graphql directly (per-bot override)
    #   b. HYPATIA_FLEET_URL      → POST {url}/dispatch/{bot_name} (fleet coordinator)
    #   c. (neither set)          → file-only dispatch
    #
    # Per-bot URLs are preferred: they let hypatia talk directly to each bot's
    # GraphQL endpoint instead of routing through a fleet coordinator that may
    # not exist. The fleet-coordinator path is kept as a fallback for
    # deployments that front multiple bots behind one dispatcher.
    {target_url, description, body} = resolve_dispatch_url(bot_name, query, variables)

    graphql_envelope? = description != :none and String.starts_with?(description, "via per-bot")

    headers =
      if graphql_envelope? and bot_name == "echidnabot",
        do: Hypatia.EchidnabotObligation.auth_headers(),
        else: []

    cond do
      target_url ->
        case live_post(target_url, body, graphql_envelope?, headers) do
          :ok ->
            Logger.info("Live dispatch to #{bot_name} succeeded (#{description})")
            {:ok, :dispatched}

          {:error, reason} ->
            Logger.error("Live dispatch to #{bot_name} failed (#{inspect(reason)})")
            {:error, {:live_dispatch_failed, bot_name, reason}}
        end

      manifest_result == :ok ->
        Logger.info("Dispatched to #{bot_name} via manifest (no URL configured)")
        {:ok, :file_dispatched}

      true ->
        {:error, manifest_result}
    end
  end

  # Append one dispatch record to the JSONL manifest that dispatch-runner.sh
  # reads. Returns `:ok` or `{:manifest_write_failed, reason}`; never raises.
  defp write_manifest(dispatch_record) do
    manifest_path =
      Path.join([
        Application.get_env(:hypatia, :verisimdb_data_path, "data/verisim"),
        "dispatch",
        "pending.jsonl"
      ])

    with {:ok, json} <- Jason.encode(dispatch_record),
         :ok <- File.mkdir_p(Path.dirname(manifest_path)),
         :ok <- File.write(manifest_path, json <> "\n", [:append, :utf8]) do
      :ok
    else
      {:error, reason} ->
        Logger.error("Failed to write dispatch manifest #{manifest_path}: #{inspect(reason)}")
        {:manifest_write_failed, reason}
    end
  end

  # POST a dispatch body and judge the response. On the per-bot GraphQL path
  # a 2xx whose JSON body carries a non-empty `errors` list is a failure, as
  # GraphQL-over-HTTP reports resolver errors with status 200. Exceptions and
  # exits (e.g. :inets not started) become `{:error, _}` instead of crashing.
  defp live_post(url, body, graphql_envelope?, headers) do
    case http_post(url, body, headers) do
      {:ok, _status, response_body} when graphql_envelope? ->
        graphql_errors(response_body)

      {:ok, _status, _response_body} ->
        :ok

      {:error, reason} ->
        {:error, reason}
    end
  rescue
    e -> {:error, {:exception, Exception.message(e)}}
  catch
    :exit, reason -> {:error, {:exit, reason}}
  end

  # Classify a GraphQL-over-HTTP response body: `:ok` when it decodes and has
  # no non-empty `errors`, `{:error, _}` when it reports errors or is not JSON.
  defp graphql_errors(response_body) do
    case Jason.decode(response_body) do
      {:ok, %{"errors" => [_ | _] = errors}} -> {:error, {:graphql_errors, errors}}
      {:ok, %{}} -> :ok
      {:ok, other} -> {:error, {:unexpected_graphql_body, other}}
      {:error, _} -> {:error, {:non_json_graphql_body, String.slice(response_body, 0, 200)}}
    end
  end

  # Resolve the HTTP dispatch target for a bot.
  # Returns {url, description, body} on success, {nil, _, _} when no URL configured.
  #
  # - Per-bot URLs are base URLs. We POST to {url}/graphql, the bot's own
  #   GraphQL endpoint, with a GraphQL-over-HTTP JSON envelope:
  #   {"query": "..."}, plus "variables" when the document declares them.
  # - Fleet-coordinator URLs hit /dispatch/{bot_name} with the raw query as
  #   body, preserving legacy fleet-coordinator semantics. A raw document
  #   cannot carry variables, so a dispatch that has them sends the same JSON
  #   envelope there instead.
  # - Both variables are read through `Hypatia.ServiceUrl.from_env/1`, so an
  #   empty or whitespace-only value counts as unset, as it does for every
  #   other service URL.
  defp resolve_dispatch_url(bot_name, query, variables) do
    per_bot_env = "HYPATIA_" <> String.upcase(bot_name) <> "_URL"

    case ServiceUrl.from_env(per_bot_env) do
      {:error, :not_configured} ->
        case ServiceUrl.from_env("HYPATIA_FLEET_URL") do
          {:error, :not_configured} ->
            {nil, :none, nil}

          {:ok, fleet_url} when is_nil(variables) ->
            {fleet_url <> "/dispatch/" <> bot_name, "via fleet coordinator", query}

          {:ok, fleet_url} ->
            {fleet_url <> "/dispatch/" <> bot_name, "via fleet coordinator",
             graphql_envelope(query, variables)}
        end

      {:ok, bot_url} ->
        {bot_url <> "/graphql", "via per-bot URL #{per_bot_env}",
         graphql_envelope(query, variables)}
    end
  end

  # Encode a GraphQL-over-HTTP request body: {"query": ...}, with
  # "variables" added when the document has any.
  defp graphql_envelope(query, variables) do
    %{"query" => query}
    |> maybe_put_variables(variables)
    |> Jason.encode!()
  end

  # Add a "variables" key to a map when there are variables to carry.
  defp maybe_put_variables(map, nil), do: map
  defp maybe_put_variables(map, variables), do: Map.put(map, "variables", variables)

  # The variables a manifest line records: a digest for echidnabot (see
  # execute_graphql/3), the variables themselves for any other bot.
  defp manifest_variables(record, _bot_name, nil), do: record

  defp manifest_variables(record, "echidnabot", variables),
    do:
      Map.put(
        record,
        "variables_sha256",
        Hypatia.EchidnabotObligation.variables_digest(variables)
      )

  defp manifest_variables(record, _bot_name, variables),
    do: maybe_put_variables(record, variables)

  # POST a JSON body with `headers` added. Returns `{:ok, status, body}` for a
  # 2xx response, `{:error, {:http_status, status}}` for any other status, or
  # the :httpc error.
  #
  # Redirects are not followed. :httpc would otherwise re-send the body (and,
  # on some OTP releases, the authorization header) to whatever host the
  # Location names, and report that host's 2xx as a delivered dispatch. A
  # redirect is reported as `{:error, {:http_status, 3xx}}`.
  defp http_post(url, body, headers) do
    # Attempt HTTP POST -- works if :httpc is available (OTP built-in)
    case :httpc.request(
           :post,
           {String.to_charlist(url), [{~c"content-type", ~c"application/json"} | headers],
            ~c"application/json", String.to_charlist(body)},
           [{:timeout, 10_000}, {:autoredirect, false}],
           []
         ) do
      {:ok, {{_, status, _}, _, response_body}} when status in 200..299 ->
        {:ok, status, IO.iodata_to_binary(response_body)}

      {:ok, {{_, status, _}, _, _}} ->
        {:error, {:http_status, status}}

      {:error, reason} ->
        {:error, reason}
    end
  end

  defp escape_quotes(str) when is_binary(str) do
    String.replace(str, "\"", "\\\"")
  end

  defp escape_quotes(_), do: ""

  # Unified field accessor that works with both maps and keyword structs
  defp finding_field(finding, key, default \\ nil) when is_map(finding) do
    Map.get(finding, key) || Map.get(finding, Atom.to_string(key)) || default
  end

  defp get_pattern_repo(pattern) do
    # Pattern may have repos_affected_list -- take first repo as representative
    case Map.get(pattern, "repos_affected_list", []) do
      [repo | _] -> repo
      _ -> Map.get(pattern, "routed_repo", "unknown")
    end
  end

  # --- Kin Gate Integration ---

  defp gate_review(gate_action) do
    # Check contingency level first -- if system is frozen/shutdown, reject immediately
    case contingency_check(gate_action.dispatch_tier) do
      :permitted ->
        # Check if bot is isolated
        case bot_isolation_check(gate_action.bot_id) do
          :clear ->
            # Full Gate review
            if Process.whereis(Hypatia.Kin.Gate) do
              Hypatia.Kin.Gate.review(gate_action)
            else
              # Gate not running = pass through
              {:approved, gate_action}
            end

          {:isolated, reason} ->
            {:rejected, "bot #{gate_action.bot_id} is isolated: #{reason}"}
        end

      {:blocked, reason} ->
        {:rejected, reason}
    end
  end

  defp contingency_check(dispatch_tier) do
    if Process.whereis(Hypatia.Kin.Contingency) do
      if Hypatia.Kin.Contingency.action_permitted?(dispatch_tier) do
        :permitted
      else
        level = Hypatia.Kin.Contingency.level()
        {:blocked, "contingency level :#{level} -- actions not permitted"}
      end
    else
      :permitted
    end
  end

  defp bot_isolation_check(bot_id) do
    if Process.whereis(Hypatia.Kin.Contingency) do
      if Hypatia.Kin.Contingency.bot_isolated?(bot_id) do
        {:isolated, "quarantined by contingency system"}
      else
        :clear
      end
    else
      :clear
    end
  end

  # --- Direct PR Helpers ---

  # Check if direct PR mode is enabled (compile-time default + runtime override).
  defp direct_pr_enabled? do
    @direct_pr_enabled or System.get_env("HYPATIA_DIRECT_PR") == "true"
  end

  # A pattern is a direct PR candidate if it has a scorecard source and a
  # supported fix script in DirectGitHubPR.
  defp is_direct_pr_candidate?(pattern) do
    source = Map.get(pattern, "source", "")
    check_id = Map.get(pattern, "pa_rule", "")

    # Normalize compact format (SC013 -> SC-013) for lookup
    normalized_id =
      if Regex.match?(~r/^SC\d{3}$/, check_id) do
        String.replace(check_id, ~r/^SC(\d{3})$/, "SC-\\1")
      else
        check_id
      end

    source == "scorecard" and Map.has_key?(DirectGitHubPR.supported_checks(), normalized_id)
  end
end
