# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
#
# Neural Coordinator -- blackboard architecture with phased execution
#
# Migrated from hub-and-spoke (5 networks, fixed weights) to blackboard
# architecture (8 networks, 6 phases, shared ETS state).
#
# Each phase reads from the blackboard, computes, and writes results back.
# Parallel phases return source-bound failures to the coordinator.

defmodule Hypatia.Neural.Coordinator do
  @moduledoc """
  Neural Network Coordinator for Hypatia (blackboard architecture).

  Orchestrates 8 subsystems through 6 execution phases, coordinated via a
  shared ETS blackboard. Each subsystem reads accumulated
  context before computing and writes its results for downstream phases.

  ## Networks (8 total)

  | Network   | Phase | Role                                      |
  |-----------|-------|-------------------------------------------|
  | RBF       | 1     | Novelty detection -- novel vs known        |
  | PageRank  | 2     | Trust-weighted routing over graph          |
  | GNN       | 2     | Graph diagnostics; confidence placeholder  |
  | MoE       | 3     | Domain-specific confidence estimation      |
  | ESN       | 4     | Confidence trajectory forecasting          |
  | LSM       | 4     | Temporal anomaly detection                 |
  | VAE       | 5     | Interpretation placeholder                 |
  | Sequence  | 6     | Last-observation heuristic                 |

  ## Phase execution order

  1. RBF (novelty) -- everything benefits from knowing novel vs known
  2. PageRank + GNN (parallel) -- graph structure and trust
  3. MoE (domain routing) -- reads novelty + trust context
  4. ESN + LSM (parallel) -- temporal dynamics, reads domain + novelty
  5. VAE (interpretation clustering) -- reads full context
  6. Sequence model (choreography prediction) -- reads full context

  ## Architecture change

  Previous: hub-and-spoke with fixed weights (0.6 MoE + 0.25 RBF + 0.15 LSM).
  Current: blackboard with phased execution. Confidence is a fixed weighted
  mean over valid outputs from locally trained MoE/RBF/LSM/ESN components.
  Weights are renormalized over contributors. GNN/VAE placeholders, the
  sequence heuristic and trust routing have no confidence weight.

  When the outcome head of the RBF network (`Hypatia.Neural.FixOutcome`) is
  trained, its probability that the fix holds is the confidence, alone. It is
  the only score here that was fitted to rescan-verified outcomes.

  `confidence_readiness` describes local training bookkeeping for this round,
  checked against coordinator-owned model state. It does not attest corpus
  identity, calibration, held-out evaluation or operational qualification.
  This contract is advisory: even a high raw score is capped at review before
  the existing outcome-maturity gate. A future capability-promotion contract
  requires its own evidence and review; no caller flag bypasses this ceiling.
  `network_count` and `networks_consulted` count consulted subsystems, not
  trained or experimentally qualified models.
  """

  use GenServer
  require Logger

  alias Hypatia.Neural.{
    Blackboard,
    GraphOfTrust,
    MixtureOfExperts,
    LiquidStateMachine,
    EchoStateNetwork,
    RadialNeuralNetwork,
    FixOutcome,
    Persistence,
    SourceStore
  }

  defstruct [
    # Original 5 network states (stateful, updated in-process)
    trust_graph: nil,
    moe: nil,
    lsm: nil,
    esn: nil,
    rbf: nil,
    # Outcome head of the RBF network: trained on rescan-verified outcomes only
    fix_outcome: nil,
    # Lifecycle
    cycle_count: 0,
    last_cycle: nil,
    # Blackboard architecture metadata
    total_rounds: 0,
    last_round_trace: nil,
    source_store: nil,
    source_status: :ready,
    source_error: nil,
    named_networks: %{},
    blackboard: Blackboard
  ]

  @network_count 8
  @phase_count 6
  @confidence_components [
    {:moe, :domain_confidence, :confidence, 0.35},
    {:rbf, :novelty_result, :similarity, 0.20},
    {:lsm, :temporal_result, :score, 0.15},
    {:esn, :trajectory_result, :predicted_next, 0.15}
  ]
  @diagnostic_components %{
    gnn: :placeholder,
    vae: :placeholder,
    sequence: :heuristic,
    pagerank: :trust_routing
  }
  @component_statuses [
    :contributing,
    :untrained,
    :untrained_selected_experts,
    :missing_expert_selection,
    :missing_model_state,
    :missing_output,
    :invalid_output,
    # Trained, but not on outcomes, while the outcome head gives the confidence.
    :not_outcome_trained
  ]

  # ── GenServer API ───────────────────────────────────────

  def start_link(opts \\ []) do
    GenServer.start_link(__MODULE__, opts, name: __MODULE__)
  end

  @impl true
  def init(opts) do
    source = SourceStore.current()
    raw_persisted = safe_load_persisted(source)
    persisted = qualified_snapshots(raw_persisted, source)

    state = %__MODULE__{
      source_store: source,
      named_networks: Keyword.get(opts, :named_networks, Persistence.default_networks()),
      blackboard: Keyword.get(opts, :blackboard, Blackboard),
      trust_graph: GraphOfTrust.build_from_store(source),
      moe: hydrate_moe(MixtureOfExperts.init(), persisted),
      lsm: LiquidStateMachine.init(),
      esn: EchoStateNetwork.init(),
      rbf: hydrate_rbf(RadialNeuralNetwork.init(), persisted),
      # Never restored: it is rebuilt from the outcomes of this source, like trust.
      fix_outcome: FixOutcome.init()
    }

    # Sibling processes retain their own source identity. Validate the actual
    # cohort before attempting hydration; never relabel an existing A model B.
    state =
      case SourceStore.transact(state, source, fn ->
             ensure_cohort!(state)
             restore_named_networks!(state, persisted)
             ensure_cohort!(state)
             {:ok, state}
           end) do
        {:ok, :ok, ready} ->
          ready

        {:error, reason, incomplete} ->
          Logger.warning("Neural initialization refused: #{inspect(reason)}")
          # Even a retryable runtime outage cannot qualify a startup whose
          # complete peer hydration and final cohort check never finished.
          %{
            incomplete
            | source_status: :blocked,
              source_error: {:source_initialization_incomplete, reason}
          }
      end

    notes = [
      rbf_restore_note(state.rbf),
      moe_restore_note(state.moe, persisted),
      trust_rebuild_note(raw_persisted),
      new_networks_restore_note(persisted)
    ]

    Logger.info(
      "Neural Coordinator initialized: #{@network_count} networks, #{@phase_count} phases; " <>
        "source #{inspect(state.source_store)} is #{state.source_status}" <>
        Enum.join(notes, "")
    )

    {:ok, state}
  end

  # Raw snapshots remain on disk for diagnosis. Only the captured store's
  # explicitly bound model snapshots may be hydrated. Trust is always rebuilt.
  defp qualified_snapshots(raw, source) do
    Map.new(raw, fn {name, snapshot} ->
      qualified =
        case snapshot do
          {:ok, data} ->
            if SourceStore.snapshot_matches?(data, source), do: snapshot, else: :not_found

          _ ->
            :not_found
        end

      {name, qualified}
    end)
  end

  defp restore_named_networks!(state, persisted) do
    Enum.each([:gnn, :vae, :sequence], fn name ->
      case Map.get(persisted, name) do
        {:ok, data} ->
          SourceStore.call!(
            Map.fetch!(state.named_networks, name),
            {:restore, state.source_store, data}
          )

        _ ->
          :ok
      end
    end)
  end

  defp ensure_cohort!(state) do
    SourceStore.accept!(SourceStore.check(state, state.source_store))
    SourceStore.accept!(Persistence.collect_named(state.source_store, state.named_networks))

    identity =
      SourceStore.accept!(Blackboard.identity_source(state.source_store, state.blackboard))

    unless SourceStore.snapshot_matches?(identity, state.source_store) do
      raise SourceStore.Refusal,
        reason: {:cohort_source_mismatch, :blackboard, :unqualified_identity}
    end

    :ok
  end

  defp new_networks_restore_note(persisted) do
    restored =
      [:gnn, :vae, :sequence]
      |> Enum.filter(fn k ->
        case Map.get(persisted, k) do
          {:ok, data} when is_map(data) -> Map.get(data, "trained") == true
          _ -> false
        end
      end)

    case restored do
      [] -> ""
      list -> " (#{Enum.join(list, "/")} restored)"
    end
  end

  # Best-effort load of persisted neural state. Never raises: a missing or
  # malformed store must not crash the supervisor -- networks fall back to
  # init-defaults and are retrained by the first LearningScheduler cycle.
  defp safe_load_persisted(source) do
    Persistence.load_all(source)
  rescue
    e ->
      Logger.warning(
        "Neural Coordinator: persisted-state load failed (#{inspect(e)}); using defaults"
      )

      %{}
  end

  # RBF and MoE have explicit learned-state restoration below. Trust is
  # rebuilt from current qualified source at startup and every cycle;
  # ESN/LSM persistence remains summary-only by design.
  defp hydrate_rbf(default_rbf, %{rbf: {:ok, data}}) when is_map(data) do
    centers = Map.get(data, "centers", [])
    weights = Map.get(data, "output_weights", [])

    if data["trained"] == true and is_list(centers) and centers != [] and
         is_list(weights) and weights != [] do
      %{
        default_rbf
        | centers: centers,
          widths: Map.get(data, "widths", []),
          output_weights: weights,
          num_inputs: Map.get(data, "num_inputs", default_rbf.num_inputs),
          num_centers: Map.get(data, "num_centers", default_rbf.num_centers),
          trained: true,
          training_stats: Map.get(data, "training_stats", %{})
      }
    else
      default_rbf
    end
  rescue
    _ -> default_rbf
  end

  defp hydrate_rbf(default_rbf, _), do: default_rbf

  defp rbf_restore_note(%{trained: true}), do: " (RBF restored from persisted state)"
  defp rbf_restore_note(_), do: " (RBF cold; trains on first learning cycle)"

  # MoE hydration — gating_weights, expert_stats, and per-domain expert
  # weights (Persistence.save_moe serialises all three). Any decode
  # failure falls back to the freshly-init'd MoE rather than crashing
  # the supervisor — neural restore is best-effort.
  defp hydrate_moe(default_moe, %{moe: {:ok, data}}) when is_map(data) do
    gating =
      (Map.get(data, "gating_weights", []) || [])
      |> Enum.reduce(default_moe.gating_weights, fn entry, acc ->
        domain = atom_or(Map.get(entry, "domain"))
        weight = Map.get(entry, "weight")
        if domain && is_number(weight), do: Map.put(acc, domain, weight), else: acc
      end)

    expert_stats =
      (Map.get(data, "expert_stats", []) || [])
      |> Enum.reduce(default_moe.expert_stats, fn entry, acc ->
        domain = atom_or(Map.get(entry, "domain"))

        if domain do
          Map.put(acc, domain, %{
            activations: Map.get(entry, "activations", 0),
            correct: Map.get(entry, "correct", 0),
            total: Map.get(entry, "total", 0)
          })
        else
          acc
        end
      end)

    experts =
      (Map.get(data, "expert_weights", []) || [])
      |> Enum.reduce(default_moe.experts, fn entry, acc ->
        domain = atom_or(Map.get(entry, "domain"))
        weights = Map.get(entry, "weights")
        bias = Map.get(entry, "bias")

        if domain && is_list(weights) && is_number(bias) do
          case Map.get(acc, domain) do
            nil -> acc
            existing -> Map.put(acc, domain, %{existing | weights: weights, bias: bias})
          end
        else
          acc
        end
      end)

    last_trained =
      case Map.get(data, "last_trained") do
        nil ->
          default_moe.last_trained

        iso when is_binary(iso) ->
          case DateTime.from_iso8601(iso) do
            {:ok, dt, _} -> dt
            _ -> default_moe.last_trained
          end

        _ ->
          default_moe.last_trained
      end

    %{
      default_moe
      | gating_weights: gating,
        expert_stats: expert_stats,
        experts: experts,
        last_trained: last_trained
    }
  rescue
    _ -> default_moe
  end

  defp hydrate_moe(default_moe, _), do: default_moe

  defp moe_restore_note(moe, %{moe: {:ok, _}}) do
    trained_experts =
      moe.expert_stats
      |> Enum.count(fn {_d, s} -> s.total > 0 end)

    if trained_experts > 0,
      do: " (MoE restored: #{trained_experts} expert(s) with training history)",
      else: ""
  end

  defp moe_restore_note(_moe, _), do: ""

  # Every trust snapshot is diagnostic-only, including current-version
  # snapshots. A version label cannot authenticate old scores or bind them
  # to the current source. Invalidating all cached scores also prevents a
  # rollback to the legacy model from being reintroduced on restart.
  defp trust_rebuild_note(%{trust: {:ok, _data}}),
    do: " (persisted trust scores ignored; rebuilt from current qualified outcomes)"

  defp trust_rebuild_note(_), do: ""

  # Convert "domain_string" back to :domain_atom safely. Returns nil
  # if the atom doesn't already exist in the VM — defensive against
  # a persisted snapshot referencing an expert that's been retired.
  defp atom_or(s) when is_binary(s) do
    String.to_existing_atom(s)
  rescue
    ArgumentError -> nil
  end

  defp atom_or(s) when is_atom(s), do: s
  defp atom_or(_), do: nil

  # ── Public API ──────────────────────────────────────────

  @doc """
  Analyse a finding through all 8 networks using phased blackboard execution.

  Executes the 6-phase pipeline:
  1. RBF novelty detection
  2. PageRank + GNN (parallel)
  3. MoE domain routing
  4. ESN + LSM temporal (parallel)
  5. VAE interpretation clustering
  6. Sequence model choreography prediction

  Returns the complete reasoning trace from the blackboard, labelled with
  its source, or {:error, reason} when the lifecycle cannot serve this source.
  """
  def analyze(finding, server \\ __MODULE__) do
    GenServer.call(server, {:analyze, SourceStore.current(), finding}, 30_000)
  end

  @doc """
  Submit an outcome without waiting behind synchronous training.

  Captures the source and the currently observed local Coordinator PID. :ok
  means a volatile mailbox submission, not source admission, durable delivery
  or completed learning. Missing/dead/nonlocal targets return {:error, reason}.
  The captured source and actual peer cohort are checked when the event runs;
  execution refusal remains visible in status. A process exit can lose queued
  work, and this API does not claim a durable acknowledgement.
  """
  def record_outcome(finding, outcome, server \\ __MODULE__) do
    source = SourceStore.current()

    case GenServer.whereis(server) do
      pid when is_pid(pid) and node(pid) == node() ->
        if Process.alive?(pid) do
          send(pid, {:source_bound, source, {:outcome, finding, outcome}})
          :ok
        else
          {:error, :neural_unavailable}
        end

      _ ->
        {:error, :neural_unavailable}
    end
  end

  @doc """
  Get dispatch recommendation using blackboard-derived confidence.

  Unlike the old fixed-weight aggregation, confidence is derived from
  the complete reasoning trace across all 8 networks. Source refusals return
  {:error, reason}; they are not confidence or strategy recommendations.
  An optional third argument bounds the caller's wait in milliseconds; it
  does not cancel an analysis already executing in the Coordinator.
  """
  def dispatch_recommendation(finding, server \\ __MODULE__, timeout \\ 30_000) do
    GenServer.call(server, {:dispatch_rec, SourceStore.current(), finding}, timeout)
  end

  @doc "Return a current-source health map, or an explicit lifecycle refusal."
  def health_report(server \\ __MODULE__) do
    GenServer.call(server, {:health_report, SourceStore.current()})
  end

  @doc "Return current-source status or an explicit lifecycle refusal."
  def status(server \\ __MODULE__) do
    GenServer.call(server, {:status, SourceStore.current()})
  end

  @doc "Queue a learning cycle; :ok acknowledges admission, not completion."
  def force_cycle(server \\ __MODULE__) do
    GenServer.call(server, {:queue, SourceStore.current(), :force_cycle})
  end

  @doc "Get the number of networks in the coordinator."
  def network_count, do: @network_count

  @doc "Get the number of execution phases."
  def phase_count, do: @phase_count

  # ── GenServer Callbacks ─────────────────────────────────

  @impl true
  def handle_call({:status, source}, _from, state) do
    diagnostic_reply(state, source, fn -> {:ok, status_map(state)} end)
  end

  # Compatibility for existing diagnostic probes. New callers bind the
  # request when submitted; this probe still refuses a mismatched cohort.
  def handle_call(:status, from, state),
    do: handle_call({:status, SourceStore.current()}, from, state)

  @impl true
  def handle_call({:analyze, source, finding}, _from, state) do
    SourceStore.reply(state, source, fn ->
      ensure_cohort!(state)
      {trace, updated_state} = run_phased_analysis(finding, state)
      assessment = confidence_assessment(trace, updated_state)

      analysis = %{
        # Legacy fields for backward compatibility
        moe: trace_field(trace, :moe, :domain_confidence),
        rbf: trace_field(trace, :rbf, :novelty_result),
        lsm: trace_field(trace, :lsm, :temporal_result),
        esn: trace_field(trace, :esn, :trajectory_result),
        # New blackboard fields
        gnn: trace_field(trace, :gnn, :graph_metrics),
        vae: trace_field(trace, :vae, :interpretation),
        sequence: trace_field(trace, :sequence, :prediction),
        # Only locally trained components with valid outputs contribute.
        aggregated_confidence: assessment.confidence,
        confidence_readiness: assessment.readiness,
        is_novel: is_novel?(trace),
        # Blackboard metadata
        round: trace.round,
        phase_count: @phase_count,
        network_count: @network_count,
        architecture: :blackboard
      }

      {Map.merge(analysis, SourceStore.diagnostic(updated_state)), updated_state}
    end)
  end

  @impl true
  def handle_call({:dispatch_rec, source, finding}, _from, state) do
    SourceStore.reply(state, source, fn ->
      ensure_cohort!(state)
      {trace, updated_state} = run_phased_analysis(finding, state)

      assessment = confidence_assessment(trace, updated_state)
      confidence = assessment.confidence
      novel = is_novel?(trace)

      # Trust graph: find best bots
      trusted_bots = GraphOfTrust.trusted_bots(state.trust_graph)
      trusted_recipes = GraphOfTrust.trusted_recipes(state.trust_graph)

      raw_strategy =
        if confidence_ready?(assessment.readiness),
          do: raw_strategy(novel, confidence),
          else: :report_only

      # Local training bookkeeping cannot promote an autonomous capability.
      # Removing placeholder weights may raise the honest aggregate above 0.95;
      # keep that raw diagnostic while preserving an advisory review ceiling.
      advisory_strategy = if raw_strategy == :auto_execute, do: :review, else: raw_strategy
      advisory_clamped = advisory_strategy != raw_strategy

      # Annealing gate: clamp strategy based on recipe's outcome maturity.
      # A recipe with only 3 outcomes cannot reach :auto_execute regardless
      # of neural confidence -- it must accumulate evidence first.
      recipe_id =
        [Map.get(finding, "recipe_id"), Map.get(finding, "pattern_id"), Map.get(finding, "id")]
        |> Enum.find("unknown", fn id -> is_binary(id) and byte_size(id) > 0 end)

      strategy =
        Hypatia.OutcomeTracker.annealed_strategy_from_store(recipe_id, advisory_strategy, source)

      recommendation = %{
        strategy: strategy,
        raw_strategy: raw_strategy,
        confidence: confidence,
        confidence_readiness: assessment.readiness,
        preferred_bots: Enum.take(trusted_bots, 3),
        preferred_recipes: Enum.take(trusted_recipes, 5),
        is_novel: novel,
        reason:
          dispatch_reason(
            strategy,
            confidence,
            novel,
            novelty_untrained?(trace),
            advisory_clamped
          ),
        advisory_clamped: advisory_clamped,
        annealing_clamped: strategy != advisory_strategy,
        architecture: :blackboard,
        networks_consulted: @network_count
      }

      {Map.merge(recommendation, SourceStore.diagnostic(updated_state)), updated_state}
    end)
  end

  @impl true
  def handle_call({:health_report, source}, _from, state) do
    diagnostic_reply(state, source, fn -> health_map(state) end)
  end

  def handle_call(:health_report, from, state),
    do: handle_call({:health_report, SourceStore.current()}, from, state)

  def handle_call({:queue, source, event}, _from, state)
      when event == :force_cycle or
             (is_tuple(event) and tuple_size(event) == 3 and elem(event, 0) == :outcome) do
    SourceStore.reply(state, source, fn ->
      ensure_cohort!(state)
      send(self(), {:source_bound, source, event})
      {:ok, state}
    end)
  end

  def handle_call(_unbound_request, _from, state) do
    {:reply, {:error, :unbound_request}, SourceStore.refuse(state, :unbound_request)}
  end

  defp status_map(state) do
    status = %{
      networks: [
        :radial_neural_network,
        :graph_of_trust,
        :graph_neural_network,
        :mixture_of_experts,
        :echo_state_network,
        :liquid_state_machine,
        :variational_autoencoder,
        :sequence_model
      ],
      network_count: @network_count,
      phase_count: @phase_count,
      architecture: :blackboard,
      status: :running,
      cycle_count: state.cycle_count,
      total_rounds: state.total_rounds
    }

    Map.merge(status, SourceStore.diagnostic(state))
  end

  defp diagnostic_reply(state, source, report) do
    case SourceStore.transact(state, source, fn ->
           ensure_cohort!(state)
           {report.(), state}
         end) do
      {:ok, result, ready} ->
        {:reply, result, ready}

      {:error, reason, refused} ->
        details =
          Map.merge(SourceStore.diagnostic(refused), %{
            reason: reason,
            cycle_count: state.cycle_count
          })

        {:reply, {:error, {:neural_source_unavailable, details}}, refused}
    end
  end

  defp health_map(state) do
    report = %{
      architecture: :blackboard,
      network_count: @network_count,
      phase_count: @phase_count,
      # Original 5 networks (stateful)
      trust_graph: %{
        nodes: map_size(state.trust_graph.nodes),
        edges: length(state.trust_graph.edges),
        repos_needing_attention: length(GraphOfTrust.repos_needing_attention(state.trust_graph))
      },
      moe: %{
        utilization: MixtureOfExperts.expert_utilization(state.moe),
        last_trained: state.moe.last_trained
      },
      lsm: LiquidStateMachine.temporal_summary(state.lsm),
      esn: %{
        accuracy: EchoStateNetwork.accuracy_report(state.esn),
        drift: EchoStateNetwork.detect_drift(state.esn),
        trained: state.esn.trained
      },
      rbf: %{
        trained: state.rbf.trained,
        training_stats: state.rbf.training_stats,
        outcome_head: Map.take(state.fix_outcome, [:trained, :reason, :provenance])
      },
      # Actual cohort identity has already passed ensure_cohort!/1.
      gnn: %{alive: process_alive?(state.named_networks.gnn)},
      vae: %{alive: process_alive?(state.named_networks.vae)},
      sequence_model: %{alive: process_alive?(state.named_networks.sequence)},
      # Blackboard health
      blackboard: %{alive: process_alive?(state.blackboard)},
      # Lifecycle
      cycle_count: state.cycle_count,
      last_cycle: state.last_cycle,
      total_rounds: state.total_rounds
    }

    Map.merge(report, SourceStore.diagnostic(state))
  end

  @impl true
  def handle_info({:source_bound, source, event}, state) do
    SourceStore.noreply(state, source, fn ->
      ensure_cohort!(state)
      updated = apply_event(event, state)
      ensure_cohort!(updated)
      {:ok, updated}
    end)
  end

  def handle_info(_unbound_message, state) do
    Logger.warning("Neural coordinator refused an unbound message")
    {:noreply, SourceStore.refuse(state, :unbound_request)}
  end

  @impl true
  def handle_cast(_unbound_message, state) do
    Logger.warning("Neural coordinator refused an unbound cast")
    {:noreply, SourceStore.refuse(state, :unbound_request)}
  end

  defp apply_event({:outcome, finding, outcome}, state) do
    # Update MoE
    atom_outcome =
      case outcome do
        "success" -> :success
        "failure" -> :failure
        "false_positive" -> :failure
        _ -> :failure
      end

    updated_moe = MixtureOfExperts.train(state.moe, finding, atom_outcome)

    # Process through LSM as temporal event
    event = Map.put(finding, "outcome", outcome)
    updated_lsm = LiquidStateMachine.process_event(state.lsm, event)

    # Feed confidence to ESN
    {confidence, _} = MixtureOfExperts.predict(updated_moe, finding)
    {_pred, updated_esn} = EchoStateNetwork.step(state.esn, confidence)

    # Feed decision to sequence model for trace learning
    SourceStore.call!(state.named_networks.sequence, {
      :observe,
      state.source_store,
      %{finding: finding, outcome: outcome, confidence: confidence}
    })

    %{state | moe: updated_moe, lsm: updated_lsm, esn: updated_esn}
  end

  defp apply_event(:force_cycle, state) do
    cycle = state.cycle_count + 1
    Logger.info("Neural Coordinator: forcing learning cycle ##{cycle}")

    # Rebuild trust graph from latest data
    updated_graph = GraphOfTrust.build_from_store(state.source_store)

    # M9 — Strategy selection for ESN rebalancing. Three operational
    # modes, configurable via :hypatia, :neural_rebalance_strategy:
    #   :a       — uniform random dips (Strategy A, the historical default)
    #   :b       — structured adversarial patterns (Strategy B)
    #   :c       — corpus-grounded dips from real failure history (Strategy C)
    #   :rotate  — cycles A → B → C → A across consecutive cycles, so the
    #              ESN sees a diverse training distribution rather than
    #              one fixed augmentation style.
    rebalance_strategy = resolve_rebalance_strategy(cycle)

    Logger.debug(
      "Neural Coordinator: cycle #{cycle} ESN rebalance strategy = #{rebalance_strategy}"
    )

    # Train ESN on accumulated confidence trajectories
    trained_esn =
      Hypatia.Neural.TrainingPipeline.train_esn(
        state.esn,
        rebalance_strategy: rebalance_strategy,
        data_path: state.source_store
      )

    # Train RBF on pattern registry data
    trained_rbf =
      Hypatia.Neural.TrainingPipeline.train_rbf(state.rbf, data_path: state.source_store)

    updated_state = %{
      state
      | trust_graph: updated_graph,
        esn: trained_esn,
        rbf: trained_rbf,
        fix_outcome: train_fix_outcome(state),
        cycle_count: state.cycle_count + 1,
        last_cycle: DateTime.utc_now()
    }

    # Persist all neural states to flat files
    SourceStore.accept!(Persistence.save_all(updated_state))

    updated_state
  end

  defp train_fix_outcome(state) do
    head = FixOutcome.train_from_store(state.source_store, state.fix_outcome)

    if head.trained do
      Logger.info("Neural Coordinator: outcome head trained on #{inspect(head.provenance)}")
    else
      Logger.info("Neural Coordinator: outcome head untrained: #{inspect(head.reason)}")
    end

    head
  end

  # ── Phased Blackboard Execution ─────────────────────────

  @doc false
  defp run_phased_analysis(finding, state) do
    # Start a new blackboard round
    SourceStore.accept!(Blackboard.start_round_source(state.source_store, state.blackboard))

    # Write the input finding to the blackboard
    write_board!(state, :input, :finding, finding)

    # Phase 1: RBF (novelty detection) -- sequential, everything depends on this
    state = run_phase_1_rbf(finding, state)

    # Phase 2: PageRank + GNN (parallel) -- graph structure
    run_phase_2_graph(finding, state)

    # Phase 3: MoE (domain routing) -- reads novelty + trust
    state = run_phase_3_moe(finding, state)

    # Phase 4: ESN + LSM (parallel) -- temporal dynamics
    state = run_phase_4_temporal(finding, state)

    # Phase 5: VAE (interpretation clustering) -- reads everything
    run_phase_5_vae(finding, state)

    # Phase 6: Sequence model (choreography) -- reads everything
    run_phase_6_sequence(finding, state)

    # End the round and capture the reasoning trace
    trace = SourceStore.accept!(Blackboard.end_round_source(state.source_store, state.blackboard))

    updated_state = %{state | total_rounds: state.total_rounds + 1, last_round_trace: trace}
    {trace, updated_state}
  end

  # Phase 1: RBF novelty detection
  defp run_phase_1_rbf(finding, state) do
    feature_vec = RadialNeuralNetwork.finding_to_vector(finding)
    {rbf_output, rbf_confidence} = RadialNeuralNetwork.predict(state.rbf, feature_vec)
    novelty = RadialNeuralNetwork.detect_novelty(state.rbf, feature_vec)

    result = %{
      output: rbf_output,
      similarity: rbf_confidence,
      novelty: novelty,
      is_novel: novelty_flag(novelty)
    }

    # Once the outcome head is trained, it answers both questions of this phase:
    # is the finding like the ones with known outcomes, and did those fixes hold?
    result =
      case state.fix_outcome do
        %FixOutcome{trained: true} = head ->
          %{probability: held, is_novel: novel} = FixOutcome.predict(head, finding)
          Map.merge(result, %{fix_probability: held, is_novel: novel})

        _ ->
          result
      end

    write_board!(state, :rbf, :novelty_result, result)
    write_board!(state, :rbf, :novelty, %{score: rbf_confidence, status: novelty_status(novelty)})

    state
  end

  # Phase 2: PageRank + GNN (parallel)
  defp run_phase_2_graph(finding, state) do
    tasks = [
      guarded_task(fn ->
        # PageRank: trust-weighted routing
        trusted_bots = GraphOfTrust.trusted_bots(state.trust_graph)
        trusted_recipes = GraphOfTrust.trusted_recipes(state.trust_graph)

        trust_result = %{
          trusted_bots: Enum.take(trusted_bots, 5),
          trusted_recipes: Enum.take(trusted_recipes, 5),
          repos_needing_attention: length(GraphOfTrust.repos_needing_attention(state.trust_graph))
        }

        write_board!(state, :pagerank, :trust_result, trust_result)
      end),
      guarded_task(fn ->
        # GNN: agent interaction patterns (calls the GNN GenServer)
        SourceStore.call!(
          state.named_networks.gnn,
          {:analyse, state.source_store, finding, state.blackboard}
        )
      end)
    ]

    # Await both parallel tasks (5s timeout each)
    tasks |> Task.await_many(5_000) |> Enum.each(&SourceStore.accept!/1)
    :ok
  end

  # Phase 3: MoE domain routing
  defp run_phase_3_moe(finding, state) do
    {moe_confidence, experts} = MixtureOfExperts.predict(state.moe, finding)

    domain_result = %{
      confidence: moe_confidence,
      experts: experts,
      top_domain: List.first(experts)
    }

    write_board!(state, :moe, :domain_confidence, domain_result)
    state
  end

  # Phase 4: ESN + LSM (parallel)
  defp run_phase_4_temporal(finding, state) do
    # Read MoE confidence from blackboard for ESN input
    moe_confidence =
      case Blackboard.read_source(state.source_store, :moe, :domain_confidence, state.blackboard) do
        {:ok, %{confidence: c}} -> c
        :not_found -> 0.5
        error -> SourceStore.accept!(error)
      end

    # Run ESN and LSM in parallel, but we need the updated state back
    esn_task =
      guarded_task(fn ->
        {esn_pred, updated_esn} = EchoStateNetwork.step(state.esn, moe_confidence)
        drift = EchoStateNetwork.detect_drift(updated_esn)

        trajectory_result = %{
          predicted_next: esn_pred,
          drift: drift,
          input_confidence: moe_confidence
        }

        write_board!(state, :esn, :trajectory_result, trajectory_result)
        updated_esn
      end)

    lsm_task =
      guarded_task(fn ->
        updated_lsm = LiquidStateMachine.process_event(state.lsm, finding)
        {lsm_score, lsm_status} = LiquidStateMachine.predict(updated_lsm)
        anomalies = LiquidStateMachine.detect_anomalies(updated_lsm)

        temporal_result = %{
          score: lsm_score,
          status: lsm_status,
          anomaly_count: length(anomalies)
        }

        write_board!(state, :lsm, :temporal_result, temporal_result)
        updated_lsm
      end)

    updated_esn = SourceStore.accept!(Task.await(esn_task, 5_000))
    updated_lsm = SourceStore.accept!(Task.await(lsm_task, 5_000))

    %{state | esn: updated_esn, lsm: updated_lsm}
  end

  # Named models receive both the captured source and this cohort's board.
  defp run_phase_5_vae(finding, state) do
    SourceStore.call!(
      state.named_networks.vae,
      {:cluster, state.source_store, finding, state.blackboard}
    )
  end

  defp run_phase_6_sequence(finding, state) do
    SourceStore.call!(
      state.named_networks.sequence,
      {:predict, state.source_store, finding, state.blackboard}
    )
  end

  defp write_board!(state, network, key, value) do
    SourceStore.accept!(
      Blackboard.write_source(state.source_store, network, key, value, state.blackboard)
    )
  end

  # Preserve parallel phases while returning task failures to the lifecycle
  # guard. A failed peer must not disappear from an otherwise accepted trace.
  defp guarded_task(operation) do
    Task.async(fn ->
      try do
        {:ok, operation.()}
      rescue
        error in SourceStore.Refusal -> {:error, error.reason}
        error -> {:error, {:neural_task_failed, Exception.message(error)}}
      catch
        :exit, reason -> {:error, {:neural_task_unavailable, reason}}
      end
    end)
  end

  # ── Confidence Derivation ───────────────────────────────

  @doc false
  # Legacy trace-only callers cannot establish model state. Production uses
  # confidence_assessment/2 after SourceStore and cohort checks, in the server.
  def derive_confidence(trace, state \\ nil), do: confidence_assessment(trace, state).confidence

  @doc false
  def confidence_assessment(trace, state) do
    networks =
      case trace do
        %{networks: networks} when is_map(networks) -> networks
        _ -> %{}
      end

    selected = components_for(networks, state)

    contributions =
      Enum.map(selected, fn {network, entry, field, weight} ->
        case confidence_result(networks, network, entry) do
          {:ok, _} when is_nil(field) ->
            {network, :not_outcome_trained, 0.0, 0.0}

          {:ok, result} ->
            case component_status(state, network, field, result) do
              :trained ->
                case Map.get(result, field) do
                  score when is_number(score) and score >= 0.0 and score <= 1.0 ->
                    {network, :contributing, score, weight}

                  _ ->
                    {network, :invalid_output, 0.0, 0.0}
                end

              status ->
                {network, status, 0.0, 0.0}
            end

          :missing ->
            {network, :missing_output, 0.0, 0.0}
        end
      end)

    total_weight = Enum.reduce(contributions, 0.0, fn {_, _, _, weight}, acc -> acc + weight end)

    weighted_sum =
      Enum.reduce(contributions, 0.0, fn {_, _, score, weight}, acc -> acc + score * weight end)

    contributors = for {network, :contributing, _, _} <- contributions, do: network

    components =
      contributions
      |> Map.new(fn {network, status, _, _} -> {network, status} end)
      |> Map.merge(@diagnostic_components)

    %{
      confidence: if(total_weight > 0.0, do: weighted_sum / total_weight, else: 0.5),
      readiness: %{
        scope: :local_training_state,
        ready: contributors != [],
        contributing_models: contributors,
        confidence_source: confidence_source(selected),
        components: components
      }
    }
  end

  # The outcome head estimates what the confidence is compared with: does the fix
  # hold? The other scores (a distance, an anomaly score, a forecast of their own
  # mean) do not, so they are not averaged into it. Both the head in this state
  # and its output in this round are needed; a label in a trace is not enough.
  defp components_for(networks, %__MODULE__{fix_outcome: %FixOutcome{trained: true}}) do
    case confidence_result(networks, :rbf, :novelty_result) do
      {:ok, %{fix_probability: _}} ->
        Enum.map(@confidence_components, fn
          {:rbf, entry, _, weight} -> {:rbf, entry, :fix_probability, weight}
          {network, entry, _, weight} -> {network, entry, nil, weight}
        end)

      _ ->
        @confidence_components
    end
  end

  defp components_for(_networks, _state), do: @confidence_components

  defp confidence_source(selected) do
    if Enum.any?(selected, &(elem(&1, 2) == :fix_probability)),
      do: :fix_outcome,
      else: :local_training_mean
  end

  @doc false
  # Recognize the complete local bookkeeping contract, not a proof of training
  # data, calibration or operational qualification. A bare ready/trained label
  # is insufficient. This does not authenticate an arbitrary caller's map.
  def confidence_ready?(%{
        scope: :local_training_state,
        ready: true,
        contributing_models: contributors,
        components: components
      })
      when is_list(contributors) and is_map(components) do
    models = Enum.map(@confidence_components, &elem(&1, 0))
    recorded = Enum.filter(models, &(Map.get(components, &1) == :contributing))

    contributors != [] and Enum.uniq(contributors) == contributors and
      Enum.sort(contributors) == Enum.sort(recorded) and
      Enum.all?(models, &(Map.get(components, &1) in @component_statuses)) and
      Enum.all?(@diagnostic_components, fn {network, kind} ->
        Map.get(components, network) == kind
      end)
  end

  def confidence_ready?(_missing_or_unready), do: false

  defp confidence_result(networks, network, entry) do
    case Map.get(networks, network) do
      entries when is_list(entries) ->
        Enum.find_value(entries, :missing, fn
          %{key: ^entry, value: result} when is_map(result) -> {:ok, result}
          _ -> nil
        end)

      _ ->
        :missing
    end
  end

  # `components_for/2` chose this field because the head in this state is trained.
  defp component_status(_state, :rbf, :fix_probability, _result), do: :trained

  defp component_status(state, network, _field, result),
    do: training_status(state, network, result)

  # Every expert used for this prediction must have local training history.
  # Training a different expert does not qualify the selected default experts.
  defp training_status(
         %__MODULE__{moe: %MixtureOfExperts{last_trained: %DateTime{}} = moe},
         :moe,
         %{experts: [_ | _] = experts}
       )
       when is_map(moe.experts) and is_map(moe.expert_stats) do
    if Enum.uniq(experts) == experts and
         Enum.all?(experts, fn domain ->
           Map.has_key?(moe.experts, domain) and
             match?(
               %{total: total} when is_integer(total) and total > 0,
               moe.expert_stats[domain]
             )
         end),
       do: :trained,
       else: :untrained_selected_experts
  end

  defp training_status(%__MODULE__{moe: %MixtureOfExperts{}}, :moe, %{experts: [_ | _]}),
    do: :untrained

  defp training_status(%__MODULE__{moe: %MixtureOfExperts{}}, :moe, _),
    do: :missing_expert_selection

  defp training_status(%__MODULE__{} = state, network, _) when network in [:rbf, :lsm, :esn] do
    module =
      case network do
        :rbf -> RadialNeuralNetwork
        :lsm -> LiquidStateMachine
        :esn -> EchoStateNetwork
      end

    case Map.get(state, network) do
      %{__struct__: ^module, trained: true} -> :trained
      %{__struct__: ^module, trained: false} -> :untrained
      _ -> :missing_model_state
    end
  end

  defp training_status(_missing_state, _network, _result), do: :missing_model_state

  defp is_novel?(trace) do
    case Map.get(trace.networks || %{}, :rbf) do
      entries when is_list(entries) ->
        case Enum.find(entries, fn e -> e.key == :novelty_result end) do
          %{value: %{is_novel: true}} -> true
          _ -> false
        end

      _ ->
        false
    end
  end

  @doc false
  # Does the finding count as novel? An untrained network cannot say that a finding
  # is known, so it counts as novel: until the novelty network is trained, each
  # finding is held at report_only (fail closed; design of 2026-11-14 on merge
  # honesty, decision 5). The board status below stays :unknown, so a reader can
  # tell "untrained" from "novel by distance".
  def novelty_flag({:novel, _}), do: true
  def novelty_flag(:untrained), do: true
  def novelty_flag(_known_or_other), do: false

  @doc false
  # The strategy that confidence and novelty give, before the annealing gate.
  # A novel finding is report_only whatever its confidence.
  def raw_strategy(true, _confidence), do: :report_only

  def raw_strategy(false, confidence) do
    cond do
      confidence >= 0.95 -> :auto_execute
      confidence >= 0.85 -> :review
      true -> :report_only
    end
  end

  defp novelty_untrained?(trace) do
    case Map.get(trace.networks || %{}, :rbf) do
      entries when is_list(entries) ->
        case Enum.find(entries, fn e -> e.key == :novelty_result end) do
          %{value: %{novelty: :untrained}} -> true
          _ -> false
        end

      _ ->
        false
    end
  end

  @doc false
  def novelty_status(novelty) do
    case novelty do
      {:novel, _} -> :novel
      {:known, _} -> :known
      :untrained -> :unknown
      _ -> :unknown
    end
  end

  defp dispatch_reason(strategy, confidence, novel, untrained?, advisory_clamped) do
    base =
      case strategy do
        :auto_execute -> "High confidence (#{Float.round(confidence, 3)})"
        :review -> "Confidence (#{Float.round(confidence, 3)}), needs human review"
        :report_only -> "Confidence (#{Float.round(confidence, 3)}), report only"
      end

    cond do
      untrained? ->
        base <> "; novelty network untrained, finding held as novel (fail closed) at report_only"

      novel ->
        base <> "; NOVEL finding forced to report_only"

      advisory_clamped ->
        base <> "; local training state is advisory and permits at most review"

      true ->
        base
    end
  end

  defp process_alive?(module) do
    case GenServer.whereis(module) do
      nil -> false
      pid -> Process.alive?(pid)
    end
  end

  # ── Trace Field Extraction ──────────────────────────────

  defp trace_field(trace, network_key, entry_key) do
    case Map.get(trace.networks || %{}, network_key) do
      entries when is_list(entries) ->
        case Enum.find(entries, fn e -> e.key == entry_key end) do
          %{value: v} -> v
          nil -> nil
        end

      _ ->
        nil
    end
  end

  # ── M9: Rebalance strategy selection ─────────────────────────────────

  defp resolve_rebalance_strategy(cycle) do
    case Application.get_env(:hypatia, :neural_rebalance_strategy, :a) do
      :a -> :a
      :b -> :b
      :c -> :c
      :rotate -> Enum.at([:a, :b, :c], rem(cycle - 1, 3))
      other when is_binary(other) -> resolve_rebalance_strategy_str(other, cycle)
      _ -> :a
    end
  end

  defp resolve_rebalance_strategy_str("a", _cycle), do: :a
  defp resolve_rebalance_strategy_str("b", _cycle), do: :b
  defp resolve_rebalance_strategy_str("c", _cycle), do: :c

  defp resolve_rebalance_strategy_str("rotate", cycle),
    do: Enum.at([:a, :b, :c], rem(cycle - 1, 3))

  defp resolve_rebalance_strategy_str(_other, _cycle), do: :a
end
