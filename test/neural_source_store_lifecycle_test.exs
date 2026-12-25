# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
# Synthetic lifecycle controls: isolated real processes, no dispatch or actuator.
defmodule Hypatia.Neural.SourceStoreLifecycleTest do
  use ExUnit.Case, async: false

  alias Hypatia.{
    DispatchManifest,
    FleetDispatcher,
    LearningScheduler,
    OutcomeTracker,
    PatternAnalyzer,
    TriangleRouter
  }

  alias Hypatia.Diagnostics.Monitor
  alias Hypatia.Kin.Gate
  alias Hypatia.Watcher.AnomalyDetector

  alias Hypatia.Neural.{
    Blackboard,
    Coordinator,
    EchoStateNetwork,
    GraphOfTrust,
    LiquidStateMachine,
    Persistence,
    RadialNeuralNetwork,
    SourceStore,
    SequenceModel,
    TrainingPipeline
  }

  @finding %{
    "id" => "recipe-source-fixture",
    "recipe_id" => "recipe-source-fixture",
    "category" => "CommandInjection",
    "severity" => "High",
    "language" => "shell"
  }

  setup do
    original = Application.fetch_env!(:hypatia, :verisimdb_data_path)
    assert String.contains?(Path.expand(original), "/_build/test/verisim-data")

    root =
      Path.join(System.tmp_dir!(), "hypatia-model-source-#{System.unique_integer([:positive])}")

    first = Path.join(root, "first")
    second = Path.join(root, "second")

    for store <- [first, second], part <- ["outcomes", "recipes", "patterns", "scans"] do
      File.mkdir_p!(Path.join(store, part))
    end

    # Both timers can call the application-owned Coordinator. Suspend them
    # before any global-root override, and restore the root before resuming.
    for module <- [LearningScheduler, AnomalyDetector] do
      pid = Process.whereis(module)
      assert is_pid(pid)
      :ok = :sys.suspend(pid)

      on_exit(fn ->
        Application.put_env(:hypatia, :verisimdb_data_path, original)
        if Process.alive?(pid), do: :sys.resume(pid)
      end)
    end

    Application.put_env(:hypatia, :verisimdb_data_path, first)

    on_exit(fn ->
      Application.put_env(:hypatia, :verisimdb_data_path, original)
      File.rm_rf!(root)
    end)

    %{root: root, first: first, second: second, original: original}
  end

  test "source identity is an expanded pathname and never a content attestation", ctx do
    Application.put_env(:hypatia, :verisimdb_data_path, Path.join(ctx.first, "."))
    assert SourceStore.current() == ctx.first
    assert SourceStore.check(SourceStore.fields(), ctx.first) == :ok
    assert {:error, :unbound_source_store} = SourceStore.check(%{}, ctx.first)
    refute SourceStore.snapshot_matches?(%{"source_store" => ctx.first}, ctx.first)
    assert {:error, :unbound_source_store} = Persistence.save_all(nil)
    refute File.exists?(Path.join(ctx.first, "neural-states"))
  end

  test "an in-flight root change refuses the updated model and latches the original source",
       ctx do
    state = Map.merge(SourceStore.fields(), %{model: :original})

    assert {:error, {:source_store_changed, first, second}, blocked} =
             SourceStore.transact(state, ctx.first, fn ->
               Application.put_env(:hypatia, :verisimdb_data_path, ctx.second)
               {:ok, %{state | model: :uncommitted}}
             end)

    assert {first, second} == {ctx.first, ctx.second}
    assert blocked.model == :original
    assert blocked.source_store == ctx.first
    assert blocked.source_status == :blocked

    Application.put_env(:hypatia, :verisimdb_data_path, ctx.first)
    assert {:error, {:source_lifecycle_blocked, _}} = SourceStore.check(blocked, ctx.first)
    assert SourceStore.diagnostic(blocked).restart_required
  end

  test "an operation error is a refusal, not a successful transaction" do
    state = Map.merge(SourceStore.fields(), %{model: :original})

    assert {:error, :fixture_refusal, refused} =
             SourceStore.transact(state, state.source_store, fn ->
               {{:error, :fixture_refusal}, %{state | model: :uncommitted}}
             end)

    assert refused.model == :original
    assert refused.source_error == :fixture_refusal
  end

  # E0-24: an untrained novelty network cannot say that a finding is known, so each
  # finding counts as novel and is held at report_only (fail closed). The board status
  # stays :unknown, so "untrained" is not mistaken for "novel by distance".
  test "an untrained cohort counts every finding as novel and holds it at report_only", ctx do
    write_training_store(ctx.first)
    {server, _cohort} = coordinator()
    refute :sys.get_state(server).rbf.trained

    assert %{
             rbf: %{novelty: :untrained, is_novel: true},
             is_novel: true,
             aggregated_confidence: 0.5,
             confidence_readiness: %{scope: :local_training_state, ready: false} = readiness
           } =
             Coordinator.analyze(@finding, server)

    assert readiness.contributing_models == []
    assert readiness.components.sequence == :heuristic
    assert readiness.components.gnn == :placeholder

    assert %{
             is_novel: true,
             strategy: :report_only,
             raw_strategy: :report_only,
             confidence_readiness: %{ready: false},
             reason: reason
           } = Coordinator.dispatch_recommendation(@finding, server)

    assert reason =~ "untrained"
  end

  test "once the novelty network is trained, a finding it knows is not held as novel", ctx do
    write_training_store(ctx.first)
    {server, _cohort} = coordinator()
    assert :ok = Coordinator.force_cycle(server)
    assert {:ok, %{cycle_count: 1}} = barrier(server, ctx.first)
    assert :sys.get_state(server).rbf.trained

    analysis = Coordinator.analyze(@finding, server)
    assert analysis.rbf.novelty != :untrained
    assert analysis.is_novel == match?({:novel, _}, analysis.rbf.novelty)
    assert Coordinator.confidence_ready?(analysis.confidence_readiness)
    assert :rbf in analysis.confidence_readiness.contributing_models
    assert :esn in analysis.confidence_readiness.contributing_models
    refute :lsm in analysis.confidence_readiness.contributing_models
    refute :gnn in analysis.confidence_readiness.contributing_models
    refute :vae in analysis.confidence_readiness.contributing_models
    refute :sequence in analysis.confidence_readiness.contributing_models

    rec = Coordinator.dispatch_recommendation(@finding, server)
    refute rec.reason =~ "untrained"
    assert Coordinator.confidence_ready?(rec.confidence_readiness)
  end

  test "an actual ready cohort can analyze, train and persist its own source", ctx do
    write_training_store(ctx.first)
    {server, _cohort} = coordinator()

    assert %{source_store: source, source_status: :ready, network_count: 8} =
             Coordinator.analyze(@finding, server)

    assert source == ctx.first
    assert :ok = Coordinator.force_cycle(server)
    assert {:ok, %{cycle_count: 1}} = barrier(server, ctx.first)

    state = :sys.get_state(server)
    assert state.esn.trained
    assert state.rbf.trained
    assert state.source_store == ctx.first

    snapshots = Persistence.load_all(ctx.first)
    assert map_size(snapshots) == 8

    for {_name, snapshot} <- snapshots do
      assert {:ok, data} = snapshot
      assert SourceStore.snapshot_matches?(data, ctx.first)
    end

    refute File.exists?(Path.join(ctx.second, "neural-states"))
  end

  test "a mature recipe and high learned similarity remain advisory through actual composition",
       ctx do
    write_training_store(ctx.first)
    {server, _cohort} = coordinator()

    # Fit the real RBF on a bounded synthetic fixture at this finding. The
    # resulting similarity is high, but is not a calibration/evaluation receipt.
    vector = RadialNeuralNetwork.finding_to_vector(@finding)

    rbf =
      RadialNeuralNetwork.init(num_centers: 1)
      |> RadialNeuralNetwork.train(List.duplicate(vector, 5), List.duplicate(1.0, 5))

    assert rbf.trained
    :sys.replace_state(server, fn state -> %{state | rbf: rbf} end)

    # Confirm this is the boundary where the existing maturity gate alone
    # would permit auto execution; do not manufacture a pre-clamped reply.
    assert OutcomeTracker.annealed_strategy_from_store(
             @finding["recipe_id"],
             :auto_execute,
             ctx.first
           ) == :auto_execute

    rec = Coordinator.dispatch_recommendation(@finding, server)
    assert_in_delta rec.confidence, 1.0, 1.0e-12
    assert rec.raw_strategy == :auto_execute
    assert rec.strategy == :review
    assert rec.advisory_clamped
    refute rec.annealing_clamped
    assert rec.confidence_readiness.contributing_models == [:rbf]
    assert rec.reason =~ "local training state is advisory"

    action = {:eliminate, %{"id" => @finding["recipe_id"], "confidence" => 0.99}, @finding}

    # The consumer independently retains the ceiling even if a legacy or
    # relabelled reply tries to turn the honest raw strategy into authority.
    for recommendation <- [rec, %{rec | strategy: :auto_execute, advisory_clamped: false}] do
      assert {:eliminate, recipe, _} =
               PatternAnalyzer.apply_neural_recommendation(action, recommendation)

      assert recipe["confidence"] == 0.94
      assert recipe["neural_prior_confidence"] == 0.99
      assert recipe["neural_confidence_ready"]
      assert TriangleRouter.dispatch_strategy(recipe["confidence"]) == :review
    end

    # A missing maturity history still restricts further. Its clamp remains
    # distinguishable from the independent advisory ceiling.
    File.write!(Path.join([ctx.first, "outcomes", "fixture.jsonl"]), "")
    immature = Coordinator.dispatch_recommendation(@finding, server)
    assert immature.raw_strategy == :auto_execute
    assert immature.strategy == :report_only
    assert immature.advisory_clamped
    assert immature.annealing_clamped
    assert {:control, _} = PatternAnalyzer.apply_neural_recommendation(action, immature)
  end

  # The outcome head of the RBF network. The rows are controlled inputs: the fix
  # holds in shell files and never in workflow files.
  test "with rescan truth in the store, the outcome head decides and its decision is on record",
       ctx do
    write_training_store(ctx.first)
    recipe = @finding["recipe_id"]
    describe = &"Hardcoded temporary path without mktemp in #{&1}"

    rows =
      for i <- 1..150, {ext, verdict} <- [{".sh", "verified"}, {".yml", "no_op"}] do
        %{
          "recipe_id" => recipe,
          "category" => "PathTraversal",
          "severity" => "Medium",
          "description" => describe.("scripts/job#{i}#{ext}"),
          "verdict" => verdict,
          "part" => "train"
        }
      end

    File.mkdir_p!(Path.join(ctx.first, "replay"))

    File.write!(
      Path.join(ctx.first, "replay/fixture.jsonl"),
      Enum.map(rows, &[Jason.encode!(&1), "\n"])
    )

    {server, _cohort} = coordinator()

    action = fn file ->
      {:eliminate, %{"id" => recipe, "confidence" => 0.90},
       %{
         "id" => "PA016-fixture",
         "category" => "PathTraversal",
         "severity" => "Medium",
         "description" => describe.(file),
         "match_kind" => "category"
       }}
    end

    # Before the learning cycle no network knows an outcome, and the record says so.
    [{:control, held}] = PatternAnalyzer.enhance_with_neural([action.("a.sh")], server)

    assert %{"from" => "review", "to" => "report_only", "cause" => "no_outcome_trained_network"} =
             held["neural_decision"]

    assert :ok = Coordinator.force_cycle(server)
    assert {:ok, %{cycle_count: 1}} = barrier(server, ctx.first)
    assert Coordinator.health_report(server).rbf.outcome_head.trained

    [shell, workflow] =
      PatternAnalyzer.enhance_with_neural([action.("b.sh"), action.("b.yml")], server)

    assert {:eliminate, kept, %{"neural_decision" => %{"cause" => "none", "to" => "review"}}} =
             shell

    assert kept["confidence"] == 0.90
    assert kept["neural_confidence"] > 0.9
    assert kept["neural_confidence_readiness"].contributing_models == [:rbf]
    assert kept["neural_confidence_readiness"].confidence_source == :fix_outcome
    # The networks that were not trained on outcomes are named and not averaged in.
    assert kept["neural_confidence_readiness"].components.esn == :not_outcome_trained

    assert {:control, dropped} = workflow

    assert %{
             "from" => "review",
             "to" => "report_only",
             "cause" => "fix_outcome_probability",
             "confidence" => low
           } = dropped["neural_decision"]

    assert low < 0.1

    # The manifest step carries the record.
    assert {:ok, [_, step]} = DispatchManifest.compile([shell, workflow])
    assert step["neural_decision"] == dropped["neural_decision"]

    # A head in a trace is not enough: the state of this coordinator must hold it.
    state = :sys.get_state(server)
    forged = %{networks: %{rbf: [%{key: :novelty_result, value: %{fix_probability: 0.99}}]}}
    untrained = %{state | fix_outcome: Hypatia.Neural.FixOutcome.init()}
    refute Coordinator.confidence_assessment(forged, untrained).confidence == 0.99
  end

  # E0-23: the autoencoder encodes nothing yet (an all-zero latent, cluster 0). Its
  # result says so, and the coordinator gives it no weight in the derived confidence.
  test "the autoencoder's result is marked as a placeholder", ctx do
    write_training_store(ctx.first)
    {server, _cohort} = coordinator()

    assert %{vae: %{placeholder: true, cluster_id: 0, latent: latent}} =
             Coordinator.analyze(@finding, server)

    assert Enum.all?(latent, &(&1 == 0.0))
  end

  test "running A cannot answer, learn or persist as empty B and cannot resume by switching back",
       ctx do
    write_training_store(ctx.first)
    {server, _cohort} = coordinator()
    assert :ok = Coordinator.force_cycle(server)
    assert {:ok, %{cycle_count: 1}} = barrier(server, ctx.first)
    before = :sys.get_state(server)
    old_files = snapshot_bytes(ctx.first)
    Application.put_env(:hypatia, :verisimdb_data_path, ctx.second)

    assert {:error, _} = Coordinator.analyze(@finding, server)
    assert {:error, _} = Coordinator.dispatch_recommendation(@finding, server)
    assert {:error, _} = Coordinator.force_cycle(server)
    # Submission cannot certify a busy lifecycle; the following status barrier
    # observes the actual execution refusal before checking model preservation.
    assert :ok = Coordinator.record_outcome(@finding, "success", server)
    assert {:error, {:neural_source_unavailable, details}} = Coordinator.status(server)
    assert details.source_store == ctx.first
    assert details.current_store == ctx.second
    assert details.restart_required
    assert {:error, _} = Coordinator.health_report(server)
    assert {:error, _} = Persistence.save_all(:sys.get_state(server))

    after_refusal = :sys.get_state(server)
    assert after_refusal.rbf == before.rbf
    assert after_refusal.esn == before.esn
    assert after_refusal.moe == before.moe
    assert after_refusal.cycle_count == before.cycle_count
    assert snapshot_bytes(ctx.first) == old_files
    refute File.exists?(Path.join(ctx.second, "neural-states"))

    Application.put_env(:hypatia, :verisimdb_data_path, ctx.first)
    assert {:error, _} = Coordinator.force_cycle(server)
    assert :sys.get_state(server).source_status == :blocked
  end

  test "fresh B refuses A peers while a fresh B cohort remains cold without B inputs", ctx do
    write_training_store(ctx.first)
    {first_server, first_cohort} = coordinator()
    assert :ok = Coordinator.force_cycle(first_server)
    assert {:ok, %{cycle_count: 1}} = barrier(first_server, ctx.first)
    first_files = snapshot_bytes(ctx.first)

    Application.put_env(:hypatia, :verisimdb_data_path, ctx.second)
    mismatched = start_coordinator(first_cohort)
    assert {:error, _} = Coordinator.force_cycle(mismatched)
    assert :sys.get_state(mismatched).source_status == :blocked
    refute File.exists?(Path.join(ctx.second, "neural-states"))

    {second_server, _cohort} = coordinator()

    assert %{source_status: :ready, rbf: %{trained: false}, esn: %{trained: false}} =
             Coordinator.health_report(second_server)

    assert :ok = Coordinator.force_cycle(second_server)
    assert {:ok, %{cycle_count: 1}} = barrier(second_server, ctx.second)
    second_state = :sys.get_state(second_server)
    refute second_state.rbf.trained
    refute second_state.esn.trained
    assert second_state.source_store == ctx.second
    assert snapshot_bytes(ctx.first) == first_files
    assert {:ok, persisted} = Persistence.load_all(ctx.second).rbf
    assert SourceStore.snapshot_matches?(persisted, ctx.second)
    refute persisted["trained"]
  end

  test "queued admission and execution use the same captured source", ctx do
    cohort = isolated_cohort()
    assert {:ok, state} = Coordinator.init(cohort)

    assert {:reply, :ok, admitted} =
             Coordinator.handle_call(
               {:queue, ctx.first, :force_cycle},
               {self(), make_ref()},
               state
             )

    assert_receive {:source_bound, source, :force_cycle} = queued
    assert source == ctx.first

    Application.put_env(:hypatia, :verisimdb_data_path, ctx.second)
    assert {:noreply, refused} = Coordinator.handle_info(queued, admitted)
    assert refused.cycle_count == 0
    assert refused.source_store == ctx.first
    assert refused.source_status == :blocked
    refute File.exists?(Path.join(ctx.first, "neural-states"))
    refute File.exists?(Path.join(ctx.second, "neural-states"))
  end

  test "a stale A request cannot be admitted by a fresh B lifecycle", ctx do
    Application.put_env(:hypatia, :verisimdb_data_path, ctx.second)
    {server, _cohort} = coordinator()

    assert {:error, {:request_source_mismatch, first, second}} =
             GenServer.call(server, {:queue, ctx.first, :force_cycle})

    assert {first, second} == {ctx.first, ctx.second}
    assert {:ok, %{cycle_count: 0, source_status: :ready}} = Coordinator.status(server)
    refute File.exists?(Path.join(ctx.second, "neural-states"))
  end

  test "named models refuse unbound and foreign restoration and expose a blocked lifecycle",
       ctx do
    cohort = isolated_cohort()

    for {_name, server} <- Keyword.fetch!(cohort, :named_networks) do
      assert {:ok, own} = GenServer.call(server, {:snapshot, ctx.first})
      assert :ok = GenServer.call(server, {:restore, ctx.first, own})

      assert {:error, :unbound_or_foreign_snapshot} =
               GenServer.call(server, {:restore, ctx.first, Map.delete(own, "source_schema")})

      assert {:error, :unbound_or_foreign_snapshot} =
               GenServer.call(
                 server,
                 {:restore, ctx.first, Map.put(own, "source_store", ctx.second)}
               )
    end

    Application.put_env(:hypatia, :verisimdb_data_path, ctx.second)

    for {_name, server} <- Keyword.fetch!(cohort, :named_networks) do
      diagnostic = GenServer.call(server, :get_state)
      assert diagnostic["source_store"] == ctx.first
      assert diagnostic["source_status"] == "blocked"
    end

    Application.put_env(:hypatia, :verisimdb_data_path, ctx.first)

    for {_name, server} <- Keyword.fetch!(cohort, :named_networks) do
      assert {:error, {:source_lifecycle_blocked, _}} =
               GenServer.call(server, {:snapshot, ctx.first})
    end
  end

  test "a temporary peer outage refuses the operation but permits a matching retry", ctx do
    name = __MODULE__.RecoverableSequence
    sequence = named_sequence(name)
    cohort = isolated_cohort(%{sequence: name})
    server = start_coordinator(cohort)
    before = :sys.get_state(server)
    GenServer.stop(sequence)

    assert {:error, {:cohort_source_mismatch, :sequence, {:process_unavailable, _}}} =
             Persistence.save_all(before)

    refute File.exists?(Path.join(ctx.first, "neural-states"))

    assert {:error, {:neural_source_unavailable, details}} = Coordinator.status(server)
    assert details.source_status == :ready
    refute details.restart_required
    refused = :sys.get_state(server)
    assert refused.moe == before.moe
    assert refused.esn == before.esn
    assert refused.rbf == before.rbf

    named_sequence(name)
    assert {:ok, %{source_status: :ready}} = Coordinator.status(server)
    assert :sys.get_state(server).source_error == nil
    assert :ok = Persistence.save_all(:sys.get_state(server))
    assert map_size(snapshot_bytes(ctx.first)) == 8
    refute File.exists?(Path.join(ctx.second, "neural-states"))
  end

  test "an unavailable peer during initialization stays blocked after the peer returns", ctx do
    name = __MODULE__.RecoverableSequence
    sequence = named_sequence(name)
    cohort = isolated_cohort(%{sequence: name})
    GenServer.stop(sequence)
    server = start_coordinator(cohort)

    assert %{source_status: :blocked, source_error: {:source_initialization_incomplete, _}} =
             :sys.get_state(server)

    named_sequence(name)
    networks = Keyword.fetch!(cohort, :named_networks)
    assert {:ok, _} = Persistence.collect_named(ctx.first, networks)
    assert {:error, _} = Coordinator.status(server)
    assert {:error, _} = Coordinator.force_cycle(server)
    assert :sys.get_state(server).source_status == :blocked
    refute File.exists?(Path.join(ctx.first, "neural-states"))

    fresh = start_coordinator(cohort)
    assert {:ok, %{source_status: :ready}} = Coordinator.status(fresh)
  end

  test "partial peer hydration cannot become ready after a generic restore failure", ctx do
    cohort = isolated_cohort()
    networks = Keyword.fetch!(cohort, :named_networks)
    assert {:ok, gnn} = GenServer.call(networks.gnn, {:snapshot, ctx.first})
    assert {:ok, vae} = GenServer.call(networks.vae, {:snapshot, ctx.first})
    embeddings = %{"fixture-agent" => [0.25]}

    write_json(
      Path.join([ctx.first, "neural-states", "gnn.json"]),
      Map.put(gnn, "node_embeddings", embeddings)
    )

    write_json(
      Path.join([ctx.first, "neural-states", "vae.json"]),
      Map.put(vae, "cluster_labels", 42)
    )

    before_files = snapshot_bytes(ctx.first)
    server = start_coordinator(cohort)

    assert %{
             source_status: :blocked,
             source_error: {:source_initialization_incomplete, {:neural_operation_failed, _}}
           } =
             :sys.get_state(server)

    assert {:ok, partially_restored} = GenServer.call(networks.gnn, {:snapshot, ctx.first})
    assert partially_restored["node_embeddings"] == embeddings
    assert {:ok, _} = Persistence.collect_named(ctx.first, networks)
    assert {:error, _} = Coordinator.analyze(@finding, server)
    assert {:error, _} = Coordinator.status(server)
    assert snapshot_bytes(ctx.first) == before_files
    refute File.exists?(Path.join(ctx.second, "neural-states"))
  end

  test "encoding failure cannot leave a partially collected bundle reported as saved", ctx do
    {server, _cohort} = coordinator()
    state = :sys.get_state(server)
    bad = %{state | rbf: %{state.rbf | training_stats: %{unencodable: fn -> :fixture end}}}
    assert {:error, _} = Persistence.save_all(bad)
    refute File.exists?(Path.join(ctx.first, "neural-states"))
  end

  test "a matching saved RBF is restorable but legacy and foreign bytes remain diagnostic", ctx do
    write_training_store(ctx.first)
    {server, _cohort} = coordinator()
    assert :ok = Coordinator.force_cycle(server)
    assert {:ok, %{cycle_count: 1}} = barrier(server, ctx.first)
    assert {:ok, bound} = Persistence.load_all(ctx.first).rbf
    assert bound["trained"]

    {restored, _cohort} = coordinator()
    assert :sys.get_state(restored).rbf.trained
    assert :sys.get_state(restored).rbf.output_weights == bound["output_weights"]

    restored_readiness = Coordinator.analyze(@finding, restored).confidence_readiness
    assert Coordinator.confidence_ready?(restored_readiness)
    assert :rbf in restored_readiness.contributing_models
    # ESN/LSM snapshots are summaries; a restart still leaves their actual
    # local readouts cold. A saved "trained" flag is not their runtime state.
    refute :esn in restored_readiness.contributing_models
    refute :lsm in restored_readiness.contributing_models

    for diagnostic <- [
          Map.drop(bound, ["source_schema", "source_store", "source_status"]),
          Map.put(bound, "source_store", ctx.second),
          Map.put(bound, "source_schema", 999)
        ] do
      path = Path.join([ctx.first, "neural-states", "rbf.json"])
      write_json(path, diagnostic)
      bytes = File.read!(path)
      {cold, _cohort} = coordinator()
      refute :sys.get_state(cold).rbf.trained
      refute Coordinator.analyze(@finding, cold).confidence_readiness.ready
      assert {:ok, ^diagnostic} = Persistence.load_all(ctx.first).rbf
      assert File.read!(path) == bytes
    end
  end

  test "an old A task cannot write into a new B blackboard", ctx do
    first_board = Keyword.fetch!(isolated_cohort(), :blackboard)
    assert {:ok, _} = Blackboard.start_round_source(ctx.first, first_board)
    assert :ok = Blackboard.write_source(ctx.first, :fixture, :value, :from_a, first_board)

    Application.put_env(:hypatia, :verisimdb_data_path, ctx.second)
    second_board = Keyword.fetch!(isolated_cohort(), :blackboard)
    assert {:ok, _} = Blackboard.start_round_source(ctx.second, second_board)

    assert {:error, {:request_source_mismatch, _, _}} =
             Blackboard.write_source(ctx.first, :fixture, :value, :from_a, second_board)

    assert :not_found = Blackboard.read_source(ctx.second, :fixture, :value, second_board)
    assert {:ok, %{entry_count: 0}} = Blackboard.snapshot_source(ctx.second, second_board)

    assert {:error, {:source_store_changed, _, _}} =
             Blackboard.write_source(ctx.first, :fixture, :value, :late, first_board)
  end

  test "raw unbound blackboard entries cannot enter a source-qualified trace", ctx do
    board = Keyword.fetch!(isolated_cohort(), :blackboard)
    assert {:ok, round} = Blackboard.start_round_source(ctx.first, board)
    table = :sys.get_state(board).table
    legacy = %{network: :fixture, key: :legacy, value: :unbound, round: round}
    :ets.insert(table, {{:fixture, :legacy}, legacy})

    assert {:error, :foreign_blackboard_entry} =
             Blackboard.read_source(ctx.first, :fixture, :legacy, board)

    assert {:error, :foreign_blackboard_entry} = Blackboard.snapshot_source(ctx.first, board)
    assert :sys.get_state(board).source_error == :foreign_blackboard_entry

    assert {:ok, _} = Blackboard.start_round_source(ctx.first, board)
    assert :ok = Blackboard.write_source(ctx.first, :fixture, :bound, :value, board)
    assert {:ok, %{entry_count: 1}} = Blackboard.snapshot_source(ctx.first, board)
  end

  test "captured training, trust language context and strategy reads cannot switch to B", ctx do
    write_training_store(ctx.first)

    write_json(Path.join([ctx.first, "scans", "fixture-repo.json"]), %{
      "primary_language" => "rust"
    })

    write_json(Path.join([ctx.second, "scans", "fixture-repo.json"]), %{
      "primary_language" => "elixir"
    })

    Application.put_env(:hypatia, :verisimdb_data_path, ctx.second)

    assert TrainingPipeline.build_esn_training_data() == []
    assert [%{count: 71}] = TrainingPipeline.build_esn_training_data(ctx.first)
    assert TrainingPipeline.build_rbf_training_data() == {[], []}
    assert {vectors, targets} = TrainingPipeline.build_rbf_training_data(ctx.first)
    assert length(vectors) == 5
    assert targets == List.duplicate(1.0, 5)
    assert GraphOfTrust.build().nodes == %{}
    pinned = GraphOfTrust.build_from_store(ctx.first)
    assert pinned.language_clusters[:systems] == ["fixture-repo"]
    assert GraphOfTrust.trust_score(pinned, "recipe-source-fixture") > 0.5

    assert OutcomeTracker.annealed_strategy_from_store(
             "recipe-source-fixture",
             :auto_execute,
             ctx.first
           ) ==
             :auto_execute

    assert OutcomeTracker.annealed_strategy_from_store(
             "recipe-source-fixture",
             :auto_execute,
             ctx.second
           ) ==
             :report_only

    refute File.exists?(Path.join(ctx.first, "annealing-states"))
    refute File.exists?(Path.join(ctx.second, "annealing-states"))
  end

  test "Kin requires a ready source assessment and preserves manual-review tiers", ctx do
    action = %{
      pattern_id: "recipe-source-fixture",
      dispatch_tier: :auto_execute,
      confidence: 0.99
    }

    ready = %{
      source_store: ctx.first,
      source_status: :ready,
      confidence: 0.99,
      strategy: :auto_execute,
      is_novel: false
    }

    assert :pass = Gate.neural_consensus(action, fn _ -> ready end)

    for result <- [
          {:error, :blocked},
          :unavailable,
          %{confidence: 0.99},
          %{ready | source_store: ctx.second},
          %{ready | source_status: :blocked},
          %{ready | confidence: 0.5},
          %{ready | confidence: -0.01},
          %{ready | confidence: 1.01},
          %{ready | confidence: "0.99"},
          %{ready | strategy: :review},
          %{ready | strategy: :report_only},
          %{ready | strategy: "auto_execute"},
          %{ready | strategy: nil},
          Map.delete(ready, :strategy),
          %{ready | is_novel: true},
          %{ready | is_novel: "false"},
          %{ready | is_novel: nil},
          Map.delete(ready, :is_novel)
        ] do
      assert {:hold, _} = Gate.neural_consensus(action, fn _ -> result end)
    end

    assert {:hold, _} = Gate.neural_consensus(action, fn _ -> raise "fixture failure" end)
    assert {:hold, _} = Gate.neural_consensus(action, fn _ -> exit(:fixture_unavailable) end)

    for tier <- [:review, :report_only] do
      assert :pass =
               Gate.neural_consensus(%{action | dispatch_tier: tier}, fn _ ->
                 flunk("manual tier must not invoke neural prediction")
               end)
    end
  end

  test "diagnostics and watcher refuse blocked, unbound and old-source reports", ctx do
    {server, _cohort} = coordinator()
    assert {:ok, status} = Coordinator.status(server)
    assert {:ok, {:neural, ^status}} = Monitor.classify_neural_status({:ok, status})
    report = Coordinator.health_report(server)
    signal = %{report | esn: %{trained: true, drift: :rising_drift}}
    assert {:rising_drift, true} = AnomalyDetector.source_esn_signal(signal)

    for result <- [
          {:error, :blocked},
          Map.delete(signal, :source_store),
          %{signal | source_status: :blocked},
          %{signal | source_store: ctx.second},
          %{signal | esn: %{trained: false, drift: :rising_drift}}
        ] do
      assert {:unavailable, false} = AnomalyDetector.source_esn_signal(result)
    end

    for result <- [
          nil,
          {:error, :blocked},
          {:ok, Map.delete(status, :source_store)},
          {:ok, %{status | source_status: :blocked}},
          {:ok, %{status | source_store: ctx.second}}
        ] do
      assert {:error, {:neural_source_unavailable, _}} = Monitor.classify_neural_status(result)
    end

    Application.put_env(:hypatia, :verisimdb_data_path, ctx.second)
    assert {:error, _} = Coordinator.health_report(server)
    assert {:error, _} = Monitor.classify_neural_status(Coordinator.status(server))
    assert Process.alive?(server)
    assert :sys.get_state(server).source_status == :blocked
  end

  test "diagnostics retains actual refusal tuples even when notification fails" do
    reason = {:neural_source_unavailable, %{source_status: :blocked}}
    components = [{:error, reason}, {:ok, {:fixture, %{dropped: 0, dispatched: 1}}}]
    state = %{components: [], failures: [], last_check: nil, recovery_attempts: %{}}
    observed = Monitor.record_observations(state, components)
    assert observed.components == components
    assert observed.failures == [{:failure, reason}]
    assert %DateTime{} = observed.last_check
    assert Monitor.source_lifecycle_failure?(reason)
    refute Monitor.source_lifecycle_failure?(:pipeline_crashed)

    assert Monitor.detect_failures([
             {:error, :pipeline_crashed},
             {:ok, {:fixture, %{dropped: 2, dispatched: 2}}},
             {:ok, {:fixture, %{buffered: 10, max_buffer: 10}}}
           ]) == [
             {:failure, :pipeline_crashed},
             {:failure, :high_error_rate},
             {:failure, :buffer_overflow}
           ]

    for notifier <- [
          fn _ -> raise "fixture notification failure" end,
          fn _ -> exit(:fixture_notification_exit) end
        ] do
      assert Monitor.finish_observations(observed, notifier, fn _, _ ->
               flunk("notification failure must not trigger recovery")
             end) == observed
    end

    observer = self()
    notify = fn failures -> send(observer, {:fixture_notification, failures}) end

    recover = fn failures, snapshot ->
      send(observer, {:fixture_recovery_pass, failures})
      snapshot
    end

    assert Monitor.finish_observations(observed, notify, recover) == observed
    assert_receive {:fixture_notification, [{:failure, ^reason}]}
    refute_received {:fixture_notification, _}
    refute_received {:fixture_recovery_pass, _}
    assert observed.recovery_attempts == %{}

    mixed = Monitor.record_observations(state, components ++ [{:error, :pipeline_crashed}])
    assert Monitor.finish_observations(mixed, notify, recover) == mixed

    assert_receive {:fixture_notification, [{:failure, ^reason}, {:failure, :pipeline_crashed}]}

    assert_receive {:fixture_recovery_pass, [{:failure, :pipeline_crashed}]}
    refute_received {:fixture_notification, _}
    refute_received {:fixture_recovery_pass, _}
  end

  test "a busy or unavailable actual coordinator is not reported as healthy", ctx do
    {server, _cohort} = coordinator()
    assert {:ok, {:neural, _}} = Monitor.check_neural(server)
    :ok = :sys.suspend(server)

    try do
      assert {:error, {:neural_source_unavailable, :busy_or_unverified}} =
               Monitor.check_neural(server, 1)
    after
      :sys.resume(server)
    end

    assert Process.alive?(server)
    Application.put_env(:hypatia, :verisimdb_data_path, ctx.second)
    assert {:error, {:neural_source_unavailable, _}} = Monitor.check_neural(server)
    GenServer.stop(server)
    assert {:error, :neural_crashed} = Monitor.check_neural(server)
    assert {:error, :neural_crashed} = Monitor.check_neural({:invalid_server, :fixture})
  end

  test "outcomes submit without waiting for a busy Coordinator and execute once", ctx do
    {server, cohort} = coordinator()
    before = :sys.get_state(server)

    assert {:queued, {:ok, %{source_status: :ready}}} =
             submit_while_suspended(server, ctx.first, fn -> :ok end)

    after_event = :sys.get_state(server)
    refute after_event.moe == before.moe
    assert length(after_event.lsm.history) == length(before.lsm.history) + 1
    sequence = Keyword.fetch!(cohort, :named_networks).sequence
    assert {:ok, snapshot} = GenServer.call(sequence, {:snapshot, ctx.first})

    assert [%{finding: @finding, outcome: "failure", confidence: confidence}] =
             snapshot["sequence_buffer"]

    assert is_number(confidence)
    refute File.exists?(Path.join(ctx.first, "neural-states"))
  end

  test "a submitted outcome rechecks its captured source before learning", ctx do
    {server, cohort} = coordinator()
    before = :sys.get_state(server)
    sequence = Keyword.fetch!(cohort, :named_networks).sequence
    sequence_before = :sys.get_state(sequence)

    assert {:queued, {:error, {:neural_source_unavailable, _}}} =
             submit_while_suspended(server, ctx.first, fn ->
               Application.put_env(:hypatia, :verisimdb_data_path, ctx.second)
             end)

    refused = :sys.get_state(server)
    assert refused.source_status == :blocked
    assert refused.source_store == ctx.first
    assert refused.moe == before.moe
    assert refused.lsm == before.lsm
    assert refused.esn == before.esn
    assert :sys.get_state(sequence) == sequence_before
    refute File.exists?(Path.join(ctx.first, "neural-states"))
    refute File.exists?(Path.join(ctx.second, "neural-states"))
  end

  test "Kin's default predictor holds before its outer review deadline", ctx do
    take_coordinator_name(ctx.original)

    # A prior cohort can stay blocked after another test restores the global
    # source. Reproduce that state with owned processes, not application peers.
    prior_cohort = isolated_cohort()
    prior = named_coordinator(prior_cohort)
    assert {:ok, %{source_status: :ready}} = barrier(prior, ctx.first)
    vae = Keyword.fetch!(prior_cohort, :named_networks).vae
    Application.put_env(:hypatia, :verisimdb_data_path, ctx.second)

    assert {:error, {:source_store_changed, first, second}} =
             GenServer.call(vae, {:snapshot, ctx.first})

    assert {first, second} == {ctx.first, ctx.second}
    Application.put_env(:hypatia, :verisimdb_data_path, ctx.first)

    assert {:error, {:neural_source_unavailable, %{source_status: :blocked}}} =
             barrier(prior, ctx.first)

    # The timeout fixture owns a fresh complete cohort under the production
    # name; an inherited application cohort is not a readiness precondition.
    stop_supervised!(Coordinator)
    server = named_coordinator(isolated_cohort())
    assert Process.whereis(Coordinator) == server
    assert {:ok, %{source_status: :ready}} = barrier(server, ctx.first)
    :ok = :sys.suspend(server)

    action = %{
      pattern_id: "recipe-source-fixture",
      dispatch_tier: :auto_execute,
      confidence: 0.99
    }

    task = Task.async(fn -> Gate.neural_consensus(action) end)

    result =
      try do
        Task.yield(task, 7_000)
      after
        if Process.alive?(task.pid), do: Task.shutdown(task, :brutal_kill)
        :sys.resume(server)
        # Drain the ordinary dispatch request while its source is still
        # selected; a system-state query would bypass this mailbox.
        assert {:ok, %{source_status: :ready}} = barrier(server, ctx.first)
      end

    assert {:ok, {:hold, reason}} = result
    assert reason =~ "assessment unavailable"
  end

  test "the supported recommendation API honors an explicit shorter wait", ctx do
    {server, _cohort} = coordinator()
    :ok = :sys.suspend(server)

    try do
      assert {:timeout, {GenServer, :call, _}} =
               catch_exit(Coordinator.dispatch_recommendation(@finding, server, 1))
    after
      :sys.resume(server)
    end

    assert {:ok, %{source_status: :ready}} = barrier(server, ctx.first)
  end

  test "Scheduler admission and asynchronous outcomes retain execution refusals", ctx do
    {server, _cohort} = coordinator()
    assert LearningScheduler.trigger_neural_cycle(server)
    assert {:ok, %{cycle_count: 1}} = barrier(server, ctx.first)
    assert :queued = FleetDispatcher.record_neural_outcome(@finding, "failure", server)
    assert {:ok, _} = barrier(server, ctx.first)
    before = :sys.get_state(server)

    Application.put_env(:hypatia, :verisimdb_data_path, ctx.second)
    refute LearningScheduler.trigger_neural_cycle(server)
    assert :queued = FleetDispatcher.record_neural_outcome(@finding, "success", server)
    assert {:error, _} = barrier(server, ctx.second)
    assert :sys.get_state(server).moe == before.moe
    assert :sys.get_state(server).cycle_count == before.cycle_count
    refute File.exists?(Path.join(ctx.second, "neural-states"))

    missing = spawn(fn -> :ok end)
    monitor = Process.monitor(missing)
    assert_receive {:DOWN, ^monitor, :process, ^missing, _}
    refute LearningScheduler.trigger_neural_cycle(missing)

    assert {:error, :neural_unavailable} =
             FleetDispatcher.record_neural_outcome(@finding, "failure", missing)
  end

  test "trust rejects missing, blank and nonstring subjects without partial positive edges" do
    valid = qualified_row()
    recipes = [%{"id" => "recipe-source-fixture"}]

    invalid =
      for field <- ["repo", "bot", "recipe_id"],
          value <- [nil, false, "", " \t\n", 42, [], %{}] do
        Map.put(valid, field, value)
      end

    invalid = invalid ++ Enum.map(["repo", "bot", "recipe_id"], &Map.delete(valid, &1))

    for row <- invalid do
      assert OutcomeTracker.qualified_outcome?(row)
      graph = GraphOfTrust.build([row], recipes)
      assert graph.edges == []
      assert graph.cross_repo_edges == []
      assert graph.nodes == %{"recipe-source-fixture" => :recipe}
      assert graph.trust_scores == %{"recipe-source-fixture" => 0.5}
    end

    graph = GraphOfTrust.build(invalid ++ [valid], recipes)
    assert length(graph.edges) == 3
    assert GraphOfTrust.trust_score(graph, "recipe-source-fixture") > 0.5
    refute Map.has_key?(graph.nodes, "unknown")
    assert valid == qualified_row()
  end

  test "canonical pattern is an explicit identity but cannot mask a malformed recipe_id" do
    canonical =
      qualified_row() |> Map.delete("recipe_id") |> Map.put("pattern", "recipe-source-fixture")

    recipes = [%{"id" => "recipe-source-fixture"}]
    assert length(GraphOfTrust.build([canonical], recipes).edges) == 3

    for bad <- ["", " ", 42, [], %{}] do
      graph = GraphOfTrust.build([Map.put(canonical, "recipe_id", bad)], recipes)
      assert graph.edges == []
      assert graph.trust_scores == %{"recipe-source-fixture" => 0.5}
    end
  end

  defp isolated_cohort(overrides \\ %{}) do
    networks =
      Map.new(Persistence.default_networks(), fn {name, module} ->
        {name, Map.get_lazy(overrides, name, fn -> isolated_process(module, []) end)}
      end)

    [named_networks: networks, blackboard: isolated_process(Blackboard, isolated: true)]
  end

  # Keep the application child and its state intact while the real default-name
  # API uses a test-supervised cohort. Register restoration before the handoff.
  defp take_coordinator_name(original_source) do
    original = Process.whereis(Coordinator)
    assert is_pid(original)

    on_exit(fn ->
      Application.put_env(:hypatia, :verisimdb_data_path, original_source)

      case Process.whereis(Coordinator) do
        ^original ->
          :ok

        other ->
          if is_pid(other) do
            :ok = :sys.resume(other)
            :ok = GenServer.stop(other, :normal, 5_000)
          end

          assert Process.register(original, Coordinator)
      end

      :ok = :sys.resume(original)
    end)

    :ok = :sys.suspend(original)
    assert Process.unregister(Coordinator)
  end

  defp named_coordinator(cohort) do
    start_supervised!(%{
      id: Coordinator,
      start: {GenServer, :start_link, [Coordinator, cohort, [name: Coordinator]]},
      restart: :temporary
    })
  end

  defp named_sequence(name) do
    start_supervised!(%{
      id: make_ref(),
      start: {GenServer, :start_link, [SequenceModel, [], [name: name]]},
      restart: :temporary
    })
  end

  defp submit_while_suspended(server, source, after_submission) do
    :ok = :sys.suspend(server)
    observer = self()
    reference = make_ref()

    task =
      Task.async(fn ->
        submitted = FleetDispatcher.record_neural_outcome(@finding, "failure", server)
        send(observer, {reference, submitted})
        # Same sender as the submitted event: this reply is an execution
        # barrier, not merely a read from another process that could race it.
        {submitted, barrier(server, source)}
      end)

    try do
      try do
        assert_receive {^reference, :queued}, 2_000
        after_submission.()
      after
        :sys.resume(server)
      end

      Task.await(task, 30_000)
    after
      if Process.alive?(task.pid), do: Task.shutdown(task, :brutal_kill)
    end
  end

  defp coordinator do
    cohort = isolated_cohort()
    {start_coordinator(cohort), cohort}
  end

  defp start_coordinator(cohort) do
    server = isolated_process(Coordinator, cohort)

    # Small real reservoirs bound test cost; model training still executes.
    :sys.replace_state(server, fn state ->
      %{
        state
        | esn: EchoStateNetwork.init(reservoir_size: 4, seed: 17),
          lsm: LiquidStateMachine.init(reservoir_size: 4, seed: 17)
      }
    end)

    server
  end

  defp isolated_process(module, opts) do
    start_supervised!(%{id: make_ref(), start: {GenServer, :start_link, [module, opts, []]}})
  end

  defp barrier(server, source), do: GenServer.call(server, {:status, source}, 30_000)

  defp qualified_row do
    %{
      "recipe_id" => "recipe-source-fixture",
      "repo" => "fixture-repo",
      "bot" => "fixture-bot",
      "outcome" => "success",
      "verification" => "verified",
      "timestamp" => "2026-11-04T00:00:00Z"
    }
  end

  defp write_training_store(root) do
    write_json(Path.join([root, "recipes", "fixture.json"]), %{"id" => "recipe-source-fixture"})
    rows = List.duplicate(qualified_row(), 71)

    File.write!(
      Path.join([root, "outcomes", "fixture.jsonl"]),
      Enum.map_join(rows, "", &(Jason.encode!(&1) <> "\n"))
    )

    patterns =
      for index <- 1..5 do
        %{
          "id" => "pattern-#{index}",
          "severity" => "high",
          "category" => "CommandInjection",
          "triangle_tier" => "eliminate",
          "frequency" => index / 5,
          "age_days" => index
        }
      end

    write_json(Path.join([root, "patterns", "registry.json"]), %{"patterns" => patterns})
  end

  defp write_json(path, data) do
    File.mkdir_p!(Path.dirname(path))
    File.write!(path, Jason.encode!(data) <> "\n")
  end

  defp snapshot_bytes(root) do
    Path.join([root, "neural-states", "*.json"])
    |> Path.wildcard()
    |> Map.new(fn path -> {Path.basename(path), File.read!(path)} end)
  end
end
