# SPDX-License-Identifier: MPL-2.0

defmodule Hypatia.DispatchManifestTest do
  use ExUnit.Case, async: true

  alias Hypatia.DispatchManifest

  describe "write/1" do
    test "writes manifest from routed actions" do
      # An uncapped id: recipe-shell-quote-vars is squabbler-owned since R1
      # (test/fix_ownership_cap_test.exs), so it can no longer auto-execute.
      recipe = %{
        "id" => "recipe-example-uncapped",
        "confidence" => 0.99,
        "fix_script" => "fix-shell-quoting.sh",
        "action" => "shell",
        "auto_fixable" => true,
        "match" => "$VAR",
        "replacement" => "\"${VAR}\""
      }

      # An exact match: only an exact match can reach auto_execute (E0-19).
      pattern = %{
        "id" => "PA009-shell-unquoted-var",
        "category" => "CommandInjection",
        "description" => "Unquoted shell variable",
        "severity" => "High",
        "routed_repo" => "test-repo",
        "match_kind" => "exact"
      }

      actions = [
        {:eliminate, recipe, pattern},
        {:control,
         %{
           "id" => "PA006-race",
           "category" => "RaceCondition",
           "description" => "Data race",
           "severity" => "High",
           "routed_repo" => "test-repo"
         }}
      ]

      {:ok, path, stats} = DispatchManifest.write(actions)

      assert String.ends_with?(path, "pending.jsonl")
      assert stats.total >= 2
      assert stats.auto_execute >= 1
      assert stats.report_only >= 1
    end
  end

  # HYP-01: facts derive workflows. The manifest is the workflow hypatia
  # derives for dispatch-runner.sh; every step names its fact, and a step
  # that names none refuses the whole manifest.
  describe "facts (HYP-01)" do
    @eliminate_recipe %{"id" => "recipe-x", "confidence" => 0.99, "auto_fixable" => true}

    defp pattern(id, extra \\ %{}) do
      Map.merge(
        %{
          "id" => id,
          "category" => "CommandInjection",
          "severity" => "High",
          "routed_repo" => "test-repo"
        },
        extra
      )
    end

    test "every step names the verdict it derives from" do
      routed = [
        {:eliminate, @eliminate_recipe, pattern("PA009-x", %{"occurrences" => 7})},
        {:substitute, %{"id" => "r2", "confidence" => 0.9}, pattern("PA010-y")},
        {:control, pattern("PA006-z")}
      ]

      assert {:ok, steps} = DispatchManifest.compile(routed)
      assert length(steps) == 3

      [elim, subst, ctrl] = steps

      assert [
               %{
                 "pattern_id" => "PA009-x",
                 "support" => %{"kind" => "observed", "observations" => 7},
                 "level" => "epi",
                 "evidence" => [%{"rule" => "pattern_registry/PA009-x"}]
               }
             ] = elim["facts"]

      assert [%{"pattern_id" => "PA010-y", "support" => %{"kind" => "pattern"}}] =
               subst["facts"]

      assert [%{"pattern_id" => "PA006-z", "level" => "epi"}] = ctrl["facts"]

      # Confidence is belief and stays in its own field: no fact carries it,
      # and no fact is ever "sound".
      for step <- steps, fact <- step["facts"] do
        refute Map.has_key?(fact, "confidence")
        assert fact["level"] != "sound"
      end
    end

    test "the written manifest shows each step's facts", %{} do
      dir = Path.join(System.tmp_dir!(), "hypatia-manifest-#{System.unique_integer([:positive])}")
      on_exit(fn -> File.rm_rf(dir) end)

      assert {:ok, path, %{total: 1}} =
               DispatchManifest.write([{:control, pattern("PA006-z")}], dispatch_dir: dir)

      [line] = path |> File.read!() |> String.split("\n", trim: true)
      assert %{"facts" => [%{"pattern_id" => "PA006-z"}]} = Jason.decode!(line)
    end

    test "a factless step refuses the whole manifest, and nothing is written" do
      dir = Path.join(System.tmp_dir!(), "hypatia-manifest-#{System.unique_integer([:positive])}")
      on_exit(fn -> File.rm_rf(dir) end)

      routed = [
        {:control, pattern("PA006-z")},
        {:control, Map.delete(pattern("ignored"), "id")},
        {:eliminate, @eliminate_recipe, pattern("unknown")}
      ]

      assert {:error, {:factless_steps, steps}} = DispatchManifest.compile(routed)

      assert [%{"step" => 1, "tier" => "control"}, %{"step" => 2, "tier" => "eliminate"}] =
               steps

      assert {:error, {:factless_steps, ^steps}} =
               DispatchManifest.write(routed, dispatch_dir: dir)

      refute File.exists?(Path.join(dir, "pending.jsonl"))
    end
  end

  # The fleet must never receive a step the manifest refuses (HYP-01).
  describe "PatternAnalyzer.dispatch_and_write/2" do
    setup do
      dir = Path.join(System.tmp_dir!(), "hypatia-dispatch-#{System.unique_integer([:positive])}")
      on_exit(fn -> File.rm_rf(dir) end)
      test_pid = self()
      {:ok, dir: dir, dispatch: fn action -> send(test_pid, {:dispatched, action}) end}
    end

    test "a factless step dispatches nothing and writes nothing", %{dir: dir, dispatch: dispatch} do
      routed = [
        {:control, %{"id" => "PA006-z", "severity" => "High"}},
        {:control, %{"severity" => "High"}}
      ]

      assert {nil, %{total: 0, refused: {:factless_steps, [%{"step" => 1}]}}} =
               Hypatia.PatternAnalyzer.dispatch_and_write(routed,
                 dispatch: dispatch,
                 dispatch_dir: dir
               )

      refute_received {:dispatched, _}
      refute File.exists?(Path.join(dir, "pending.jsonl"))
    end

    test "a second run on the same day keeps the record of the first", %{
      dir: dir,
      dispatch: dispatch
    } do
      for id <- ["PA006-z", "PA007-w"] do
        Hypatia.PatternAnalyzer.dispatch_and_write([{:control, %{"id" => id}}],
          dispatch: dispatch,
          dispatch_dir: dir
        )
      end

      lines = &(&1 |> File.read!() |> String.split("\n", trim: true) |> length())
      [archive] = Path.wildcard(Path.join(dir, "dispatch-*.jsonl"))
      assert lines.(archive) == 2
      # pending.jsonl is the work of the last run only.
      assert lines.(Path.join(dir, "pending.jsonl")) == 1
    end

    test "negative control: when every step names its fact, every action is dispatched",
         %{dir: dir, dispatch: dispatch} do
      routed = [
        {:control, %{"id" => "PA006-z", "severity" => "High"}},
        {:control, %{"id" => "PA007-w", "severity" => "High"}}
      ]

      assert {path, %{total: 2}} =
               Hypatia.PatternAnalyzer.dispatch_and_write(routed,
                 dispatch: dispatch,
                 dispatch_dir: dir
               )

      assert File.exists?(path)
      assert_received {:dispatched, {:control, %{"id" => "PA006-z"}}}
      assert_received {:dispatched, {:control, %{"id" => "PA007-w"}}}
    end
  end

  # E0-19: the manifest entry of an eliminate step takes its strategy through the cap for a
  # merged match.
  describe "the strategy of an eliminate step follows the kind of match (E0-19)" do
    @cap_recipe %{"id" => "recipe-cap", "confidence" => 0.99, "auto_fixable" => true}

    defp cap_pattern(extra) do
      Map.merge(
        %{
          "id" => "PA009-cap",
          "category" => "CommandInjection",
          "severity" => "High",
          "routed_repo" => "test-repo"
        },
        extra
      )
    end

    test "confidence 0.99 with an exact match is auto_execute; with any other kind it is review" do
      strategy = fn extra ->
        {:ok, [entry]} =
          DispatchManifest.compile([{:eliminate, @cap_recipe, cap_pattern(extra)}])

        entry["strategy"]
      end

      assert strategy.(%{"match_kind" => "exact"}) == "auto_execute"
      assert strategy.(%{"match_kind" => "category"}) == "review"
      assert strategy.(%{"match_kind" => "fuzzy"}) == "review"
      assert strategy.(%{"match_kind" => "unknown"}) == "review"
      assert strategy.(%{}) == "review"
    end
  end

  # E0-33: an eliminate step carries a second fact, the recipe's stage
  # and tier as a :threshold claim over the digest of its qualified,
  # non-withdrawn outcome rows. The fact names the set by digest, never
  # by listing its rows; a fact built before a withdrawal is retracted
  # by the real Retraction.retract/3 digest check, and one built after
  # survives. The fact is not a gate: strategy is unchanged.
  describe "recipe_tier threshold fact (E0-33)" do
    alias Hypatia.{DecisionEvidenceGraph, OutcomeTracker, TypingCorrection}
    alias Hypatia.Verdict.Retraction

    setup do
      root =
        System.tmp_dir!()
        |> Path.join("hypatia_e0_33_#{:erlang.unique_integer([:positive])}")

      File.mkdir_p!(Path.join(root, "outcomes"))
      File.mkdir_p!(Path.join(root, "recipes"))
      on_exit(fn -> File.rm_rf!(root) end)
      %{root: root}
    end

    defp e0_33_row(recipe, n, outcome \\ "success", verification \\ "verified") do
      %{
        "event_id" => "e0-33-#{recipe}-#{n}",
        "recipe_id" => recipe,
        "repo" => "repo-a",
        "bot" => "bot-a",
        "outcome" => outcome,
        "verification" => verification,
        "timestamp" => "2026-01-#{String.pad_leading("#{n}", 2, "0")}T00:00:00Z"
      }
    end

    defp e0_33_seed(root, rows) do
      log = Path.join([root, "outcomes", "2026-01.jsonl"])
      File.write!(log, Enum.map_join(rows, "\n", &Jason.encode!/1) <> "\n")

      rows
      |> Enum.map(& &1["recipe_id"])
      |> Enum.uniq()
      |> Enum.each(fn recipe ->
        path = Path.join([root, "recipes", "recipe-#{recipe}.json"])
        File.write!(path, Jason.encode!(%{"id" => recipe, "confidence" => 0.5}))
      end)

      log
    end

    defp e0_33_recipe(id),
      do: %{"id" => id, "confidence" => 0.99, "auto_fixable" => true}

    defp e0_33_pattern do
      %{
        "id" => "PA009-e0-33",
        "category" => "CommandInjection",
        "severity" => "High",
        "routed_repo" => "test-repo",
        "match_kind" => "exact",
        "occurrences" => 7
      }
    end

    defp e0_33_compile(root, recipe_id) do
      {:ok, [step]} =
        DispatchManifest.compile([{:eliminate, e0_33_recipe(recipe_id), e0_33_pattern()}],
          data_root: root
        )

      step
    end

    defp e0_33_digest(ids) do
      :crypto.hash(:sha256, Jason.encode!(Enum.sort(ids)))
      |> Base.encode16(case: :lower)
    end

    test "(a) a qualified recipe carries the threshold fact; none carries none",
         %{root: root} do
      recipe = "recipe-e0-33-a"
      e0_33_seed(root, Enum.map(1..5, &e0_33_row(recipe, &1)))

      step = e0_33_compile(root, recipe)

      assert [
               %{"pattern_id" => "PA009-e0-33"},
               %{
                 "kind" => "recipe_tier",
                 "claim" => "threshold",
                 "recipe_id" => ^recipe,
                 "stage" => "adolescent",
                 "tier" => "review",
                 "count" => 5,
                 "outcome_set_digest" => digest
               }
             ] = step["facts"]

      assert digest =~ ~r/\A[0-9a-f]{64}\z/
      assert DispatchManifest.recipe_tier_fact(step)["outcome_set_digest"] == digest

      # No qualified outcomes: no such fact, the pattern fact alone.
      empty = e0_33_compile(root, "recipe-e0-33-none")
      assert [%{"pattern_id" => "PA009-e0-33"}] = empty["facts"]
      assert DispatchManifest.recipe_tier_fact(empty) == nil

      # Only eliminate steps carry it: a substitute step for the same
      # qualified recipe does not.
      {:ok, [substitute]} =
        DispatchManifest.compile(
          [{:substitute, e0_33_recipe(recipe), e0_33_pattern()}],
          data_root: root
        )

      assert DispatchManifest.recipe_tier_fact(substitute) == nil
    end

    test "(b) the digest is over sorted qualified non-withdrawn row ids",
         %{root: root} do
      recipe = "recipe-e0-33-b"
      legacy = Map.delete(e0_33_row(recipe, 9), "event_id")

      rows =
        Enum.map(1..3, &e0_33_row(recipe, &1)) ++
          [
            legacy,
            # Unqualified: stored, but not evidence, so not in the set.
            e0_33_row(recipe, 8, "success", "unverified"),
            e0_33_row("recipe-e0-33-other", 1)
          ]

      e0_33_seed(root, rows)

      ids = Enum.map(1..3, &"e0-33-#{recipe}-#{&1}") ++ [OutcomeTracker.row_id(legacy)]

      assert OutcomeTracker.outcome_set(recipe, root).row_ids == Enum.sort(ids)
      assert OutcomeTracker.outcome_set_digest(recipe, root) == e0_33_digest(ids)

      fact = root |> e0_33_compile(recipe) |> DispatchManifest.recipe_tier_fact()
      assert fact["count"] == 4
      assert fact["outcome_set_digest"] == e0_33_digest(ids)

      # A withdrawn row leaves the set, and the digest follows.
      assert {:ok, %{status: :withdrawn}} =
               OutcomeTracker.withdraw_outcome(
                 "e0-33-#{recipe}-2",
                 "recorded_in_error",
                 "Jonathan",
                 data_root: root
               )

      remaining = ids -- ["e0-33-#{recipe}-2"]
      assert OutcomeTracker.outcome_set_digest(recipe, root) == e0_33_digest(remaining)

      # The empty set has a defined digest, so a fact whose rows are
      # all withdrawn is stale against it, never unverifiable-by-absence.
      assert OutcomeTracker.outcome_set_digest("recipe-e0-33-absent", root) ==
               e0_33_digest([])
    end

    test "(c) the fact holds a digest and no list of ids", %{root: root} do
      recipe = "recipe-e0-33-c"
      e0_33_seed(root, Enum.map(1..5, &e0_33_row(recipe, &1)))

      fact = root |> e0_33_compile(recipe) |> DispatchManifest.recipe_tier_fact()

      refute Enum.any?(Map.values(fact), &is_list/1)
      encoded = Jason.encode!(fact)

      for n <- 1..5 do
        refute encoded =~ "e0-33-#{recipe}-#{n}"
      end
    end

    test "(d) retract/3 retracts a fact built before withdrawal, not after",
         %{root: root} do
      recipe = "recipe-e0-33-d"
      e0_33_seed(root, Enum.map(1..5, &e0_33_row(recipe, &1)))

      before_step = e0_33_compile(root, recipe)
      before_fact = DispatchManifest.recipe_tier_fact(before_step)

      assert {:ok, %{status: :withdrawn}} =
               OutcomeTracker.withdraw_outcome(
                 "e0-33-#{recipe}-5",
                 "verification_invalid",
                 "Jonathan",
                 data_root: root
               )

      after_step = e0_33_compile(root, recipe)
      after_fact = DispatchManifest.recipe_tier_fact(after_step)
      assert after_fact["count"] == 4
      assert after_fact["outcome_set_digest"] != before_fact["outcome_set_digest"]

      # The defined fact-to-token mapping: a :threshold finding whose
      # one token carries the outcome_set digest. This exercises the
      # real retract/3, not a reimplementation of its digest check.
      digest_of = &OutcomeTracker.outcome_set_digest(&1, root)
      retracted = MapSet.new([{:outcome, "e0-33-#{recipe}-5"}])

      assert %{claim: :threshold, evidence: [%{outcome_set: %{recipe_id: ^recipe}}]} =
               DispatchManifest.fact_to_finding(before_fact)

      assert {[], [%{retracted_by: [by]}]} =
               Retraction.retract(
                 [DispatchManifest.fact_to_finding(before_fact)],
                 retracted,
                 %{digest_of: digest_of}
               )

      assert by == "outcome_set:#{recipe}"

      assert {[_kept], []} =
               Retraction.retract(
                 [DispatchManifest.fact_to_finding(after_fact)],
                 retracted,
                 %{digest_of: digest_of}
               )

      # Negative control: with no digest predicate the set cannot be
      # verified, so even the current fact is retracted (fail closed,
      # E0-32), never kept on trust.
      assert {[], [%{retracted_by: [_]}]} =
               Retraction.retract(
                 [DispatchManifest.fact_to_finding(after_fact)],
                 retracted,
                 %{}
               )

      # The dispatch reader over whole steps splits the same way, and
      # a step with no recipe_tier fact is kept untouched.
      plain = %{"tier" => "control", "facts" => [%{"pattern_id" => "PA006-z"}]}

      assert {[kept_after, ^plain], [stale]} =
               DispatchManifest.retract_stale_recipe_tier_facts(
                 [before_step, after_step, plain],
                 data_root: root
               )

      assert kept_after == after_step
      assert stale["retracted_by"] == ["outcome_set:#{recipe}"]
      assert Map.delete(stale, "retracted_by") == before_step
    end

    test "(e) a withdrawn row of another recipe changes nothing", %{root: root} do
      recipe = "recipe-e0-33-e"
      other = "recipe-e0-33-e-other"

      e0_33_seed(
        root,
        Enum.map(1..5, &e0_33_row(recipe, &1)) ++
          Enum.map(1..3, &e0_33_row(other, &1))
      )

      before_fact = root |> e0_33_compile(recipe) |> DispatchManifest.recipe_tier_fact()

      assert {:ok, %{status: :withdrawn}} =
               OutcomeTracker.withdraw_outcome(
                 "e0-33-#{other}-1",
                 "duplicate",
                 "Jonathan",
                 data_root: root
               )

      after_fact = root |> e0_33_compile(recipe) |> DispatchManifest.recipe_tier_fact()

      assert after_fact == before_fact

      assert {[_kept], []} =
               Retraction.retract(
                 [DispatchManifest.fact_to_finding(before_fact)],
                 MapSet.new([{:outcome, "e0-33-#{other}-1"}]),
                 %{digest_of: &OutcomeTracker.outcome_set_digest(&1, root)}
               )
    end

    test "(f) the other facts and the strategy are unchanged", %{root: root} do
      recipe = "recipe-e0-33-f"
      unseeded = e0_33_compile(root, recipe)

      e0_33_seed(root, Enum.map(1..5, &e0_33_row(recipe, &1)))
      seeded = e0_33_compile(root, recipe)

      # The pattern fact is byte-for-byte the fact it was without the
      # recipe_tier fact beside it.
      assert [pattern_fact, %{"kind" => "recipe_tier"}] = seeded["facts"]
      assert unseeded["facts"] == [pattern_fact]

      # A fact, not a gate: adolescent/review evidence does not clamp
      # an exact-match auto_execute strategy, and no other field moves.
      assert seeded["strategy"] == "auto_execute"
      assert seeded["strategy"] == unseeded["strategy"]

      assert Map.drop(seeded, ["facts", "timestamp"]) ==
               Map.drop(unseeded, ["facts", "timestamp"])
    end

    test "a factless pattern step is still refused, recipe fact or not",
         %{root: root} do
      recipe = "recipe-e0-33-factless"
      e0_33_seed(root, Enum.map(1..5, &e0_33_row(recipe, &1)))

      routed = [
        {:eliminate, e0_33_recipe(recipe), Map.delete(e0_33_pattern(), "id")}
      ]

      assert {:error, {:factless_steps, [%{"step" => 0, "tier" => "eliminate"}]}} =
               DispatchManifest.compile(routed, data_root: root)
    end

    test "dispatch propagation withholds a fact whose fibre is withdrawn",
         %{root: root} do
      recipe = "recipe-e0-33-graph"
      e0_33_seed(root, Enum.map(1..5, &e0_33_row(recipe, &1)))
      set = OutcomeTracker.outcome_set(recipe, root)

      # The graph the dispatch caller propagates: the threshold fact
      # rests on every row of its fibre, at recipe transfer scope.
      assert {:ok, graph} = DispatchManifest.recipe_tier_graph(recipe, set.row_ids, %{})

      fact_id = "recipe_tier:#{recipe}"

      assert DecisionEvidenceGraph.witnesses(graph)[fact_id] ==
               MapSet.new([fact_id | set.row_ids])

      for row_id <- set.row_ids do
        assert DecisionEvidenceGraph.fibre(graph, row_id) == MapSet.new([fact_id])
      end

      assert {:ok, %{states: states, witnesses: witnesses}} =
               DecisionEvidenceGraph.propagate(graph)

      assert DecisionEvidenceGraph.survives?(graph, states, fact_id)
      assert Hypatia.WithdrawalReason.bottom?(states[fact_id])
      assert witnesses[fact_id] == MapSet.new()

      # One withdrawn witness: the constraint reaches the fact at
      # recipe scope, the witness travels with it, and the threshold
      # claim falls. This is the propagation E0-07 left uncalled.
      {:ok, element} = Hypatia.WithdrawalReason.new(["duplicate"], :row)
      withdrawn = %{"e0-33-#{recipe}-3" => element}

      assert {:ok, withdrawn_graph} =
               DispatchManifest.recipe_tier_graph(recipe, set.row_ids, withdrawn)

      assert {:ok, %{states: wstates, witnesses: wwitnesses}} =
               DecisionEvidenceGraph.propagate(withdrawn_graph)

      refute DecisionEvidenceGraph.survives?(withdrawn_graph, wstates, fact_id)
      assert wstates[fact_id].scope == :recipe
      assert wstates[fact_id].grounds == MapSet.new(["duplicate"])
      assert MapSet.member?(wwitnesses[fact_id], "e0-33-#{recipe}-3")

      # The caller in compile/2: a withdrawal that lands between the
      # outcome load and propagation (injected snapshot) withholds
      # the fact, leaves the pattern fact and strategy alone, and an
      # unrelated withdrawal withholds nothing (negative control).
      {:ok, [withheld]} =
        DispatchManifest.compile(
          [{:eliminate, e0_33_recipe(recipe), e0_33_pattern()}],
          data_root: root,
          withdrawn_elements: withdrawn
        )

      assert DispatchManifest.recipe_tier_fact(withheld) == nil
      assert [%{"pattern_id" => "PA009-e0-33"}] = withheld["facts"]
      assert withheld["strategy"] == "auto_execute"

      {:ok, [kept]} =
        DispatchManifest.compile(
          [{:eliminate, e0_33_recipe(recipe), e0_33_pattern()}],
          data_root: root,
          withdrawn_elements: %{"e0-33-unrelated-1" => element}
        )

      assert DispatchManifest.recipe_tier_fact(kept)["count"] == 5
    end

    test "incoming corrections change nothing; processed ones preserve fibres",
         %{root: root} do
      recipe = "recipe-e0-33-correction"
      e0_33_seed(root, Enum.map(1..5, &e0_33_row(recipe, &1)))
      set = OutcomeTracker.outcome_set(recipe, root)
      fact_id = "recipe_tier:#{recipe}"

      assert {:ok, graph} = DispatchManifest.recipe_tier_graph(recipe, set.row_ids, %{})

      correction = %{
        id: "e0-33-correction-1",
        node: fact_id,
        field: "kind",
        to: "decision",
        by: "Jonathan"
      }

      # Incoming is receipt, not effect: the manifest fact and the
      # counts say so, distinctly.
      assert {:ok, :incoming} = TypingCorrection.record_incoming(correction, root)

      assert {:ok, %{incoming_pending: 1, processed: 0, refused: 0}} =
               TypingCorrection.counts(root)

      fact = root |> e0_33_compile(recipe) |> DispatchManifest.recipe_tier_fact()
      assert fact["claim"] == "threshold"

      # Processed is effect, with the fibre witness set preserved
      # exactly across the relabel.
      witnesses_before = DecisionEvidenceGraph.witnesses(graph)

      assert {:ok, :processed, new_graph, _report} =
               TypingCorrection.process("e0-33-correction-1", graph, root)

      assert new_graph.nodes[fact_id].kind == :decision
      assert DecisionEvidenceGraph.witnesses(new_graph) == witnesses_before

      assert {:ok, %{incoming_pending: 0, processed: 1, refused: 0}} =
               TypingCorrection.counts(root)
    end
  end
end
