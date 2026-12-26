# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.Replay.Evaluate do
  @moduledoc """
  Experiment E5: the same findings, dispatched with and without the network.

  It applies the arms and the pass rule of NS-04
  (`docs/operations/nesy-reinforcement/NS-04-e5-preregistration.adoc`) to a
  corpus of `Hypatia.Replay.Corpus`, and returns the receipt as a map. The
  thresholds below are those of NS-04. Changing one here without a dated
  amendment there makes the receipt worthless.

  The arm with the network runs the production function
  `Hypatia.PatternAnalyzer.enhance_with_neural/1` against a real coordinator,
  one finding at a time. The shuffles use the decision table that this function
  implements, and rule R0 checks the table against the function on every
  held-out finding, so the control and the arm cannot drift apart.
  """

  alias Hypatia.{ConfidenceAnnealing, DispatchManifest, OutcomeTracker, PatternAnalyzer}
  alias Hypatia.Neural.{Coordinator, FixOutcome}
  alias Hypatia.Replay.{Collector, Corpus, Stats}

  @min_rows 200
  @min_repos 20
  @min_each 30
  @margin 0.01
  @min_changed 20
  @min_recall_kept 0.8
  @shuffles 1000
  @max_shuffle_passes 0.05
  @resamples 2000
  @seed 20_261_225
  @review 0.85
  @today "2026-12-25"

  @doc """
  Evaluate a corpus in a throwaway store.

  `store` must be the configured `:verisimdb_data_path`, with the shipped
  `recipes/`, and the neural processes must be running on it (the Mix task and
  the tests arrange both). Writes the training outcomes there, runs one learning
  cycle and returns the receipt.
  """
  def run(rows, store, fresh \\ nil) do
    {train, held_out} = parts(rows, fresh)
    head = train(train, store)
    judged = judge_all(held_out, head, store)

    result = compare(judged)

    %{
      "experiment" => "E5",
      "basis" => "sandbox_replay",
      "rules" => "NS-04, 2026-12-25, amendment 1",
      "corpus_sha256" => corpus_digest(rows),
      "network" => describe(head),
      "train" => part_summary(train),
      "held_out" => part_summary(held_out),
      "by_recipe" => by_recipe(judged),
      "forward_in_time" => forward(train, held_out),
      "seed" => @seed
    }
    |> Map.merge(result)
  end

  @doc "Rule R7: two runs give the same receipt. Adds the rule and the final verdict."
  def finish(first, second) do
    rules = Map.put(first["rules"], "R7_repeatable", first == second)
    Map.merge(first, %{"rules" => rules, "pass" => Enum.all?(Map.values(rules))})
  end

  defp parts(rows, fresh) do
    # The part of a row is recomputed from its repository. A row that sits on the
    # wrong side stops the run.
    for row <- rows, row["part"] != "train" and Corpus.side(row["repo"], fresh) != :held_out do
      raise ArgumentError, "row #{row["id"]} is marked #{row["part"]} in a training repository"
    end

    for row <- rows, row["part"] == "train" and Corpus.side(row["repo"], fresh) != :train do
      raise ArgumentError, "row #{row["id"]} is marked train in a held-out repository"
    end

    rows = Enum.sort_by(rows, & &1["id"])
    {Enum.filter(rows, &(&1["part"] == "train")), Enum.filter(rows, &(&1["part"] == "held_out"))}
  end

  @doc "Train the network of the running coordinator on these rows, through one cycle."
  def train(rows, store) do
    install(rows, store)
    learn()
  end

  # ── The training outcomes, as production would hold them ──

  defp install(train, store) do
    File.mkdir_p!(Path.join(store, "patterns"))
    write_jsonl(Path.join(store, "replay/train.jsonl"), train)

    write_jsonl(
      Path.join(store, "outcomes/replay.jsonl"),
      Enum.map(train, fn row ->
        # The rows that `OutcomeTracker.record_and_verify/5` writes for a fix that
        # held, and for one that the rescan refutes.
        {outcome, verification} =
          if Corpus.verified?(row),
            do: {"success", "verified"},
            else: {"false_positive", "still_present"}

        %{
          "recipe_id" => row["recipe_id"],
          "repo" => row["repo"],
          "file" => row["file"],
          "outcome" => outcome,
          "verification" => verification,
          "timestamp" => row["committed_at"],
          "bot" => "replay"
        }
      end)
    )
  end

  defp write_jsonl(path, rows) do
    File.mkdir_p!(Path.dirname(path))
    File.write!(path, Enum.map(rows, &[Jason.encode!(&1), "\n"]))
  end

  defp learn do
    :ok = Coordinator.force_cycle()
    # The cycle runs in the coordinator after this reply. The next call waits for it.
    :sys.get_state(Coordinator, :infinity).fix_outcome
  end

  # ── One finding through every arm ──────────────────────

  @doc "The decision of every arm on each row, in the order of the rows."
  def judge_all(rows, head, store) do
    symbolic = recipe_table(rows, store)

    for row <- rows do
      action = action(row)
      same_recipe!(row, action)
      {probability, novel} = neural(head, action)
      table = Map.fetch!(symbolic, row["recipe_id"])
      without = dispatched?(action)

      if without != row["strategy_without"] in ["auto_execute", "review"] do
        raise ArgumentError, "row #{row["id"]} routes differently from when it was collected"
      end

      s1 = without and table.unlocked
      [enhanced] = PatternAnalyzer.enhance_with_neural([action])

      %{
        repo: row["repo"],
        recipe: row["recipe_id"],
        held: Corpus.verified?(row),
        probability: probability,
        novel: novel,
        s0: without,
        s1: s1,
        b: s1 and table.rate >= @review,
        n: dispatched?(enhanced),
        decision: elem(enhanced, tuple_size(enhanced) - 1)["neural_decision"],
        table: neural_decision(s1, probability, novel)
      }
    end
  end

  defp action(row) do
    routed =
      row
      |> Map.take(["category", "description", "severity", "file", "line"])
      |> Collector.routed_action(row["repo"], ".", row["language"] || "unknown")

    # The tree is gone. The collector kept what `enhance_with_neural/1` would read
    # from it, through the same function.
    pattern = Map.put(elem(routed, tuple_size(routed) - 1), "code_context", row["code_context"])
    put_elem(routed, tuple_size(routed) - 1, pattern)
  end

  # The outcome of a row is what one script did. A finding that routes to another
  # recipe today would be judged by the outcome of the old one.
  defp same_recipe!(row, action) do
    {:ok, [%{"recipe_id" => now}]} = DispatchManifest.compile([action])

    if now != row["recipe_id"] do
      raise ArgumentError,
            "row #{row["id"]} routes to #{inspect(now)} and was collected with " <>
              inspect(row["recipe_id"])
    end
  end

  defp neural(%FixOutcome{trained: true} = head, action) do
    context = Hypatia.Neural.DispatchGuard.recommendation_context(action)
    %{probability: p, is_novel: novel} = FixOutcome.predict(head, context)
    {p, novel}
  end

  # An untrained head cannot say that a finding is known: held (E0-24).
  defp neural(_head, _action), do: {0.0, true}

  defp dispatched?(action) do
    {:ok, [entry]} = DispatchManifest.compile([action])
    entry["strategy"] in ["auto_execute", "review"]
  end

  @doc false
  # What `enhance_with_neural/1` does to a finding that routing and the maturity
  # gate would dispatch: it can only hold it.
  def neural_decision(s1, probability, novel), do: s1 and not novel and probability >= @review

  # The symbolic learners, for each recipe, on the training outcomes.
  defp recipe_table(rows, store) do
    logged = store |> OutcomeTracker.load_outcome_rows() |> Enum.group_by(& &1["recipe_id"])

    for {recipe, [row | _]} <- Enum.group_by(rows, & &1["recipe_id"]), into: %{} do
      counts = logged |> Map.get(recipe, []) |> OutcomeTracker.qualified_outcome_counts()

      state =
        ConfidenceAnnealing.from_existing(
          counts.successes,
          counts.failures,
          counts.false_positives
        )

      {recipe,
       %{
         unlocked: ConfidenceAnnealing.max_dispatch_tier(state) != :report_only,
         rate:
           OutcomeTracker.bayesian_update(
             row["recipe_confidence"],
             counts.successes,
             counts.failures + counts.false_positives
           )
       }}
    end
  end

  # ── Comparison and rules ───────────────────────────────

  @doc """
  Compare the arms and apply the rules. `judged` has one map for each held-out
  finding: `:repo`, `:held` (the truth), the decisions `:s0`, `:s1`, `:b`, `:n`,
  and `:probability`, `:novel` and `:table` for the control.
  """
  def compare(judged) do
    arms = Map.new([:s0, :s1, :b, :n], &{&1, arm(judged, &1)})

    intervals =
      Stats.cluster_bootstrap(judged, & &1.repo, @resamples, @seed, fn sample ->
        n = tally(sample, :n)
        accuracy = &((&1.hit + &1.rejected) / max(length(sample), 1))

        [
          difference(n, tally(sample, :s0)),
          difference(n, tally(sample, :s1)),
          accuracy.(n) - accuracy.(tally(sample, :b))
        ]
      end)

    [over_s0, over_s1, over_b] = intervals
    changed = Enum.count(judged, &(&1.n != &1.s1))
    kept = ratio(tally(judged, :n).hit, tally(judged, :s1).hit)
    shuffle = shuffle(judged)
    positives = Enum.count(judged, & &1.held)
    repos = judged |> Enum.uniq_by(& &1.repo) |> length()

    rules = %{
      "R0_table_matches_production" => Enum.all?(judged, &(&1.n == &1.table)),
      "R1_size" =>
        length(judged) >= @min_rows and repos >= @min_repos and positives >= @min_each and
          length(judged) - positives >= @min_each,
      "R2_precision" => above(over_s0, @margin) and above(over_s1, @margin),
      "R3_decisions" => changed >= @min_changed,
      "R4_recall" => is_number(kept) and kept >= @min_recall_kept,
      "R5_shuffled_control" =>
        shuffle["pass_share"] <= @max_shuffle_passes and
          is_number(arms.n["precision"]) and
          arms.n["precision"] > (shuffle["precision_95th_percentile"] || 1.0),
      "R6_lookup_control" => above(over_b, 0.0)
    }

    %{
      "arms" =>
        Map.new(arms, fn {name, arm} -> {name |> to_string() |> String.upcase(), arm} end),
      "precision_over_S0" => interval(over_s0),
      "precision_over_S1" => interval(over_s1),
      "correct_decisions_over_B" => interval(over_b),
      "decisions_changed_by_network" => changed,
      "recall_kept_against_S1" => round6(kept),
      "shuffled" => shuffle,
      "rules" => rules,
      "plan_rule_alone" => rules["R2_precision"],
      "pass" => Enum.all?(Map.values(rules))
    }
  end

  defp tally(judged, arm) do
    Enum.reduce(judged, %{hit: 0, sent: 0, rejected: 0}, fn row, acc ->
      case {Map.fetch!(row, arm), row.held} do
        {true, true} -> %{acc | hit: acc.hit + 1, sent: acc.sent + 1}
        {true, false} -> %{acc | sent: acc.sent + 1}
        {false, false} -> %{acc | rejected: acc.rejected + 1}
        {false, true} -> acc
      end
    end)
  end

  defp arm(judged, name) do
    t = tally(judged, name)
    positives = Enum.count(judged, & &1.held)

    %{
      "dispatched" => t.sent,
      "dispatched_and_held" => t.hit,
      "precision" => round6(ratio(t.hit, t.sent)),
      "precision_95" => Stats.wilson(t.hit, t.sent),
      "recall" => round6(ratio(t.hit, positives)),
      "recall_95" => Stats.wilson(t.hit, positives),
      "correct_decisions" => round6(ratio(t.hit + t.rejected, length(judged)))
    }
  end

  # Nothing dispatched is no precision, and it counts as the worst difference.
  defp difference(%{sent: 0}, _other), do: -1.0
  defp difference(_n, %{sent: 0}), do: -1.0
  defp difference(n, other), do: n.hit / n.sent - other.hit / other.sent

  defp above(%{point: point, low: low}, margin), do: point > margin and low > margin

  # The control: the same outputs, given to the wrong findings.
  defp shuffle(judged) do
    outputs = Enum.map(judged, &{&1.probability, &1.novel})
    s0 = tally(judged, :s0)
    s1 = tally(judged, :s1)

    {results, _} =
      Enum.map_reduce(1..@shuffles, Stats.seed(@seed), fn _, state ->
        {mixed, state} = Stats.shuffle(outputs, state)

        shuffled =
          Enum.zip_with(judged, mixed, fn row, {p, novel} ->
            %{row | n: neural_decision(row.s1, p, novel)}
          end)

        n = tally(shuffled, :n)
        kept = ratio(n.hit, s1.hit)

        pass =
          difference(n, s0) > @margin and difference(n, s1) > @margin and
            Enum.count(shuffled, &(&1.n != &1.s1)) >= @min_changed and
            is_number(kept) and kept >= @min_recall_kept

        {{pass, ratio(n.hit, n.sent)}, state}
      end)

    precisions = for {_, p} <- results, is_number(p), do: p

    %{
      "shuffles" => @shuffles,
      "pass_share" => round6(Enum.count(results, &elem(&1, 0)) / @shuffles),
      "precision_mean" => round6(ratio(Enum.sum(precisions), length(precisions))),
      "precision_95th_percentile" => round6(Stats.quantile(precisions, 0.95))
    }
  end

  # ── The added reading: forward in time ─────────────────

  # Trained on the earlier snapshots of the training repositories only, and used
  # on what the held-out repositories hold today. It is not part of the rule.
  defp forward(train, held_out) do
    earlier = Enum.filter(train, &historical?/1)
    today = Enum.filter(held_out, &(@today in &1["snapshots"]))
    head = earlier |> Enum.map(&{&1, Corpus.verified?(&1)}) |> FixOutcome.train()

    decided =
      for row <- today do
        {p, novel} = neural(head, action(row))
        without = row["strategy_without"] in ["auto_execute", "review"]

        %{
          held: Corpus.verified?(row),
          s0: without,
          n: neural_decision(without, p, novel)
        }
      end

    %{
      "train_rows" => length(earlier),
      "held_out_rows" => length(today),
      "head_trained" => head.trained,
      "S0" => arm(decided, :s0),
      "N" => arm(decided, :n)
    }
  end

  @doc false
  # Identical findings are one row, which keeps one observation and lists the
  # snapshots of all of them. Its verdict belongs to the past only when the commit
  # that it was collected at was already there at one of the earlier snapshots.
  def historical?(%{"committed_at" => at, "snapshots" => snapshots}) when is_binary(at) do
    day = String.slice(at, 0, 10)
    Enum.any?(snapshots, &(&1 < @today and day <= &1))
  end

  def historical?(_), do: false

  # ── Description ────────────────────────────────────────

  defp part_summary(rows) do
    %{
      "rows" => length(rows),
      "repositories" => rows |> Enum.uniq_by(& &1["repo"]) |> length(),
      "verdicts" => Enum.frequencies_by(rows, & &1["verdict"])
    }
  end

  defp by_recipe(judged) do
    for {recipe, rows} <- Enum.group_by(judged, & &1.recipe), into: %{} do
      {recipe,
       %{
         "rows" => length(rows),
         "held" => Enum.count(rows, & &1.held),
         "dispatched_S0" => Enum.count(rows, & &1.s0),
         "dispatched_N" => Enum.count(rows, & &1.n)
       }}
    end
  end

  @doc false
  def describe(%FixOutcome{trained: true} = head) do
    %{
      "component" => "FixOutcome (outcome head of the RBF network)",
      "trained" => true,
      "training_rows" => head.provenance.rows,
      "training_digest" => head.provenance.digest,
      "centers" => head.network.num_centers,
      "inputs" => head.network.num_inputs
    }
  end

  def describe(head), do: %{"trained" => false, "reason" => inspect(head.reason)}

  defp corpus_digest(rows) do
    rows
    |> Enum.sort_by(& &1["id"])
    |> Enum.map_join("\n", &Enum.map_join(~w(id part verdict), " ", fn k -> to_string(&1[k]) end))
    |> then(&:crypto.hash(:sha256, &1))
    |> Base.encode16(case: :lower)
  end

  defp interval(%{point: point, low: low, high: high}) do
    %{"point" => round6(point), "low_95" => round6(low), "high_95" => round6(high)}
  end

  defp ratio(_, 0), do: nil
  defp ratio(a, b), do: a / b

  defp round6(nil), do: nil
  defp round6(x), do: Float.round(x / 1, 6)
end
