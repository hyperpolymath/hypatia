# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.Replay.Live do
  @moduledoc """
  The weekly live test of the K2 rung (NS-08).

  Each week the production pipeline decides on what never-trained repositories hold
  that day, and the fix scripts run on throwaway copies. The network is fixed before
  the first week. A finding counts once, in the week in which it is first seen, and
  its row goes into a ledger that only grows.

  `readiness/2` says when the ledger is large enough to be read. It looks at routing
  and at outcomes, and never at the network, so that nobody can stop the test at a
  moment that suits the network. The rules are those of NS-04, applied by
  `Hypatia.Replay.Evaluate.compare/1` without a change.
  """

  alias Hypatia.Neural.FixOutcome
  alias Hypatia.Replay.{Collector, Corpus, Evaluate}

  @near_copy 0.8
  @weeks 4
  @min_rows 200
  @min_repos 20
  @min_each 30
  # R3 of NS-04 asks for 20 changed decisions. With fewer wrong dispatches than this
  # there is not enough for a network to change, and the reading would be wasted.
  @min_wrong 25
  @tolerance 1.0e-4

  @doc """
  The collected rows that count: judged, from a listed repository, not seen in an
  earlier week, and no copy of a file that was trained on or read before.

  `known` has one map for each such file: `"r"` recipe, `"c"` category, `"k"` the
  start of its hash and `"s"` its sketch. Returns `{rows, counts}`.
  """
  def admit(collected, ledger, known, repositories) do
    listed = Enum.filter(collected, &MapSet.member?(repositories, &1["repo"]))
    judged = Enum.filter(listed, &Corpus.judged?/1)
    seen = MapSet.new(ledger, &place/1)
    keys = MapSet.new(ledger, &{kind(&1), &1["key"]})
    known_by_kind = Enum.group_by(known, &{&1["r"], &1["c"]})

    first =
      judged
      |> Enum.map(&Map.put(&1, "key", key(&1)))
      |> Enum.sort_by(& &1["id"])
      |> Enum.reject(&(place(&1) in seen or {kind(&1), &1["key"]} in keys))
      |> Enum.uniq_by(&{kind(&1), &1["key"]})
      |> Enum.uniq_by(&place/1)

    {copies, rows} =
      Enum.split_with(first, fn row ->
        known_by_kind
        |> Map.get(kind(row), [])
        |> Enum.any?(
          &(&1["k"] == row["key"] or Collector.similarity(&1["s"], row["sketch"]) >= @near_copy)
        )
      end)

    counts = %{
      "collected" => length(collected),
      "not_listed" => length(collected) - length(listed),
      "unjudged" => length(listed) - length(judged),
      "seen_before_or_copies" => length(judged) - length(first),
      "copies_of_known_files" => length(copies),
      "admitted" => length(rows)
    }

    {Enum.map(rows, &Map.drop(&1, ["sketch", "snapshot", "blob_sha256"])), counts}
  end

  @doc "The entry of a file that was trained on or read, for `admit/4`."
  def known(row) do
    %{"r" => row["recipe_id"], "c" => row["category"], "k" => key(row), "s" => row["sketch"]}
  end

  @doc "Ledger rows: the admitted rows with the decisions of the pipeline on `date`."
  def decide(rows, head, store, date) do
    rows
    |> Evaluate.judge_all(head, store)
    |> Enum.zip_with(rows, fn judged, row ->
      Map.merge(row, %{
        "week" => date,
        "timestamp" => date <> "T00:00:00Z",
        "arms" => Map.new(~w(s0 s1 b n table)a, &{to_string(&1), Map.fetch!(judged, &1)}),
        "probability" => judged.probability,
        "novel" => judged.novel,
        "neural_decision" => judged.decision
      })
    end)
  end

  @doc """
  May the ledger be read on `date`? Returns `{ready, counts}`. The counts are the
  only thing that a weekly report shows before the reading.
  """
  def readiness(ledger, date) do
    positives = Enum.count(ledger, &Corpus.verified?/1)

    counts = %{
      "rows" => length(ledger),
      "repositories" => ledger |> Enum.uniq_by(& &1["repo"]) |> length(),
      "held" => positives,
      "not_held" => length(ledger) - positives,
      "dispatched_without_network" => Enum.count(ledger, & &1["arms"]["s0"]),
      "of_those_not_held" => Enum.count(ledger, &(&1["arms"]["s0"] and not Corpus.verified?(&1))),
      "weeks_with_findings_of_last_4" => weeks(ledger, date)
    }

    ready =
      counts["rows"] >= @min_rows and counts["repositories"] >= @min_repos and
        counts["held"] >= @min_each and counts["not_held"] >= @min_each and
        counts["of_those_not_held"] >= @min_wrong and
        counts["weeks_with_findings_of_last_4"] == @weeks

    {ready, counts}
  end

  defp weeks(ledger, date) do
    today = Date.from_iso8601!(date)

    ledger
    |> Enum.map(&Date.diff(today, Date.from_iso8601!(&1["week"])))
    |> Enum.filter(&(&1 >= 0))
    |> Enum.map(&div(&1, 7))
    |> Enum.uniq()
    |> Enum.count(&(&1 < @weeks))
  end

  @doc "The reading when the ledger may be read, and nil when it may not."
  def read_when_ready(ledger, head, date) do
    {ready, _} = readiness(ledger, date)
    if ready, do: read(ledger, head, date)
  end

  @doc "Read the ledger: the receipt. Raises when it is not ready."
  def read(ledger, head, date) do
    {ready, counts} = readiness(ledger, date)
    if not ready, do: raise(ArgumentError, "the ledger is not ready: #{inspect(counts)}")

    judged = Enum.map(ledger, &judged/1)
    first = Evaluate.compare(judged)

    # R7: the rules give the same answer again, and the fixed network gives each
    # recorded output again.
    same = first == Evaluate.compare(judged) and Enum.all?(ledger, &repeats?(&1, head))
    rules = Map.put(first["rules"], "R7_repeatable", same)

    Map.merge(first, %{
      "experiment" => "E5",
      "basis" => "live_weekly",
      "design" => "NS-08, 2026-12-25",
      "read_on" => date,
      "network" => Evaluate.describe(head),
      "held_out" => counts,
      "rules" => rules,
      "pass" => Enum.all?(Map.values(rules))
    })
  end

  defp judged(row) do
    arms = Map.new(~w(s0 s1 b n table)a, &{&1, Map.fetch!(row["arms"], to_string(&1))})

    Map.merge(arms, %{
      repo: row["repo"],
      recipe: row["recipe_id"],
      held: Corpus.verified?(row),
      probability: row["probability"],
      novel: row["novel"]
    })
  end

  defp repeats?(row, head) do
    %{probability: p, is_novel: novel} = FixOutcome.predict(head, row)
    novel == row["novel"] and abs(p - row["probability"]) <= @tolerance
  end

  @doc """
  The mark of a trained network: its training digest, and its output for some of its
  training rows. Floating point differs a little between machines, so `same_network?/2`
  compares the outputs with a tolerance.
  """
  def mark(%FixOutcome{trained: true} = head, train) do
    probes = train |> Enum.sort_by(& &1["id"]) |> Enum.take_every(max(div(length(train), 40), 1))

    %{
      "training_digest" => head.provenance.digest,
      "probes" =>
        Map.new(probes, &{&1["id"], Float.round(FixOutcome.predict(head, &1).probability, 6)})
    }
  end

  def same_network?(a, b) do
    a["training_digest"] == b["training_digest"] and
      Map.keys(a["probes"]) == Map.keys(b["probes"]) and
      Enum.all?(a["probes"], fn {id, p} -> abs(p - b["probes"][id]) <= @tolerance end)
  end

  defp key(%{"key" => key}), do: key
  defp key(row), do: String.slice(row["blob_sha256"] || row["id"], 0, 12)
  defp kind(row), do: {row["recipe_id"], row["category"]}
  # An edited file is the same finding a week later.
  defp place(row), do: {row["repo"], row["file"], kind(row)}
end
