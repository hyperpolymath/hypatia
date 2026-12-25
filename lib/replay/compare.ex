# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.Replay.Compare do
  @moduledoc """
  Question 1 of NS-06: do the recipes do better after a change of the recipes?

  It compares two collections of the same repositories, with no network: the
  findings that routing dispatched, and those whose fix a rescan confirmed. A
  finding that a recipe holds back is not in the second collection's dispatches,
  so it counts neither for nor against its precision.
  """

  alias Hypatia.Replay.{Collector, Corpus, Stats}

  @near_copy 0.8
  @margin 0.10
  @resamples 2000
  @seed 20_261_225

  @doc """
  Compare collected rows. `training` rows only serve to leave out fresh files that
  are near copies of files on which the recipes were chosen.
  """
  def run(before, later, training) do
    index = Enum.group_by(training, & &1["category"], & &1["sketch"])
    before = dispatched(before, index)
    later = dispatched(later, index)

    tagged = Enum.map(before.rows, &{:before, &1}) ++ Enum.map(later.rows, &{:after, &1})

    [difference] =
      Stats.cluster_bootstrap(tagged, &elem(&1, 1)["repo"], @resamples, @seed, fn sample ->
        [precision(sample, :after) - precision(sample, :before)]
      end)

    broken = Enum.filter(later.rows, &broken?/1)
    unchecked = Enum.filter(later.rows, &unchecked_workflow?/1)

    %{
      "question" => "NS-06 question 1",
      "before" => summary(before),
      "after" => summary(later),
      "precision_gain" => %{
        "point" => round6(difference.point),
        "low_95" => round6(difference.low),
        "high_95" => round6(difference.high)
      },
      "verified_with_broken_syntax" => Enum.map(broken, &"#{&1["repo"]}/#{&1["file"]}"),
      "workflows_not_linted" => length(unchecked),
      "rules" => %{
        "Q1_1_precision" => difference.point > @margin and difference.low > @margin,
        "Q1_2_verified_fixes" => held(later.rows) >= held(before.rows),
        "Q1_3_syntax" => syntax_rule(broken, unchecked)
      }
    }
  end

  defp dispatched(rows, index) do
    unique =
      rows
      |> Enum.filter(
        &(Corpus.judged?(&1) and &1["strategy_without"] in ["auto_execute", "review"])
      )
      |> Enum.sort_by(& &1["id"])
      |> Enum.uniq_by(&{&1["category"], &1["blob_sha256"] || &1["id"]})

    {copies, kept} =
      Enum.split_with(unique, fn row ->
        index
        |> Map.get(row["category"], [])
        |> Enum.any?(&(Collector.similarity(&1, row["sketch"]) >= @near_copy))
      end)

    %{rows: kept, copies: copies}
  end

  defp summary(%{rows: rows, copies: copies}) do
    %{
      "dispatched" => length(rows),
      "verified" => held(rows),
      "precision" => ratio(held(rows), length(rows)),
      "precision_95" => Stats.wilson(held(rows), length(rows)),
      "repositories" => rows |> Enum.uniq_by(& &1["repo"]) |> length(),
      "by_recipe" =>
        for {recipe, own} <- Enum.group_by(rows, & &1["recipe_id"]), into: %{} do
          {recipe, %{"dispatched" => length(own), "verified" => held(own)}}
        end,
      # Not used for the rules: copies of files on which the recipes were chosen.
      "near_copies_of_training" => %{
        "dispatched" => length(copies),
        "verified" => held(copies)
      }
    }
  end

  defp precision(sample, arm) do
    rows = for {^arm, row} <- sample, do: row
    if rows == [], do: 0.0, else: held(rows) / length(rows)
  end

  defp held(rows), do: Enum.count(rows, &Corpus.verified?/1)

  defp broken?(row),
    do: Corpus.verified?(row) and row["syntax_before"] == true and row["syntax_after"] == false

  # The collector does not lint workflows. A fix of one is no pass of the syntax
  # rule: that takes a run of `actionlint` on the file before and after.
  defp unchecked_workflow?(row),
    do: Corpus.verified?(row) and row["file"] =~ ~r/\.ya?ml$/ and is_nil(row["syntax_after"])

  defp syntax_rule([_ | _], _), do: false
  defp syntax_rule([], [_ | _]), do: "not checked for workflows"
  defp syntax_rule([], []), do: true

  defp ratio(_, 0), do: nil
  defp ratio(a, b), do: round6(a / b)
  defp round6(x), do: Float.round(x / 1, 6)
end
