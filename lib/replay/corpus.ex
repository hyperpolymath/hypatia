# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.Replay.Corpus do
  @moduledoc """
  The rows of the K2 replay: loading, removal of copies, and the split.

  The rules are those of NS-04
  (`docs/operations/nesy-reinforcement/NS-04-e5-preregistration.adoc`), which
  were fixed before the estate-wide collection. The split is by repository, and
  a held-out row whose file is a near copy of a training file is removed.
  """

  alias Hypatia.Replay.Collector

  @salt "e5-2026-12-25/"
  @near_copy 0.8
  @positive "verified"
  @negative ["incomplete", "no_op", "failed"]

  @doc "Read a JSONL file of `Hypatia.Replay.Collector` rows."
  def load(path) do
    path
    |> File.stream!()
    |> Stream.reject(&(String.trim(&1) == ""))
    |> Enum.map(&Jason.decode!/1)
  end

  @doc "Does the rescan give this row a truth?"
  def judged?(%{"verdict" => verdict}), do: verdict in [@positive | @negative]

  @doc "The truth of a judged row: did the fix hold?"
  def verified?(%{"verdict" => verdict}), do: verdict == @positive

  @doc """
  Split the rows into `%{train: rows, held_out: rows, counts: map}`.

  The counts say how many rows each rule removed, so that a report can account
  for every collected row.
  """
  def split(rows) do
    {judged, unjudged} = Enum.split_with(rows, &judged?/1)
    unique = unique(judged)
    {held_out, train} = Enum.split_with(unique, &held_out?(&1["repo"]))
    index = Enum.group_by(train, &kind/1, & &1["sketch"])

    {copies, held_out} =
      Enum.split_with(held_out, fn row ->
        index |> Map.get(kind(row), []) |> Enum.any?(&near_copy?(&1, row["sketch"]))
      end)

    %{
      train: train,
      held_out: held_out,
      counts: %{
        "collected" => length(rows),
        "unjudged" => length(unjudged),
        "identical_copies" => length(judged) - length(unique),
        "near_copies_of_training" => length(copies),
        "train" => length(train),
        "held_out" => length(held_out)
      }
    }
  end

  @doc "Is the repository in the held-out part?"
  def held_out?(repo) do
    <<n::unsigned-64, _::binary>> = :crypto.hash(:sha256, @salt <> repo)
    rem(n, 10) < 3
  end

  # One row for each recipe, category and file content. The lowest id stays, so
  # the choice does not depend on the order of collection.
  defp unique(rows) do
    rows
    |> Enum.sort_by(& &1["id"])
    |> Enum.uniq_by(&{kind(&1), &1["blob_sha256"] || &1["id"]})
  end

  defp kind(row), do: {row["recipe_id"], row["category"]}

  defp near_copy?(a, b), do: Collector.similarity(a, b) >= @near_copy
end
