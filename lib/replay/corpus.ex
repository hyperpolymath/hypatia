# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.Replay.Corpus do
  @moduledoc """
  The rows of the K2 replay: loading, removal of copies, and the split.

  The rules are those of NS-04
  (`docs/operations/nesy-reinforcement/NS-04-e5-preregistration.adoc`), which
  were fixed before the estate-wide collection. The split is by repository, and
  a held-out row whose file is a near copy of a training file is removed.

  `build/1` turns collected rows into the corpus: one row for each distinct
  finding, with its `part` (`train`, `held_out` or `near_copy`) and the
  `snapshots` that hold it. That file is what is kept and evaluated.
  """

  alias Hypatia.Replay.Collector

  @salt "e5-2026-12-25/"
  @near_copy 0.8
  @positive "verified"
  @negative ["incomplete", "no_op", "failed"]

  @doc "Read a JSONL file."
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
  Build the corpus from collected rows, each with the `snapshot` it came from.

  `fresh` is an optional set of repositories that replaces the salted split (see
  `side/2`). Returns `{rows, counts}`. The counts say how many rows each rule removed, so
  that a report can account for every collected row.
  """
  def build(collected, fresh \\ nil) do
    collected = Enum.reject(collected, &(side(&1["repo"], fresh) == :spent))
    {judged, unjudged} = Enum.split_with(collected, &judged?/1)
    unique = unique(judged)

    trained =
      unique
      |> Enum.filter(&(side(&1["repo"], fresh) == :train))
      |> Enum.group_by(&kind/1, & &1["sketch"])

    # `repo`, `commit` and `file` name the content already. A long hash can look like
    # a token to a secret scanner, and one did.
    dropped = ["sketch", "snapshot", "blob_sha256"]

    rows =
      for row <- unique do
        row |> Map.put("part", part(row, trained, fresh)) |> Map.drop(dropped)
      end

    parts = Enum.frequencies_by(rows, & &1["part"])

    counts = %{
      "collected" => length(collected),
      "unjudged" => length(unjudged),
      "identical_copies" => length(judged) - length(unique),
      "near_copies_of_training" => Map.get(parts, "near_copy", 0),
      "train" => Map.get(parts, "train", 0),
      "held_out" => Map.get(parts, "held_out", 0)
    }

    {rows, counts}
  end

  @doc "Is the repository in the held-out part?"
  def held_out?(repo) do
    <<n::unsigned-64, _::binary>> = :crypto.hash(:sha256, @salt <> repo)
    rem(n, 10) < 3
  end

  @doc """
  The side of a repository: `:train`, `:held_out` or `:spent`.

  Without a `fresh` set, the salted hash decides. With one (NS-06), its members are
  held out, and the repositories that E5 held out are spent: their results have
  been read, so they are neither trained on nor evaluated again.
  """
  def side(repo, nil), do: if(held_out?(repo), do: :held_out, else: :train)

  def side(repo, fresh) do
    cond do
      MapSet.member?(fresh, repo) -> :held_out
      held_out?(repo) -> :spent
      true -> :train
    end
  end

  defp part(row, trained, fresh) do
    cond do
      side(row["repo"], fresh) == :train ->
        "train"

      trained |> Map.get(kind(row), []) |> Enum.any?(&near_copy?(&1, row["sketch"])) ->
        "near_copy"

      true ->
        "held_out"
    end
  end

  # One row for each recipe, category and file content. The lowest id stays, so
  # the choice does not depend on the order of collection.
  defp unique(rows) do
    rows
    |> Enum.group_by(&{kind(&1), &1["blob_sha256"] || &1["id"]})
    |> Enum.map(fn {_, copies} ->
      copies
      |> Enum.min_by(&{&1["id"], &1["snapshot"]})
      |> Map.put("snapshots", copies |> Enum.map(& &1["snapshot"]) |> Enum.uniq() |> Enum.sort())
    end)
    |> Enum.sort_by(& &1["id"])
  end

  defp kind(row), do: {row["recipe_id"], row["category"]}

  defp near_copy?(a, b), do: Collector.similarity(a, b) >= @near_copy
end
