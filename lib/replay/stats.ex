# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.Replay.Stats do
  @moduledoc "Intervals and seeded resampling for the K2 replay. Pure functions."

  @z 1.959963984540054

  @doc "The Wilson 95% interval of `hits` in `total`, as `[low, high]`, or nil for no trials."
  def wilson(_hits, 0), do: nil

  def wilson(hits, total) do
    p = hits / total
    z2 = @z * @z
    middle = (p + z2 / (2 * total)) / (1 + z2 / total)

    half =
      @z * :math.sqrt(p * (1 - p) / total + z2 / (4 * total * total)) / (1 + z2 / total)

    [Float.round(max(middle - half, 0.0), 6), Float.round(min(middle + half, 1.0), 6)]
  end

  @doc """
  A percentile bootstrap that resamples whole clusters.

  `statistic` maps a list of rows to a list of numbers. Returns one
  `%{point: x, low: x, high: x}` for each number, where `point` is the statistic
  of the rows as they are.
  """
  def cluster_bootstrap(rows, cluster, resamples, seed, statistic) do
    clusters = rows |> Enum.group_by(cluster) |> Enum.sort() |> Enum.map(&elem(&1, 1))
    pool = List.to_tuple(clusters)
    size = tuple_size(pool)

    {samples, _} =
      Enum.map_reduce(1..resamples, seed(seed), fn _, state ->
        {drawn, state} =
          Enum.flat_map_reduce(1..size//1, state, fn _, state ->
            {i, state} = :rand.uniform_s(size, state)
            {elem(pool, i - 1), state}
          end)

        {statistic.(drawn), state}
      end)

    Enum.zip_with([statistic.(rows) | samples], fn [point | draws] ->
      %{point: point, low: quantile(draws, 0.025), high: quantile(draws, 0.975)}
    end)
  end

  @doc "The quantile of a list, by linear interpolation. Nil for an empty list."
  def quantile([], _q), do: nil

  def quantile(values, q) do
    sorted = values |> Enum.sort() |> List.to_tuple()
    position = q * (tuple_size(sorted) - 1)
    below = trunc(position)
    above = min(below + 1, tuple_size(sorted) - 1)
    low = elem(sorted, below)
    low + (position - below) * (elem(sorted, above) - low)
  end

  @doc "A random state that depends on the seed alone."
  def seed(seed), do: :rand.seed_s(:exsss, {seed, seed + 1, seed + 2})

  @doc "Shuffle a list with an explicit random state."
  def shuffle(list, state) do
    {keyed, state} =
      Enum.map_reduce(list, state, fn item, state ->
        {key, state} = :rand.uniform_s(state)
        {{key, item}, state}
      end)

    {keyed |> Enum.sort_by(&elem(&1, 0)) |> Enum.map(&elem(&1, 1)), state}
  end
end
