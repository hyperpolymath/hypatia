# SPDX-License-Identifier: MPL-2.0

defmodule Hypatia.Replay.StatsTest do
  use ExUnit.Case, async: true

  alias Hypatia.Replay.Stats

  test "the Wilson interval matches published values" do
    # 10 of 20: 0.2993 to 0.7007. 0 of 10: 0 to 0.2775.
    assert [low, high] = Stats.wilson(10, 20)
    assert_in_delta low, 0.299298, 1.0e-5
    assert_in_delta high, 0.700702, 1.0e-5
    assert [+0.0, high] = Stats.wilson(0, 10)
    assert_in_delta high, 0.277533, 1.0e-5
    assert Stats.wilson(0, 0) == nil
  end

  test "the bootstrap resamples clusters, is seeded, and widens when clusters agree" do
    # 20 clusters of 10 equal rows carry the information of 20 rows, not 200.
    rows = for c <- 1..20, _ <- 1..10, do: %{c: c, x: rem(c, 2)}
    mean = fn rows -> [Enum.sum(Enum.map(rows, & &1.x)) / length(rows)] end

    [clustered] = Stats.cluster_bootstrap(rows, & &1.c, 500, 7, mean)
    [again] = Stats.cluster_bootstrap(rows, & &1.c, 500, 7, mean)

    [single] =
      Stats.cluster_bootstrap(Enum.with_index(rows), &elem(&1, 1), 500, 7, fn sample ->
        mean.(Enum.map(sample, &elem(&1, 0)))
      end)

    assert clustered == again
    assert clustered.point == 0.5
    assert clustered.high - clustered.low > 2 * (single.high - single.low)
  end

  test "quantiles interpolate, and a shuffle keeps the items" do
    assert Stats.quantile([4, 1, 3, 2], 0.5) == 2.5
    assert Stats.quantile([], 0.5) == nil
    {mixed, _} = Stats.shuffle(Enum.to_list(1..50), Stats.seed(1))
    assert Enum.sort(mixed) == Enum.to_list(1..50)
    refute mixed == Enum.to_list(1..50)
  end
end
