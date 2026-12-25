# SPDX-License-Identifier: MPL-2.0
# Controlled inputs for the pass rule of NS-04. They show that the rule can say
# no; they are not evidence about the network.

defmodule Hypatia.Replay.EvaluateTest do
  use ExUnit.Case, async: true

  alias Hypatia.Replay.Evaluate

  # 40 repositories with 10 findings each; 3 in 10 fixes hold. Routing sends all.
  # `score` gives the network's probability for a finding from its truth.
  defp judged(score, overrides \\ fn row -> row end) do
    for repo <- 1..40, i <- 1..10 do
      held = i <= 3
      p = score.(held, i)

      row = %{
        repo: repo,
        recipe: "r",
        held: held,
        s0: true,
        s1: true,
        b: false,
        probability: p,
        novel: false
      }

      row = overrides.(row)
      sent = Evaluate.neural_decision(row.s1, row.probability, row.novel)
      Map.merge(row, %{n: sent, table: sent})
    end
  end

  defp perfect(held, _i), do: if(held, do: 0.99, else: 0.01)

  test "a network that knows which fixes hold passes every rule" do
    result = judged(&perfect/2) |> Evaluate.compare()
    assert result["pass"]
    assert result["arms"]["S0"]["precision"] == 0.3
    assert result["arms"]["N"]["precision"] == 1.0
    assert result["shuffled"]["pass_share"] == 0.0
    assert Evaluate.finish(result, result)["pass"]
    refute Evaluate.finish(result, Map.put(result, "seed", 0))["pass"]
  end

  test "an inert network fails: it changes nothing" do
    result = judged(fn _, _ -> 0.99 end) |> Evaluate.compare()
    refute result["pass"]
    refute result["rules"]["R2_precision"]
    refute result["rules"]["R3_decisions"]
    assert result["precision_over_S0"]["point"] == 0.0
  end

  test "a network whose output says nothing about the truth fails" do
    # It sends every finding of half the repositories, good fixes and bad alike.
    by_repo = fn row -> %{row | probability: if(rem(row.repo, 2) == 0, do: 0.99, else: 0.01)} end
    result = judged(fn _, _ -> 0.5 end, by_repo) |> Evaluate.compare()
    refute result["rules"]["R2_precision"]
    refute result["pass"]
  end

  test "a network that holds everything has no precision, and that is a failure" do
    result = judged(fn _, _ -> 0.01 end) |> Evaluate.compare()
    assert result["arms"]["N"]["precision"] == nil
    refute result["rules"]["R2_precision"]
    refute result["rules"]["R4_recall"]
    refute result["rules"]["R5_shuffled_control"]
  end

  test "a network that buys precision with most of the good fixes fails on recall" do
    result =
      judged(fn held, i -> if(held and i == 1, do: 0.99, else: 0.01) end) |> Evaluate.compare()

    assert result["rules"]["R2_precision"]
    refute result["rules"]["R4_recall"]
    refute result["pass"]
  end

  test "a lookup table that does as well takes the credit away" do
    result = judged(&perfect/2, fn row -> %{row | b: row.held} end) |> Evaluate.compare()
    assert result["rules"]["R2_precision"]
    refute result["rules"]["R6_lookup_control"]
    refute result["pass"]
  end

  test "a gain that the maturity gate makes is not the network's" do
    # The gate alone already holds what does not hold up.
    result =
      judged(fn _, _ -> 0.99 end, fn row -> %{row | s1: row.held} end) |> Evaluate.compare()

    assert result["precision_over_S0"]["point"] > 0.5
    refute result["rules"]["R2_precision"]
    refute result["rules"]["R3_decisions"]
  end

  test "too few findings fail, however good the network" do
    result = judged(&perfect/2) |> Enum.take(100) |> Evaluate.compare()
    refute result["rules"]["R1_size"]
    refute result["pass"]
  end

  test "a decision table that differs from production fails" do
    [first | rest] = judged(&perfect/2)
    result = Evaluate.compare([%{first | table: not first.table} | rest])
    refute result["rules"]["R0_table_matches_production"]
    refute result["pass"]
  end
end
