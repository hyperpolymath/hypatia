# SPDX-License-Identifier: MPL-2.0
# Controlled rows: they test the comparison, and say nothing about a recipe.

defmodule Hypatia.Replay.CompareTest do
  use ExUnit.Case, async: true

  alias Hypatia.Replay.{Collector, Compare}

  defp row(repo, i, verdict, extra \\ %{}) do
    text = Enum.map_join(1..40, "\n", &"#{repo} #{i} line #{&1}")

    Map.merge(
      %{
        "id" => "#{repo}-#{i}",
        "repo" => "r#{repo}",
        "recipe_id" => "recipe-a",
        "category" => "PathTraversal",
        "file" => "a#{i}.sh",
        "blob_sha256" => "#{repo}-#{i}",
        "sketch" => Collector.sketch(text),
        "strategy_without" => "review",
        "verdict" => verdict
      },
      extra
    )
  end

  defp rows(range, verdict), do: for(repo <- 1..20, i <- range, do: row(repo, i, verdict))

  test "holding back what does not hold raises precision and loses no fix" do
    good = rows(1..2, "verified")
    result = Compare.run(good ++ rows(3..10, "no_op"), good, [])
    assert result["before"]["precision"] == 0.2
    assert result["after"]["precision"] == 1.0
    assert Enum.all?(Map.values(result["rules"]))
  end

  test "precision that is bought with good fixes fails" do
    before = rows(1..2, "verified") ++ rows(3..10, "no_op")
    result = Compare.run(before, rows(1..1, "verified"), [])
    assert result["rules"]["Q1_1_precision"]
    refute result["rules"]["Q1_2_verified_fixes"]
  end

  test "no change fails, and so does a fix that breaks a file" do
    same = rows(1..2, "verified") ++ rows(3..10, "no_op")
    refute Compare.run(same, same, [])["rules"]["Q1_1_precision"]

    broken = row(1, 1, "verified", %{"syntax_before" => true, "syntax_after" => false})
    refute Compare.run(same, [broken], [])["rules"]["Q1_3_syntax"]
  end

  test "a fixed workflow that nobody linted is no pass of the syntax rule" do
    fixed = row(1, 1, "verified", %{"file" => ".github/workflows/a.yml"})
    result = Compare.run([], [fixed], [])
    assert result["rules"]["Q1_3_syntax"] == "not checked for workflows"
    assert result["workflows_not_linted"] == 1
  end

  test "a report is no dispatch, a copy is one row, and a near copy of training is left out" do
    held = row(1, 1, "no_op", %{"strategy_without" => "report_only"})
    copy = %{row(1, 2, "verified") | "id" => "copy", "repo" => "other"}
    later = [held, row(1, 2, "verified"), copy, row(1, 3, "verified")]
    result = Compare.run(later, later, [row(1, 3, "no_op")])
    assert result["after"]["dispatched"] == 1
    assert result["after"]["near_copies_of_training"] == %{"dispatched" => 1, "verified" => 1}
  end
end
