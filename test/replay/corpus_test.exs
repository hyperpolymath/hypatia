# SPDX-License-Identifier: MPL-2.0

defmodule Hypatia.Replay.CorpusTest do
  use ExUnit.Case, async: true

  alias Hypatia.Replay.{Collector, Corpus}

  defp row(id, repo, text, overrides \\ %{}) do
    Map.merge(
      %{
        "id" => id,
        "repo" => repo,
        "recipe_id" => "recipe-a",
        "category" => "PathTraversal",
        "blob_sha256" => :crypto.hash(:sha256, text) |> Base.encode16(),
        "sketch" => Collector.sketch(text),
        "verdict" => "no_op"
      },
      overrides
    )
  end

  defp repo(held_out?) do
    Enum.find(Stream.map(1..1000, &"repo-#{&1}"), &(Corpus.held_out?(&1) == held_out?))
  end

  defp text(from, to), do: Enum.map_join(from..to, "\n", &"line number #{&1}")

  describe "verdict/4 reads the rescan, not the exit code" do
    test "a finding that is gone after a change is verified" do
      assert Collector.verdict(0, true, true, 0) == "verified"
    end

    test "exit 0 with the weak point still there is never verified" do
      assert Collector.verdict(1, true, true, 0) == "incomplete"
      assert Collector.verdict(1, false, true, 0) == "no_op"
      assert Collector.verdict(1, false, false, 0) == "no_op"
    end

    test "a crash is a failure while the weak point remains" do
      assert Collector.verdict(2, true, true, 1) == "failed"
    end

    test "no change, or no time, is no truth" do
      assert Collector.verdict(0, false, false, 0) == "unjudged"
      assert Collector.verdict(0, true, true, 124) == "unjudged"
      assert Collector.verdict(1, false, false, 137) == "unjudged"
    end
  end

  test "about three repositories in ten are held out, and the choice is stable" do
    share = Enum.count(1..2000, &Corpus.held_out?("r#{&1}")) / 2000
    assert_in_delta share, 0.3, 0.04
    assert Enum.all?(1..50, &(Corpus.held_out?("r#{&1}") == Corpus.held_out?("r#{&1}")))
  end

  test "no repository is on both sides" do
    rows = for i <- 1..400, do: row("#{i}", "r#{rem(i, 40)}", "distinct text #{i}")
    split = Corpus.split(rows)
    train = MapSet.new(split.train, & &1["repo"])
    held = MapSet.new(split.held_out, & &1["repo"])
    assert MapSet.disjoint?(train, held)
    assert MapSet.size(train) > 0 and MapSet.size(held) > 0
  end

  test "an identical copy is one row, whatever the order" do
    rows = for id <- ~w(c a b), do: row(id, "r-#{id}", "same text")
    one = Corpus.split(rows)
    two = Corpus.split(Enum.reverse(rows))
    assert one == two
    assert [%{"id" => "a"}] = one.train ++ one.held_out
    assert one.counts["identical_copies"] == 2
  end

  test "a near copy of a training file is not held out, a different file is" do
    train = row("1", repo(false), text(1, 100))
    near = row("2", repo(true), text(1, 100) <> "\none more line")
    far = row("3", repo(true), text(500, 600))
    split = Corpus.split([train, near, far])
    assert Enum.map(split.held_out, & &1["id"]) == ["3"]
    assert split.counts["near_copies_of_training"] == 1
  end

  test "a near copy under another recipe stays" do
    train = row("1", repo(false), text(1, 100))
    other = row("2", repo(true), text(1, 101), %{"recipe_id" => "recipe-b"})
    assert [%{"id" => "2"}] = Corpus.split([train, other]).held_out
  end

  test "an unjudged row is counted and not used" do
    split = Corpus.split([row("1", "r", "x", %{"verdict" => "unjudged"})])
    assert split.train == [] and split.held_out == []
    assert split.counts["unjudged"] == 1
    assert split.counts["collected"] == 1
  end

  test "similarity estimates the Jaccard index" do
    a = Collector.sketch(text(1, 1000))
    assert Collector.similarity(a, a) == 1.0
    assert Collector.similarity(a, Collector.sketch(text(2001, 3000))) == 0.0
    # 500 shared of 1500 distinct lines.
    assert_in_delta Collector.similarity(a, Collector.sketch(text(501, 1500))), 1 / 3, 0.25
  end
end
