# SPDX-License-Identifier: MPL-2.0
# Controlled rows: they test what counts and when the ledger may be read, and say
# nothing about the network.

defmodule Hypatia.Replay.LiveTest do
  use ExUnit.Case, async: true

  alias Hypatia.Replay.{Collector, Live}

  @repos MapSet.new(["a", "b"])

  defp text(name), do: Enum.map_join(1..40, "\n", &"#{name} line #{&1}")

  defp row(repo, file, name, extra \\ %{}) do
    Map.merge(
      %{
        "id" => "#{repo}-#{file}-#{name}",
        "repo" => repo,
        "file" => file,
        "recipe_id" => "r",
        "category" => "PathTraversal",
        "blob_sha256" => :crypto.hash(:sha256, name) |> Base.encode16(case: :lower),
        "sketch" => Collector.sketch(text(name)),
        "verdict" => "verified"
      },
      extra
    )
  end

  defp ids({rows, _}), do: Enum.map(rows, & &1["id"])

  describe "a finding counts" do
    test "when it is judged and its repository is on the list" do
      rows = [
        row("a", "x", "1"),
        row("c", "x", "2"),
        row("a", "y", "3", %{"verdict" => "unjudged"})
      ]

      {admitted, counts} = Live.admit(rows, [], [], @repos)
      assert Enum.map(admitted, & &1["id"]) == ["a-x-1"]
      assert %{"not_listed" => 1, "unjudged" => 1, "admitted" => 1} = counts
      refute Map.has_key?(hd(admitted), "blob_sha256")
    end

    test "once, also when its file is edited or copied to another place" do
      {ledger, _} = Live.admit([row("a", "x", "1")], [], [], @repos)

      later = [
        row("a", "x", "1"),
        row("a", "x", "edited"),
        row("b", "z", "1"),
        row("b", "x", "new")
      ]

      assert ids(Live.admit(later, ledger, [], @repos)) == ["b-x-new"]
    end

    test "not when the network trained on a near copy, or when it was read before" do
      known = [Live.known(row("t", "x", "1"))]
      near = row("a", "x", "1b", %{"sketch" => Collector.sketch(text("1") <> "\nmore")})
      assert ids(Live.admit([near, row("a", "y", "2")], [], known, @repos)) == ["a-y-2"]
      other = Map.put(near, "recipe_id", "another")
      assert ids(Live.admit([other], [], known, @repos)) == ["a-x-1b"]
    end
  end

  defp ledger(days, fun \\ & &1) do
    for i <- 0..239 do
      fun.(%{
        "id" => "#{i}",
        "repo" => "r#{rem(i, 24)}",
        "week" => Enum.at(days, rem(i, length(days))),
        "verdict" => if(rem(i, 5) == 0, do: "verified", else: "no_op"),
        "arms" => %{"s0" => rem(i, 5) in [0, 1], "n" => false}
      })
    end
  end

  @days ["2027-01-03", "2027-01-10", "2027-01-17", "2027-01-24"]

  describe "the ledger may be read" do
    test "when it is large enough and has findings in each of the last 4 weeks" do
      assert {true, counts} = Live.readiness(ledger(@days), "2027-01-24")
      assert %{"rows" => 240, "held" => 48, "of_those_not_held" => 48} = counts
    end

    test "not with a week missing, too few rows, or too few wrong dispatches" do
      refute @days |> Enum.drop(1) |> ledger() |> Live.readiness("2027-01-24") |> elem(0)
      refute @days |> ledger() |> Enum.take(199) |> Live.readiness("2027-01-24") |> elem(0)
      right = ledger(@days, &put_in(&1, ["arms", "s0"], &1["verdict"] == "verified"))
      refute right |> Live.readiness("2027-01-24") |> elem(0)
    end

    test "whatever the network decided" do
      kind = ledger(@days, &put_in(&1, ["arms", "n"], &1["verdict"] == "verified"))
      assert Live.readiness(kind, "2027-01-24") == Live.readiness(ledger(@days), "2027-01-24")
    end

    test "and a weekly run takes no reading before that" do
      assert Live.read_when_ready(ledger(["2027-01-24"]), nil, "2027-01-24") == nil
    end

    test "and reading it too early stops" do
      assert_raise ArgumentError, ~r/not ready/, fn ->
        Live.read(ledger(["2027-01-24"]), nil, "2027-01-24")
      end
    end
  end

  test "a network with other training rows or other outputs is another network" do
    mark = %{"training_digest" => "x", "probes" => %{"1" => 0.5}}
    assert Live.same_network?(mark, put_in(mark, ["probes", "1"], 0.50001))
    refute Live.same_network?(mark, put_in(mark, ["probes", "1"], 0.51))
    refute Live.same_network?(mark, %{mark | "training_digest" => "y"})
  end
end
