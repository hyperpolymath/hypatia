# SPDX-License-Identifier: MPL-2.0
# The corpus and the receipt in this repository belong together: the network that
# production trains is the one that the receipt measured, and the evidence of the
# Kautz checker is what the script writes from that receipt.

defmodule Hypatia.Replay.ShippedReceiptTest do
  use ExUnit.Case, async: true

  alias Hypatia.Neural.FixOutcome
  alias Hypatia.Replay.Corpus

  @repo Path.expand("../..", __DIR__)
  @tool Path.join(@repo, "tools/kautz-level")
  @corpus Path.join(@repo, "data/verisim/replay/e5-2026-12-25.jsonl")

  setup_all do
    receipt = @tool |> Path.join("e5-receipt.json") |> File.read!() |> Jason.decode!()
    %{receipt: receipt, rows: Corpus.load(@corpus)}
  end

  test "production trains on exactly the examples that the receipt names", %{receipt: receipt} do
    examples = FixOutcome.training_examples(Path.join(@repo, "data/verisim"))
    assert length(examples) == receipt["network"]["training_rows"]
    assert FixOutcome.digest(examples) == receipt["network"]["training_digest"]
  end

  test "the counts of the receipt are the counts of the corpus", %{receipt: receipt, rows: rows} do
    for {part, key} <- [{"train", "train"}, {"held_out", "held_out"}] do
      own = Enum.filter(rows, &(&1["part"] == part))
      assert length(own) == receipt[key]["rows"]
      assert Enum.frequencies_by(own, & &1["verdict"]) == receipt[key]["verdicts"]
    end

    held_out = rows |> Enum.filter(&(&1["part"] == "held_out")) |> MapSet.new(& &1["repo"])
    train = rows |> Enum.filter(&(&1["part"] == "train")) |> MapSet.new(& &1["repo"])
    assert MapSet.disjoint?(held_out, train)
    assert Enum.all?(rows, &(Corpus.held_out?(&1["repo"]) == (&1["part"] != "train")))
  end

  test "the evidence file is the script's output for this receipt" do
    out = Path.join(System.tmp_dir!(), "evidence-#{System.unique_integer([:positive])}.json")
    on_exit(fn -> File.rm(out) end)
    evidence = Path.join(@tool, "hypatia-evidence.json")
    written = evidence |> File.read!() |> Jason.decode!()

    {_, 0} =
      System.cmd("bash", [
        Path.join(@tool, "evidence_from_receipt.sh"),
        "--receipt",
        Path.join(@tool, "e5-receipt.json"),
        "--evidence",
        evidence,
        "--dispatch-dir",
        Path.join(@repo, "data/verisim/dispatch"),
        "--as-of",
        written["provisional_k2"]["as_of"],
        "--out",
        out
      ])

    assert File.read!(out) == File.read!(evidence)
  end
end
