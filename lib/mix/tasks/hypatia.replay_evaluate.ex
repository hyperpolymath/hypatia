# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Mix.Tasks.Hypatia.ReplayEvaluate do
  @shortdoc "Run the K2 replay (E5) on a corpus and write its receipt"

  @moduledoc """
  Compares dispatch with and without the neural part on rescan-verified outcomes.
  The arms and the pass rule are those of NS-04; see `Hypatia.Replay.Evaluate`.

      # collected rows of several snapshots -> the corpus
      mix hypatia.replay_evaluate --corpus corpus.jsonl \\
        --collected 2026-06-30=june.jsonl --collected 2026-12-25=today.jsonl

      # the corpus -> the receipt
      mix hypatia.replay_evaluate --corpus corpus.jsonl --receipt receipt.json

  `--fresh FILE` names the held-out repositories, one on each line, in place of the
  salted split (NS-06).

      # NS-06 question 1: two collections of the same repositories
      mix hypatia.replay_evaluate --compare out.json --before old.jsonl \\
        --after new.jsonl --training train.jsonl

  The evaluation runs twice, and rule R7 compares the two receipts. It exits 0
  whether E5 passes or not: a failed E5 is a result. It runs in a throwaway
  store, dispatches nothing and changes no evidence file
  (`tools/kautz-level/evidence_from_receipt.sh` does that).
  """

  use Mix.Task

  alias Hypatia.Neural.{
    Blackboard,
    Coordinator,
    GraphNeuralNetwork,
    SequenceModel,
    VariationalAutoencoder
  }

  alias Hypatia.Replay.{Compare, Corpus, Evaluate}

  @impl Mix.Task
  def run(argv) do
    {opts, [], []} =
      OptionParser.parse(argv,
        strict: [
          corpus: :string,
          collected: :keep,
          receipt: :string,
          fresh: :string,
          compare: :string,
          before: :keep,
          after: :keep,
          training: :keep
        ]
      )

    Mix.Task.run("app.config")
    {:ok, _} = Application.ensure_all_started(:jason)
    Logger.configure(level: :error)
    if out = opts[:compare], do: compare(opts, out), else: evaluate_corpus(opts)
  end

  defp compare(opts, out) do
    rows = fn key -> opts |> Keyword.get_values(key) |> Enum.flat_map(&Corpus.load/1) end
    result = Compare.run(rows.(:before), rows.(:after), rows.(:training))
    File.write!(out, [canonical(result), "\n"])
    for {rule, held} <- Enum.sort(result["rules"]), do: Mix.shell().info("  #{rule}: #{held}")
  end

  defp evaluate_corpus(opts) do
    corpus = Keyword.fetch!(opts, :corpus)

    fresh =
      opts[:fresh] &&
        opts[:fresh] |> File.read!() |> String.split("\n", trim: true) |> MapSet.new()

    case Keyword.get_values(opts, :collected) do
      [] -> :ok
      collected -> build(collected, corpus, fresh)
    end

    if receipt = opts[:receipt], do: evaluate(corpus, receipt, fresh)
  end

  defp build(collected, corpus, fresh) do
    {rows, counts} =
      collected
      |> Enum.flat_map(fn spec ->
        [snapshot, path] = String.split(spec, "=", parts: 2)
        path |> Corpus.load() |> Enum.map(&Map.put(&1, "snapshot", snapshot))
      end)
      |> Corpus.build(fresh)

    File.mkdir_p!(Path.dirname(corpus))
    File.write!(corpus, Enum.map(rows, &[canonical(&1), "\n"]))
    Mix.shell().info(canonical(counts))
  end

  defp evaluate(corpus, receipt, fresh) do
    # `unique_integer` repeats between VMs, so two runs could share a store. `mkdir!`
    # stops when the directory is there already.
    store = Path.join(System.tmp_dir!(), "hypatia-e5-#{System.pid()}")
    File.mkdir!(store)
    File.cp_r!(Hypatia.Paths.recipes(), Path.join(store, "recipes"))
    Application.put_env(:hypatia, :verisimdb_data_path, store)

    for process <- [Blackboard, GraphNeuralNetwork, VariationalAutoencoder, SequenceModel],
        do: {:ok, _} = process.start_link([])

    {:ok, _} = Coordinator.start_link([])

    rows = Corpus.load(corpus)
    first = Evaluate.run(rows, store, fresh)
    second = Evaluate.run(rows, store, fresh)
    result = Evaluate.finish(first, second)

    File.mkdir_p!(Path.dirname(receipt))
    File.write!(receipt, [canonical(result), "\n"])
    File.rm_rf!(store)
    Mix.shell().info("pass: #{result["pass"]}")
    for {rule, held} <- Enum.sort(result["rules"]), do: Mix.shell().info("  #{rule}: #{held}")
  end

  # Sorted keys and no spaces, so that equal content is equal bytes.
  defp canonical(term), do: term |> ordered() |> Jason.encode!()

  defp ordered(%{} = map) do
    map
    |> Enum.sort_by(fn {key, _} -> to_string(key) end)
    |> Enum.map(fn {key, value} -> {to_string(key), ordered(value)} end)
    |> Jason.OrderedObject.new()
  end

  defp ordered(list) when is_list(list), do: Enum.map(list, &ordered/1)
  defp ordered(value), do: value
end
