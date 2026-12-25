# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Mix.Tasks.Hypatia.LiveTest do
  @shortdoc "The weekly live test of the K2 rung (NS-08)"

  @moduledoc """
  The weekly live test of the K2 rung. The rules are in
  `docs/operations/nesy-reinforcement/NS-08-live-weekly-preregistration.adoc`.

      # one week: collected rows -> the new rows of the ledger, with every decision.
      # When the ledger is ready with them, the reading is taken at once: RECEIPT is
      # written then, and only then.
      mix hypatia.live_test --collected rows.jsonl --ledger ledger.jsonl \\
        --date 2026-12-27 --out new.jsonl --receipt receipt.json

      # the counts that say whether the ledger may be read
      mix hypatia.live_test --status --ledger ledger.jsonl --date 2027-01-24

      # the reading again, for a check; it stops when the ledger is not ready
      mix hypatia.live_test --ledger ledger.jsonl --date 2027-01-24 --receipt receipt.json

  `data/verisim/live/` holds the test repositories, the files that do not count
  (`known.jsonl`) and the mark of the fixed network. A network with another mark stops
  the task: a changed network needs a new test. `--mark` prints the mark.
  """

  use Mix.Task

  alias Hypatia.Replay.{Corpus, Evaluate, Live, Store}

  @live "data/verisim/live"
  @training "data/verisim/replay"

  @impl Mix.Task
  def run(argv) do
    {opts, [], []} =
      OptionParser.parse(argv,
        strict: [
          collected: :string,
          ledger: :string,
          date: :string,
          out: :string,
          receipt: :string,
          status: :boolean,
          mark: :boolean
        ]
      )

    Mix.Task.run("app.config")
    {:ok, _} = Application.ensure_all_started(:jason)
    Logger.configure(level: :error)

    cond do
      opts[:mark] -> with_network(fn _, _, mark -> print(mark) end, nil)
      opts[:status] -> opts |> ledger() |> Live.readiness(date(opts)) |> status()
      opts[:collected] -> decide(opts)
      true -> read(opts)
    end
  end

  defp decide(opts) do
    ledger = ledger(opts)
    date = date(opts)
    if Enum.any?(ledger, &(&1["week"] >= date)), do: Mix.raise("#{date} is not a new week")

    listed =
      @live |> Path.join("repositories.txt") |> File.read!() |> String.split("\n", trim: true)

    known = Corpus.load(Path.join(@live, "known.jsonl"))
    collected = opts |> Keyword.fetch!(:collected) |> load()
    {rows, counts} = Live.admit(collected, ledger, known, MapSet.new(listed))

    # The rows as the ledger will hold them, so that a later reading sees the same.
    week = fn head, store, _ ->
      new = rows |> Live.decide(head, store, date) |> Jason.encode!() |> Jason.decode!()
      {new, Live.read_when_ready(ledger ++ new, head, date)}
    end

    {new, receipt} = with_network(week, fixed_mark())
    File.write!(Keyword.fetch!(opts, :out), Enum.map(new, &[Jason.encode!(&1), "\n"]))
    print(counts)
    status(Live.readiness(ledger ++ new, date))
    if receipt && opts[:receipt], do: write(receipt, opts[:receipt])
  end

  defp read(opts) do
    ledger = ledger(opts)

    receipt =
      with_network(fn head, _, _ -> Live.read(ledger, head, date(opts)) end, fixed_mark())

    write(receipt, Keyword.fetch!(opts, :receipt))
  end

  defp write(receipt, path) do
    File.write!(path, [Jason.encode!(receipt), "\n"])
    Mix.shell().info("pass: #{receipt["pass"]}")
    for {rule, held} <- Enum.sort(receipt["rules"]), do: Mix.shell().info("  #{rule}: #{held}")
  end

  # The network that production trains from the shipped corpus.
  defp with_network(fun, wanted) do
    train =
      @training
      |> Path.join("*.jsonl")
      |> Path.wildcard()
      |> Enum.flat_map(&Corpus.load/1)
      |> Enum.filter(&(&1["part"] == "train"))

    Store.with_store("live", fn store ->
      head = Evaluate.train(train, store)
      mark = Live.mark(head, train)

      if wanted && not Live.same_network?(mark, wanted),
        do: Mix.raise("this is not the network of the test: a changed network needs a new test")

      fun.(head, store, mark)
    end)
  end

  defp fixed_mark, do: @live |> Path.join("network.json") |> File.read!() |> Jason.decode!()
  defp ledger(opts), do: opts |> Keyword.fetch!(:ledger) |> load()
  defp load(path), do: if(File.exists?(path), do: Corpus.load(path), else: [])

  defp date(opts) do
    date = Keyword.fetch!(opts, :date)
    _ = Date.from_iso8601!(date)
    date
  end

  defp status({ready, counts}), do: print(Map.put(counts, "ready", ready))
  defp print(map), do: map |> Jason.encode!(pretty: true) |> Mix.shell().info()
end
