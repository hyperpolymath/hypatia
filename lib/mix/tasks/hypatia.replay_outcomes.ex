# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Mix.Tasks.Hypatia.ReplayOutcomes do
  @shortdoc "Collect rescan-verified fix outcomes from throwaway clones (E5)"

  @moduledoc """
  Runs the fix script of each routed finding on a throwaway clone, rescans, and
  writes one JSONL row for each finding. See `Hypatia.Replay.Collector`.

      mix hypatia.replay_outcomes --repos repos.txt --fleet ../gitbot-fleet \\
        --scanner /path/to/panic-attack --out rows.jsonl --meta meta.jsonl

  Options:

    * `--repos` - a file with one public repository on each line, as `name` or
      `owner/name`
    * `--ported` - a script of `scripts/fix-scripts/` to use as if the fleet had it
      and its registry named it for the recipes that list it (may be repeated)
    * `--fleet` - a gitbot-fleet checkout (its `scripts/` are run, no more)
    * `--scanner` - the panic-attack binary
    * `--out`, `--meta` - the rows, and one line for each repository
    * `--owner` - the GitHub owner to clone from (default `hyperpolymath`)
    * `--before` - an ISO date: collect at the last commit before it
    * `--jobs` - repositories at a time (default 4)
    * `--blobs` - optional directory that keeps the scanned files
    * `--whole-tree` - run each script on the whole clone (slow; the check that
      the default, files with findings only, gives the same verdicts)

  Repositories that are already in `--meta` are skipped, so an interrupted run
  continues. Nothing is pushed, and nothing enters the outcome log.
  """

  use Mix.Task

  alias Hypatia.Replay.Collector

  @switches [
    repos: :string,
    fleet: :string,
    scanner: :string,
    out: :string,
    meta: :string,
    owner: :string,
    jobs: :integer,
    before: :string,
    blobs: :string,
    whole_tree: :boolean,
    ported: :keep
  ]

  @impl Mix.Task
  def run(argv) do
    {opts, [], []} = OptionParser.parse(argv, strict: @switches)
    Mix.Task.run("app.config")
    {:ok, _} = Application.ensure_all_started(:jason)
    Logger.configure(level: :error)

    fleet = opts |> Keyword.fetch!(:fleet) |> Path.expand()
    scripts = Path.join(fleet, "scripts")
    out = Keyword.fetch!(opts, :out)
    meta = Keyword.fetch!(opts, :meta)
    owner = Keyword.get(opts, :owner, "hyperpolymath")
    if blobs = opts[:blobs], do: File.mkdir_p!(blobs)

    # `unique_integer` is unique inside one VM only. With it, two runs at the same
    # time shared this directory, and each overwrote the recipes of the other.
    work = Path.join(System.tmp_dir!(), "hypatia-replay-#{System.pid()}")
    if File.exists?(work), do: Mix.raise("#{work} is there already: another run, or its remains")
    store = Path.join(work, "store")
    File.mkdir_p!(Path.join(store, "patterns"))
    # The routing reads the shipped recipes and writes a registry of its own.
    File.cp_r!(Hypatia.Paths.recipes(), Path.join(store, "recipes"))
    Application.put_env(:hypatia, :verisimdb_data_path, store)

    {scripts, registry} = ported(scripts, Keyword.get_values(opts, :ported), work)

    collect_opts = [
      before: opts[:before],
      work_dir: work,
      scripts_dir: scripts,
      registry: registry,
      scanner: opts |> Keyword.fetch!(:scanner) |> Path.expand(),
      blob_dir: opts[:blobs],
      whole_tree: Keyword.get(opts, :whole_tree, false)
    ]

    done = done(meta)

    repos =
      opts
      |> Keyword.fetch!(:repos)
      |> File.read!()
      |> String.split("\n", trim: true)
      |> Enum.reject(&MapSet.member?(done, &1))

    repos
    |> Task.async_stream(
      fn repo ->
        full = if String.contains?(repo, "/"), do: repo, else: "#{owner}/#{repo}"
        url = "https://github.com/#{full}"
        {repo, collect(repo, Keyword.put(collect_opts, :url, url))}
      end,
      max_concurrency: Keyword.get(opts, :jobs, 4),
      timeout: :infinity,
      ordered: false
    )
    |> Enum.each(fn {:ok, {repo, result}} -> write(repo, result, out, meta) end)

    File.rm_rf!(work)
  end

  # The fleet's scripts, with the ported ones added to a copy.
  defp ported(scripts, names, work) do
    registry = scripts |> Path.join("fix-script-registry.json") |> File.read!() |> Jason.decode!()

    if names == [] do
      {scripts, registry}
    else
      copy = Path.join(work, "scripts")
      File.cp_r!(scripts, copy)

      for name <- names,
          do: File.cp!(Path.join("scripts/fix-scripts", name), Path.join(copy, name))

      by_recipe =
        for %{"id" => id, "fix_script" => script} <- Hypatia.RecipeMatcher.all_recipes(),
            script in names,
            into: %{},
            do: {id, script}

      {copy, update_in(registry, ["registry", "by_recipe"], &Map.merge(&1, by_recipe))}
    end
  end

  # One broken repository is one error line, not the end of the run.
  defp collect(repo, opts) do
    Collector.collect(repo, opts)
  rescue
    error -> {:error, {:crashed, Exception.message(error) |> String.slice(0, 300)}}
  end

  defp write(_repo, {:ok, meta_row, rows}, out, meta) do
    File.write!(out, Enum.map(rows, &[Jason.encode!(&1), "\n"]), [:append])
    File.write!(meta, [Jason.encode!(meta_row), "\n"], [:append])

    Mix.shell().info(
      "#{meta_row["repo"]}: #{meta_row["findings"]} findings, #{length(rows)} rows"
    )
  end

  defp write(repo, {:error, reason}, _out, meta) do
    row = %{"repo" => repo, "error" => inspect(reason)}
    File.write!(meta, [Jason.encode!(row), "\n"], [:append])
    Mix.shell().info("#{repo}: #{inspect(reason)}")
  end

  defp done(meta) do
    case File.read(meta) do
      {:ok, text} ->
        text |> String.split("\n", trim: true) |> MapSet.new(&Jason.decode!(&1)["repo"])

      {:error, :enoent} ->
        MapSet.new()
    end
  end
end
