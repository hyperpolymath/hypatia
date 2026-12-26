# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.Replay.Collector do
  @moduledoc """
  Produces rescan-verified outcomes for the K2 replay (experiment E5).

  The outcome logs of the estate hold no rescan-verified row, so true outcomes
  have to be made. For one repository this module:

  1. clones the public repository, depth 1, into a throwaway directory;
  2. scans it with panic-attack;
  3. routes each finding with the production code (`PatternRegistry`,
     `TriangleRouter`, `DispatchManifest`);
  4. runs the fix script that dispatch would run, on that throwaway tree, with
     no network and an empty home directory;
  5. scans the tree again and judges each finding by what the second scan says,
     never by the exit code of the script;
  6. resets the tree before the next script.

  Nothing is committed or pushed, and the quarantined fleet runner is not
  called. A row is an observation of what the recipe does to a real finding. It
  is not a production dispatch, and it never enters the outcome log.

  ## Verdicts

    * `verified`: the script changed the repository and the rescan has no weak
      point of the category in the file.
    * `incomplete`: the script changed the file, and a weak point of the
      category is still there.
    * `no_op`: the script did not change the file, and the weak point is still
      there.
    * `failed`: the script exited non-zero and the weak point is still there.
    * `unjudged`: there is no truth to read (the finding names no file, it
      vanished although nothing changed, or the script ran out of time). Such a
      row is counted and not used.
  """

  alias Hypatia.{DispatchManifest, PatternRegistry, TriangleRouter}
  alias Hypatia.Neural.FixOutcome

  @sketch_size 32
  @script_seconds 300
  # Scripts that read other files of the repository before they change one. On the
  # small tree of `fix/6` they would change what the whole tree makes them refuse.
  @reads_the_tree ["fix-workflow-tmp.sh"]
  # What `timeout` exits with when the time is up.
  @timed_out [124, 137]

  @doc """
  Collect the rows of one repository.

  Options: `:url` (what to clone), `:before` (optional ISO date: take the last
  commit before it), `:work_dir`, `:scripts_dir` (the fleet's
  `scripts/` directory), `:registry` (its decoded `fix-script-registry.json`),
  `:scanner` (path of panic-attack), `:blob_dir` (optional, keeps the scanned
  files), `:whole_tree` (see `fix/6`). Returns `{:ok, meta, rows}` or `{:error, reason}`.
  """
  def collect(repo, opts) do
    # A directory of its own: a repository may be called `scripts` or `store`.
    root = Path.join([Keyword.fetch!(opts, :work_dir), "repos", repo])
    tree = Path.join(root, repo)
    File.rm_rf!(root)
    File.mkdir_p!(Path.join(root, "home"))

    try do
      with :ok <- sandbox(root),
           :ok <- clone(Keyword.fetch!(opts, :url), opts[:before], tree, root),
           {:ok, commit, committed_at} <- head(tree, root),
           {:ok, scan} <- scan(tree, opts) do
        findings = findings(scan)
        actions = route(findings, repo, tree, scan, opts)
        {rows, scripts} = execute(actions, findings, tree, root, opts)

        meta = %{
          "repo" => repo,
          "commit" => commit,
          "committed_at" => committed_at,
          "findings" => length(findings),
          "no_recipe_or_script" => length(findings) - length(rows),
          "scripts_run" => scripts
        }

        stamp = %{"repo" => repo, "commit" => commit, "committed_at" => committed_at}
        {:ok, meta, Enum.map(rows, &finish(&1, stamp))}
      end
    after
      File.rm_rf!(root)
    end
  end

  # ── Repository and scanner ─────────────────────────────

  # Without a network namespace no script runs, and the exit code of `unshare` would
  # read as the failure of a recipe.
  defp sandbox(root) do
    case run("unshare", ["-n", "true"], root, 60) do
      {_, 0} -> :ok
      {out, code} -> {:error, {:no_sandbox, code, String.slice(out, 0, 200)}}
    end
  end

  # `before` is a date: the tree is the last commit of the default branch before
  # that date, along first parents, so that a branch merged later does not count.
  # Such a clone has the history, and fetches only the files it needs.
  @doc false
  def clone(url, before, tree, root) when is_binary(before) do
    args = ["clone", "-q", "--filter=blob:none", "--no-checkout", "--", url, tree]

    with {_, 0} <- run("git", args, root, 600),
         {out, 0} <-
           run(
             "git",
             ["-C", tree, "rev-list", "-1", "--first-parent", "--before=" <> before, "HEAD"],
             root,
             60
           ),
         commit when commit != "" <- String.trim(out),
         {_, 0} <- run("git", ["-C", tree, "checkout", "-q", "--detach", commit], root, 600) do
      :ok
    else
      "" -> {:error, {:no_commit_before, before}}
      {out, code} -> {:error, {:clone_failed, code, String.slice(out, 0, 200)}}
    end
  end

  def clone(url, nil, tree, root) do
    case run("git", ["clone", "-q", "--depth", "1", "--", url, tree], root, 600) do
      {_, 0} -> :ok
      {out, code} -> {:error, {:clone_failed, code, String.slice(out, 0, 200)}}
    end
  end

  defp head(tree, root) do
    case run("git", ["-C", tree, "log", "-1", "--format=%H %cI"], root, 60) do
      {out, 0} ->
        [commit, at] = out |> String.trim() |> String.split(" ")
        {:ok, commit, at}

      {_, code} ->
        {:error, {:no_head, code}}
    end
  end

  @doc false
  # A scan that stopped is no scan, also when it left a report. A scan that finished
  # may have gaps, and `left_in_file/4` looks at those.
  def scan(tree, opts) do
    root = Path.dirname(tree)
    out = Path.join(root, "scan.json")
    File.rm(out)

    {_, code} =
      run(
        Keyword.fetch!(opts, :scanner),
        ["assail", tree, "--output-format", "json", "--quiet", "--output", out],
        root,
        600
      )

    with 0 <- code,
         {:ok, text} <- File.read(out),
         {:ok, %{"weak_points" => points} = scan} when is_list(points) <- Jason.decode(text) do
      {:ok, scan}
    else
      _ -> {:error, {:scan_failed, code}}
    end
  end

  defp findings(scan) do
    Enum.reject(scan["weak_points"], &(Map.get(&1, "suppressed", false) == true))
  end

  # ── Routing with the production modules ────────────────

  # Each finding is routed alone. The registry shortens a description to 30
  # characters for its id, so routing a whole scan at once would merge findings
  # of different files into one decision that has no single rescan truth.
  defp route(findings, repo, tree, scan, opts) do
    language = Map.get(scan, "language", "unknown")

    findings
    |> Enum.map(fn finding -> {finding, route_one(finding, repo, tree, language, opts)} end)
    |> Enum.reject(fn {_, action} -> is_nil(action) end)
  end

  @doc false
  def route_one(finding, repo, tree, language, opts) do
    routed = routed_action(finding, repo, tree, language)
    {:ok, [entry]} = DispatchManifest.compile([routed])

    with recipe_id when is_binary(recipe_id) <- entry["recipe_id"],
         script when is_binary(script) <- script_for(entry, opts) do
      %{
        "recipe_id" => recipe_id,
        "recipe_confidence" => entry["confidence"],
        "triangle_tier" => entry["tier"],
        "strategy_without" => entry["strategy"],
        "match_kind" => entry["match_kind"],
        "pattern_id" => entry["pattern_id"],
        "language" => language,
        "fix_script" => script,
        "entry" => entry
      }
    else
      _ -> nil
    end
  end

  @doc """
  The action that the production code routes one finding to.

  It writes the pattern registry of the configured store, so the caller points
  `:verisimdb_data_path` at a throwaway store first.
  """
  def routed_action(finding, repo, tree, language) do
    one = [%{repo: repo, scan: %{"weak_points" => [finding], "program_path" => tree}}]

    pattern =
      :global.trans({__MODULE__, self()}, fn ->
        File.rm(Path.join(Hypatia.Paths.patterns(), "registry.json"))
        {:ok, registry} = PatternRegistry.sync_from_scans(one)
        [pattern] = Map.values(registry["patterns"])
        pattern
      end)

    pattern |> Map.put("routed_repo", repo) |> TriangleRouter.route(repo, language)
  end

  # The order of dispatch-runner.sh: the script of the manifest entry, then the
  # fleet registry by recipe, then by category.
  defp script_for(entry, opts) do
    dir = Keyword.fetch!(opts, :scripts_dir)
    registry = Keyword.fetch!(opts, :registry)["registry"]

    [
      entry["fix_script"] && Path.basename(entry["fix_script"]),
      registry["by_recipe"][entry["recipe_id"]],
      registry["by_category"][entry["category"]]
    ]
    |> Enum.find(&(is_binary(&1) and File.regular?(Path.join(dir, &1))))
  end

  # ── Fix, rescan, judge ─────────────────────────────────

  defp execute(actions, findings, tree, root, opts) do
    before = findings_index(findings)

    {rows, scripts} =
      actions
      |> Enum.group_by(fn {_, action} -> action["fix_script"] end)
      |> Enum.sort_by(&elem(&1, 0))
      |> Enum.map(fn {script, group} ->
        originals = Map.new(group, fn {f, _} -> {f["file"], describe(tree, f["file"], opts)} end)
        path = Path.join(Keyword.fetch!(opts, :scripts_dir), script)
        input = Path.join(root, "finding.json")
        File.write!(input, group |> hd() |> elem(1) |> Map.fetch!("entry") |> Jason.encode!())

        code = fix(path, tree, input, Enum.map(group, &elem(&1, 0)["file"]), root, opts)

        seen = %{
          changed: changed_files(tree, root),
          rescan: scan(tree, opts),
          before: before,
          exit: code,
          tree: tree
        }

        rows =
          Enum.map(group, fn {f, a} -> judge(f, a, Map.fetch!(originals, f["file"]), seen) end)

        reset!(tree, root)
        {rows, %{"script" => script, "sha256" => sha256(File.read!(path)), "exit" => code}}
      end)
      |> Enum.unzip()

    {List.flatten(rows), scripts}
  end

  defp judge(finding, action, original, seen) do
    file = finding["file"]
    category = finding["category"]
    touched = MapSet.member?(seen.changed, clean(file))

    {verdict, left, introduced} =
      case seen.rescan do
        {:ok, scan} when is_binary(file) and file != "" ->
          index = scan |> findings() |> findings_index()
          left = left_in_file(scan, seen.tree, file, category)

          introduced =
            Enum.count(index, fn {{f, _} = key, n} ->
              f == clean(file) and n > Map.get(seen.before, key, 0)
            end)

          {verdict(left, touched, MapSet.size(seen.changed) > 0, seen.exit), left, introduced}

        _ ->
          {"unjudged", nil, nil}
      end

    action
    |> Map.delete("entry")
    |> Map.merge(%{
      "category" => category,
      "severity" => finding["severity"],
      "description" => finding["description"],
      "file" => file,
      "line" => finding["line"],
      "test_context" => finding["test_context"],
      "exit_code" => seen.exit,
      "file_changed" => touched,
      "same_category_before" => Map.get(seen.before, {clean(file), category}, 0),
      "same_category_after" => left,
      "introduced_in_file" => introduced,
      "syntax_before" => original.syntax,
      "syntax_after" => syntax(seen.tree, file),
      "file_lines" => original.lines,
      "blob_sha256" => original.sha256,
      "code_context" => FixOutcome.code_context(original.text, finding["description"]),
      "sketch" => original.sketch,
      "verdict" => verdict
    })
  end

  @doc """
  The verdict of one finding from what the rescan shows.

  `left` is what `left_in_file/4` says, and `nil` there is no verdict. The exit code
  never makes a verdict better: it only names the failure.
  """
  def verdict(left, file_changed, anything_changed, exit_code) do
    cond do
      exit_code in @timed_out or is_nil(left) -> "unjudged"
      left == 0 and anything_changed -> "verified"
      left == 0 -> "unjudged"
      exit_code != 0 -> "failed"
      file_changed -> "incomplete"
      true -> "no_op"
    end
  end

  @doc """
  How many weak points of the category the scan has in the file, or `nil` when the
  scan cannot say that there are none:

    * it did not analyse the file, for example because it could not parse it;
    * it has a weak point of the category that names no file (the rule of
      `Hypatia.OutcomeTracker.verify_fix/5`).
  """
  def left_in_file(scan, tree, file, category) do
    findings = findings(scan)

    case Map.get(findings_index(findings), {clean(file), category}, 0) do
      0 ->
        unplaced = Enum.any?(findings, &(&1["category"] == category and clean(&1["file"]) == ""))
        if analysed?(scan, Path.join(tree, clean(file))) and not unplaced, do: 0

      n ->
        n
    end
  end

  defp analysed?(scan, path) do
    inputs = get_in(scan, ["coverage", "inputs"]) || []
    Enum.any?(inputs, &(&1["path"] == path and &1["status"] == "analyzed"))
  end

  defp findings_index(findings) do
    Enum.frequencies_by(findings, &{clean(&1["file"]), &1["category"]})
  end

  defp clean(file) when is_binary(file), do: String.replace_prefix(file, "./", "")
  defp clean(_), do: ""

  defp changed_files(tree, root) do
    {out, 0} =
      run("git", ["-C", tree, "status", "--porcelain", "-z", "--untracked-files=all"], root, 120)

    out
    |> String.split(<<0>>, trim: true)
    |> Enum.map(&binary_part(&1, 3, max(byte_size(&1) - 3, 0)))
    # The fixer's own cache directory is not a change to the repository.
    |> Enum.reject(&String.starts_with?(&1, ".hypatia/"))
    |> MapSet.new()
  end

  defp reset!(tree, root) do
    {_, 0} = run("git", ["-C", tree, "reset", "-q", "--hard"], root, 120)
    {_, 0} = run("git", ["-C", tree, "clean", "-qfdx"], root, 120)
  end

  # ── What the file looked like before the fix ───────────

  defp describe(tree, file, opts) do
    case is_binary(file) && File.read(Path.join(tree, file)) do
      {:ok, text} ->
        sha = sha256(text)
        if dir = opts[:blob_dir], do: File.write!(Path.join(dir, sha), text)

        %{
          sha256: sha,
          text: text,
          lines: text |> String.split("\n") |> length(),
          sketch: sketch(text),
          syntax: syntax(tree, file)
        }

      _ ->
        %{sha256: nil, text: nil, lines: nil, sketch: [], syntax: nil}
    end
  end

  @doc """
  A bottom-k sketch of the distinct non-blank lines of a text. Two sketches
  estimate the Jaccard similarity of two files (`similarity/2`), so that copies
  of one template file in many repositories can be kept out of the held-out set.
  """
  def sketch(text) do
    text
    |> String.split("\n")
    |> Enum.map(&String.trim/1)
    |> Enum.reject(&(&1 == ""))
    |> Enum.uniq()
    |> Enum.map(fn line ->
      <<h::unsigned-48, _::binary>> = :crypto.hash(:sha256, line)
      h
    end)
    |> Enum.sort()
    |> Enum.take(@sketch_size)
  end

  @doc "The Jaccard similarity that two sketches estimate."
  def similarity([], []), do: 1.0

  def similarity(a, b) do
    union = (a ++ b) |> Enum.uniq() |> Enum.sort() |> Enum.take(@sketch_size)
    both = MapSet.intersection(MapSet.new(a), MapSet.new(b))
    Enum.count(union, &MapSet.member?(both, &1)) / length(union)
  end

  # Does the file still parse? Only for languages with a parser at hand.
  defp syntax(tree, file) when is_binary(file) do
    path = Path.join(tree, file)

    case {File.regular?(path), Path.extname(file)} do
      {false, _} ->
        nil

      {true, ext} when ext in [".sh", ".bash"] ->
        match?({_, 0}, run("bash", ["-n", path], Path.dirname(tree), 30))

      {true, ext} when ext in [".ex", ".exs"] ->
        match?({:ok, _}, Code.string_to_quoted(File.read!(path), emit_warnings: false))

      {true, ".json"} ->
        match?({:ok, _}, Jason.decode(File.read!(path)))

      _ ->
        nil
    end
  end

  defp syntax(_tree, _file), do: nil

  defp finish(row, stamp) do
    row = Map.merge(row, stamp)

    key =
      Enum.map_join(
        ~w(repo commit category file line description fix_script),
        <<0>>,
        &to_string(row[&1])
      )

    Map.put(row, "id", key |> sha256() |> binary_part(0, 16))
  end

  defp sha256(data), do: :crypto.hash(:sha256, data) |> Base.encode16(case: :lower)

  # Argument lists only, no shell.
  defp run(cmd, args, dir, seconds) do
    System.cmd("timeout", ["-k", "5", to_string(seconds), cmd | args],
      stderr_to_stdout: true,
      cd: dir,
      env: [{"GIT_TERMINAL_PROMPT", "0"}]
    )
  end

  # Every script that a scan finding routes to handles one file at a time, and
  # some fork several processes for each line. So the script gets a small
  # repository that holds only the files with findings, and what it changed is
  # copied back before the rescan of the whole tree. `whole_tree: true` runs it
  # on the whole tree instead, and so does a script of `@reads_the_tree` always;
  # a comparison of the two is part of the report.
  @doc false
  def fix(path, tree, input, files, root, opts) do
    if Keyword.get(opts, :whole_tree, false) or Path.basename(path) in @reads_the_tree do
      run_script(path, tree, input, root)
    else
      small = Path.join([root, "small", Path.basename(tree)])
      File.rm_rf!(small)
      File.mkdir_p!(small)
      copy(tree, small, for(f <- Enum.uniq(files), is_binary(f), do: clean(f)))
      {_, 0} = run("git", ["-C", small, "init", "-q"], root, 60)
      {_, 0} = run("git", ["-C", small, "add", "-A", "-f"], root, 120)
      code = run_script(path, small, input, root)
      copy(small, tree, tree_files(small))
      code
    end
  end

  defp copy(from, to, files) do
    for file <- files, File.regular?(Path.join(from, file)) do
      target = Path.join(to, file)
      File.mkdir_p!(Path.dirname(target))
      # File.cp/2 keeps the mode, which some scripts and the scanner read.
      File.cp!(Path.join(from, file), target)
    end
  end

  defp tree_files(dir) do
    dir
    |> Path.join("**")
    |> Path.wildcard(match_dot: true)
    |> Enum.filter(&File.regular?/1)
    |> Enum.map(&Path.relative_to(&1, dir))
    |> Enum.reject(&(String.starts_with?(&1, ".git/") or String.starts_with?(&1, ".hypatia/")))
  end

  # A fix script gets no network, an empty environment and an empty home.
  defp run_script(path, tree, input, root) do
    clean_env = [
      "-i",
      "PATH=" <> System.get_env("PATH", "/usr/bin:/bin"),
      "HOME=" <> Path.join(root, "home"),
      "LANG=C.UTF-8"
    ]

    args = ["-n", "env"] ++ clean_env ++ ["bash", path, tree, input]
    {_, code} = run("unshare", args, root, @script_seconds)
    code
  end
end
