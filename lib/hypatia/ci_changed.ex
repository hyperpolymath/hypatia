# SPDX-License-Identifier: MPL-2.0
defmodule Hypatia.CiChanged do
  @moduledoc """
  Parser-based local CI selection and observed execution receipts. Source/input
  changes conservatively select every workflow. Skipped jobs, missing receipts,
  changed checkout configuration and write-capable jobs cannot certify execution.
  """
  alias Hypatia.Kyaml

  # Local container execution is not a receipt for a GitHub-hosted runner.
  # Immutable multi-architecture image digests, resolved 2026-11-07. In
  # particular, ubuntu-latest means the local 24.04 image in this contract.
  @runner_images %{
    "ubuntu-latest" =>
      "ghcr.io/catthehacker/ubuntu@sha256:62d572b92f9f32d3427b6d220ad1f9dca9c7b6ffad37d295425037dbff78abaf",
    "ubuntu-24.04" =>
      "ghcr.io/catthehacker/ubuntu@sha256:62d572b92f9f32d3427b6d220ad1f9dca9c7b6ffad37d295425037dbff78abaf",
    "ubuntu-22.04" =>
      "ghcr.io/catthehacker/ubuntu@sha256:f5f5c29208c4fd541704fe7b8df33d3bf620ce4ac46f36853b7abeb0159705c4",
    "ubuntu-20.04" =>
      "ghcr.io/catthehacker/ubuntu@sha256:48f10e978f6cc7b4034a6958fe03de2dad322502d4792033457586ba08cbea12"
  }

  @doc "Select changed job semantics and reject dangling or cyclic needs."
  def changed_jobs(before, after_text) do
    old = workflow!(before)
    new = workflow!(after_text)
    validate_graph!(Map.fetch!(new, "jobs"))
    globals_changed = Map.delete(old, "jobs") !== Map.delete(new, "jobs")

    selected =
      for {id, job} <- new["jobs"], globals_changed or get_in(old, ["jobs", id]) !== job, do: id

    downstream(new["jobs"], MapSet.new(selected)) |> MapSet.to_list() |> Enum.sort()
  end

  defp downstream(jobs, selected) do
    expanded =
      Enum.reduce(jobs, selected, fn {id, job}, affected ->
        if Enum.any?(List.wrap(Map.get(job, "needs", [])), &MapSet.member?(selected, &1)),
          do: MapSet.put(affected, id),
          else: affected
      end)

    if expanded == selected, do: selected, else: downstream(jobs, expanded)
  end

  defp workflow!(nil), do: %{"jobs" => %{}}

  defp workflow!(text) do
    case Kyaml.parse(text) do
      {:ok, [doc]} ->
        unless Kyaml.within_budget?(doc), do: raise(ArgumentError, "workflow exceeds node budget")

        case value(doc) do
          %{"jobs" => jobs} = workflow when is_map(jobs) -> workflow
          _ -> raise ArgumentError, "workflow must contain a jobs mapping"
        end

      {:error, error} ->
        raise ArgumentError, Exception.message(error)

      _ ->
        raise ArgumentError, "workflow must contain exactly one document"
    end
  end

  defp value(node) do
    case Kyaml.deref(node) do
      %{kind: :map, entries: entries} ->
        Map.new(entries, fn %{key: key, value: val} -> {value(key), value(val)} end)

      %{kind: :seq, items: items} ->
        Enum.map(items, &value/1)

      %{value: scalar} ->
        scalar
    end
  end

  defp validate_graph!(jobs) do
    graph =
      Map.new(jobs, fn {id, job} ->
        unless is_map(job), do: raise(ArgumentError, "job #{id} must be a mapping")
        steps = Map.get(job, "steps", [])

        unless is_list(steps) and Enum.all?(steps, &is_map/1),
          do: raise(ArgumentError, "job #{id} steps must be a sequence of mappings")

        needs = List.wrap(Map.get(job, "needs", []))

        unless Enum.all?(needs, &(is_binary(&1) and Map.has_key?(jobs, &1))),
          do: raise(ArgumentError, "job #{id} needs a missing or invalid job")

        {id, MapSet.new(needs)}
      end)

    acyclic!(graph)
  end

  defp acyclic!(graph) when map_size(graph) == 0, do: :ok

  defp acyclic!(graph) do
    ready = for {id, deps} <- graph, MapSet.size(deps) == 0, do: id
    if ready == [], do: raise(ArgumentError, "workflow contains cyclic needs")

    graph
    |> Map.drop(ready)
    |> Map.new(fn {id, deps} -> {id, MapSet.difference(deps, MapSet.new(ready))} end)
    |> acyclic!()
  end

  @doc "Include committed, working and untracked inputs, with a supported event per workflow."
  def plan(repo, base, requested_event \\ nil) do
    git!(repo, ["rev-parse", "--verify", "#{base}^{commit}"])
    changed = git!(repo, ["diff", "--name-only", "-z", base, "--"])
    untracked = git!(repo, ["ls-files", "--others", "--exclude-standard", "-z"])
    files = String.split(changed <> untracked, <<0>>, trim: true) |> Enum.uniq() |> Enum.sort()
    inputs_changed = Enum.any?(files, &(not workflow_file?(&1)))

    workflows =
      Hypatia.Walk.wildcard(Path.join(repo, ".github/workflows/*"))
      |> Enum.map(&Path.relative_to(&1, repo))
      |> Enum.filter(&workflow_file?/1)
      |> Map.new(fn file -> {file, File.read!(Path.join(repo, file))} end)

    callers = affected_callers(workflows, MapSet.new(Enum.filter(files, &workflow_file?/1)))

    jobs =
      for {file, current} <- workflows,
          old <- [previous(repo, base, file)],
          selected = changed_jobs(old, current),
          new = workflow!(current),
          id <-
            if(inputs_changed or MapSet.member?(callers, file),
              do: Map.keys(new["jobs"]),
              else: selected
            ),
          do: job_plan(file, id, workflow!(old), new, requested_event)

    %{base: base, files: files, jobs: Enum.sort_by(jobs, &{&1.workflow, &1.job})}
  end

  defp affected_callers(workflows, changed, callers \\ MapSet.new()) do
    affected_workflows = MapSet.union(changed, callers)

    expanded =
      Enum.reduce(workflows, callers, fn {file, text}, affected ->
        calls_changed =
          workflow!(text)["jobs"]
          |> Enum.any?(fn {_id, job} ->
            case job["uses"] do
              "./.github/workflows/" <> _ = reference ->
                MapSet.member?(affected_workflows, String.trim_leading(reference, "./"))

              _ ->
                false
            end
          end)

        if calls_changed, do: MapSet.put(affected, file), else: affected
      end)

    if expanded == callers, do: callers, else: affected_callers(workflows, changed, expanded)
  end

  defp workflow_file?(file),
    do: Path.dirname(file) == ".github/workflows" and Path.extname(file) in [".yml", ".yaml"]

  defp event!(workflow, requested) do
    events =
      case Map.get(workflow, "on") do
        text when is_binary(text) -> [text]
        events when is_list(events) -> events
        events when is_map(events) -> Map.keys(events)
        _ -> []
      end

    if requested && requested not in events,
      do: raise(ArgumentError, "requested event is not supported by workflow")

    event =
      requested ||
        Enum.find(
          ["pull_request", "push", "workflow_dispatch", "schedule", "workflow_call"],
          &(&1 in events)
        ) || List.first(Enum.sort(events))

    event || raise ArgumentError, "workflow has no supported event"
  end

  defp checkout_steps(job) do
    case Map.get(job || %{}, "steps", []) do
      steps when is_list(steps) ->
        Enum.filter(Enum.with_index(steps), fn {step, _index} ->
          is_map(step) and is_binary(step["uses"]) and
            String.starts_with?(String.downcase(step["uses"]), "actions/checkout@")
        end)

      _ ->
        [:invalid_base_steps]
    end
  end

  defp hosted_context?(value) when is_binary(value),
    do: Regex.match?(~r/\$\{\{|\bGITHUB_EVENT_PATH\b/, value)

  defp hosted_context?(value) when is_map(value),
    do: Enum.any?(value, fn {key, val} -> hosted_context?(key) or hosted_context?(val) end)

  defp hosted_context?(value) when is_list(value), do: Enum.any?(value, &hosted_context?/1)
  defp hosted_context?(_), do: false

  defp job_plan(file, id, old, new, event) do
    required = prerequisites(id, new["jobs"])

    blocker =
      [id | required]
      |> Enum.find_value(fn candidate ->
        case direct_blocker(candidate, old, new) do
          nil -> nil
          reason when candidate == id -> reason
          reason -> "prerequisite #{candidate}: #{reason}"
        end
      end)

    %{
      workflow: file,
      job: id,
      event: event!(new, event),
      prerequisites: required,
      local_blocker: blocker
    }
  end

  defp prerequisites(id, jobs),
    do: walk_needs(List.wrap(Map.get(jobs[id], "needs", [])), jobs, MapSet.new())

  defp walk_needs([], _jobs, seen), do: seen |> MapSet.to_list() |> Enum.sort()

  defp walk_needs([id | rest], jobs, seen) do
    if MapSet.member?(seen, id),
      do: walk_needs(rest, jobs, seen),
      else:
        walk_needs(
          List.wrap(Map.get(jobs[id], "needs", [])) ++ rest,
          jobs,
          MapSet.put(seen, id)
        )
  end

  defp direct_blocker(id, old, new) do
    job = new["jobs"][id]
    old_job = get_in(old, ["jobs", id])

    checkout_context_changed =
      Map.delete(old, "jobs") !== Map.delete(new, "jobs") or
        Map.drop(old_job || %{}, ["steps"]) !== Map.drop(job, ["steps"])

    checkout_changed =
      checkout_steps(old_job) !== checkout_steps(job) or
        (checkout_steps(job) != [] and checkout_context_changed)

    permissions = Map.get(job, "permissions", Map.get(new, "permissions"))

    writes =
      permissions == "write-all" or (is_map(permissions) and "write" in Map.values(permissions))

    cond do
      job["uses"] ->
        "reusable workflow needs a hosted receipt"

      is_nil(permissions) ->
        "inherited permissions need a hosted receipt"

      writes ->
        "write-capable job needs a hosted receipt"

      Map.has_key?(job, "environment") ->
        "environment protection needs a hosted receipt"

      Map.has_key?(job, "timeout-minutes") ||
          Enum.any?(Map.get(job, "steps", []), &Map.has_key?(&1, "timeout-minutes")) ->
        "execution timeouts need a hosted receipt"

      Map.has_key?(new, "concurrency") || Map.has_key?(job, "concurrency") ->
        "concurrency controls need a hosted receipt"

      not (permissions == "read-all" or
               (is_map(permissions) and
                  Enum.all?(Map.values(permissions), &(&1 in ["read", "none"])))) ->
        "unresolved permissions need a hosted receipt"

      is_map(permissions) and permissions["contents"] != "read" ->
        "checkout needs contents: read or a hosted receipt"

      Enum.any?(Map.get(job, "steps", []), fn step ->
        is_binary(step["uses"]) and
            not String.starts_with?(String.downcase(step["uses"]), "actions/checkout@")
      end) ->
        "opaque or composite actions need a hosted receipt"

      checkout_changed ->
        "changed checkout inputs need a hosted receipt; act skips checkout"

      Map.has_key?(job, "if") || Enum.any?(Map.get(job, "steps", []), &Map.has_key?(&1, "if")) ->
        "conditional execution needs a hosted receipt"

      job["continue-on-error"] ||
          Enum.any?(Map.get(job, "steps", []), &Map.get(&1, "continue-on-error", false)) ->
        "tolerated failures need a hosted receipt"

      job["strategy"] ->
        "matrix execution needs a hosted receipt for every member"

      hosted_context?([Map.delete(new, "jobs"), job]) ->
        "credential, repository-variable or hosted-expression-dependent execution needs a hosted receipt"

      job["container"] || job["services"] ->
        "custom containers need a hosted receipt"

      checkout_steps(job) == [] ->
        "checkout-less jobs need a hosted receipt; act copies local source"

      not Map.has_key?(@runner_images, job["runs-on"]) ->
        "unsupported or host-native runners need a hosted receipt"

      true ->
        nil
    end
  end

  defp previous(repo, base, path) do
    case System.cmd("git", ["show", "#{base}:#{path}"], cd: repo, stderr_to_stdout: true) do
      {text, 0} -> text
      _ -> nil
    end
  end

  defp git!(repo, argv) do
    case System.cmd("git", argv, cd: repo, stderr_to_stdout: true) do
      {out, 0} -> out
      {out, status} -> raise ArgumentError, "git failed (#{status}): #{out}"
    end
  end

  @doc "Offline rules on changed files, including ancestor-directory findings."
  def scan(repo, files) do
    changed = Enum.map(files, &Path.expand(&1, repo))

    Hypatia.CLI.collect_findings(repo, [
      :code_safety,
      :workflow_audit,
      :workflow_hardening,
      :research_extensions
    ])
    |> Enum.map(fn finding ->
      file = Map.get(finding, :file, ".")

      Map.put(finding, :file, file |> Path.expand(repo) |> Path.relative_to(repo))
    end)
    |> Enum.filter(fn finding ->
      path = Path.expand(finding.file, repo)
      Enum.any?(changed, &(&1 == path or String.starts_with?(&1, path <> "/")))
    end)
  end

  @doc "Apply the canonical governance helper before grading, preserving its schema and expiry checks."
  def apply_baseline(repo, findings, helper \\ nil) do
    baseline = Path.join(repo, ".hypatia-baseline.json")

    if File.regular?(baseline) do
      helper =
        helper || System.get_env("HYPATIA_BASELINE_HELPER") ||
          Path.join(repo, ".standards/scripts/apply-baseline.sh")

      unless File.regular?(helper),
        do:
          raise(
            ArgumentError,
            "set HYPATIA_BASELINE_HELPER to the governance-pinned standards/scripts/apply-baseline.sh"
          )

      directory =
        Path.join(
          System.tmp_dir!(),
          "hypatia-local-baseline-#{System.pid()}-#{System.os_time(:nanosecond)}"
        )

      File.mkdir_p!(directory)

      try do
        input = Path.join(directory, "findings.json")
        File.write!(input, Jason.encode!(findings))

        case System.cmd("bash", [Path.expand(helper), input, baseline, "advisory"],
               env: [{"GITHUB_STEP_SUMMARY", ""}]
             ) do
          {out, 0} ->
            decoded =
              case Jason.decode!(out) do
                %{"findings_kept" => findings} when is_list(findings) -> findings
                _ -> raise ArgumentError, "baseline helper did not return findings"
              end

            names =
              Map.new(
                [:severity, :advisory, :rule_module, :type, :file, :line, :reason, :action],
                &{Atom.to_string(&1), &1}
              )

            Enum.map(decoded, fn finding ->
              Map.new(finding, fn {key, val} -> {Map.get(names, key, key), val} end)
            end)

          {_out, status} ->
            raise ArgumentError, "canonical baseline helper failed (#{status})"
        end
      after
        File.rm_rf!(directory)
      end
    else
      findings
    end
  end

  @doc "Run eligible jobs with JSON receipts; skipped, dry-run and absent results are not completion."
  def execute_jobs(repo, jobs, runner \\ &System.cmd/3) do
    scratch =
      Path.join(System.tmp_dir!(), "hypatia-act-#{System.pid()}-#{System.os_time(:nanosecond)}")

    File.mkdir_p!(scratch)
    empty = Path.join(scratch, "empty")
    File.write!(empty, "", [:exclusive])

    env =
      System.get_env()
      |> Map.new(fn {key, _} -> {key, nil} end)
      |> Map.merge(
        Map.take(System.get_env(), [
          "PATH",
          "Path",
          "SystemRoot",
          "SYSTEMROOT",
          "PATHEXT",
          "DOCKER_HOST",
          "DOCKER_CONTEXT",
          "DOCKER_TLS_VERIFY",
          "DOCKER_CERT_PATH"
        ])
      )
      |> Map.put(
        "DOCKER_CONFIG",
        System.get_env("DOCKER_CONFIG") || Path.join(System.user_home() || scratch, ".docker")
      )
      |> Map.merge(%{
        "HOME" => scratch,
        "USERPROFILE" => scratch,
        "XDG_CONFIG_HOME" => scratch,
        "TMPDIR" => scratch,
        "TEMP" => scratch,
        "TMP" => scratch
      })
      |> Map.to_list()

    try do
      Enum.map(jobs, fn %{workflow: file, job: id, event: event, local_blocker: blocker} = job ->
        blocker =
          blocker ||
            if(File.exists?(Path.join(repo, ".actrc")),
              do: "project act configuration needs a hosted receipt"
            )

        if blocker do
          %{
            workflow: file,
            job: id,
            exit: nil,
            outcome: :requires_hosted_receipt,
            output: blocker
          }
        else
          {output, status} =
            runner.(
              "act",
              [
                event,
                "-W",
                file,
                "-j",
                id,
                "--json",
                "--verbose",
                "--secret-file",
                empty,
                "--env-file",
                empty,
                "--var-file",
                empty,
                "--input-file",
                empty,
                "--secret",
                "GITHUB_TOKEN=",
                "--container-daemon-socket",
                "-",
                "--container-options",
                "--cap-drop=ALL"
              ] ++
                (@runner_images
                 |> Enum.sort()
                 |> Enum.flat_map(fn {label, image} -> ["--platform", "#{label}=#{image}"] end)),
              cd: repo,
              env: env,
              stderr_to_stdout: true
            )

          %{
            workflow: file,
            job: id,
            exit: status,
            outcome: receipt(output, id, status, Map.get(job, :prerequisites, [])),
            output: output
          }
        end
      end)
    after
      File.rm_rf!(scratch)
    end
  end

  @doc "Read act job results for the selected job and all its prerequisites."
  def receipt(output, id, exit, prerequisites \\ []) do
    required = MapSet.new([id | prerequisites])

    results =
      for line <- String.split(output, "\n", trim: true),
          {:ok, %{"jobID" => job, "jobResult" => result, "dryrun" => false}} <- [
            Jason.decode(line)
          ],
          MapSet.member?(required, job),
          result in ["success", "failure", "skipped"],
          do: {job, result}

    cond do
      exit != 0 -> :failed
      Enum.any?(results, &(elem(&1, 1) == "failure")) -> :failed
      Enum.any?(results, &(elem(&1, 1) == "skipped")) -> :skipped
      MapSet.new(results, &elem(&1, 0)) != required -> :unobserved
      true -> :completed
    end
  end
end
