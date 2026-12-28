# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.CLI do
  @moduledoc """
  Escript entry point for the Hypatia neurosymbolic scanner.

  Parses command-line arguments and invokes the appropriate Elixir rule
  modules, outputting results as JSON (for CI consumption) or human-readable
  text. This is the bridge between the shell wrapper `hypatia-cli.sh` and
  the Elixir rule engine.

  ## Commands

      hypatia scan <path>                      Scan a repository for security and policy issues
      hypatia report <path>                    Generate a detailed report with remediation advice
      hypatia pr-eligibility --owner X         Query AM010 admin-merge eligibility for a PR
                             --repo Y
                             --pr N
      hypatia secret-alerts --owner X          Secret-scanning alerts for one repo, as one JSON line
                            --repo Y         (exit 3 if they cannot be fetched)
      hypatia version                          Print version and exit
      hypatia help                             Print usage and exit

  ## Options

      --rules <list>    Comma-separated rule modules to run (default: all under Available)
                        Available: root_hygiene,honest_completion,workflow_audit,
                                   workflow_hardening,
                                   cicd_rules,research_extensions,
                                   code_safety,migration_rules,scorecard,
                                   green_web,git_state,dependabot_alerts,
                                   secret_scanning_alerts,code_scanning_alerts,
                                   structural_drift,implementation_inside_canon,content_patterns
                        Opt-in only (never in the default set):
                                   supply_chain,dogfooding,audit_prevention,
                                   branch_protection (needs GITHUB_TOKEN)
      --format <fmt>    Output format: json (default), text, github, sarif
      --severity <lvl>  Minimum severity to report: critical, high, medium (default), low, info
      --path <dir>      Path to scan (alternative to positional argument)
      --advisory        Also report advisory findings below the severity threshold
                        (they never count toward the exit code)

  ## Environment Variables

      HYPATIA_FORMAT      Override --format
      HYPATIA_SEVERITY    Override --severity
      HYPATIA_ADVISORY    Truthy: behaves as --advisory
      HYPATIA_SCOPE_EXCLUDES  Comma-separated path prefixes of frozen history, whose
                          findings are not reported. Unset: 9-archive/. Empty: none.
  """

  @version "2.0.0"

  @all_rule_modules [
    :root_hygiene,
    :honest_completion,
    :workflow_audit,
    :workflow_hardening,
    :cicd_rules,
    :research_extensions,
    :code_safety,
    :migration_rules,
    :scorecard,
    :green_web,
    :git_state,
    :dependabot_alerts,
    :secret_scanning_alerts,
    :code_scanning_alerts,
    :structural_drift,
    :implementation_inside_canon,
    :content_patterns
  ]

  # Run only when named in `--rules`; never part of the default set.
  @opt_in_rule_modules [:supply_chain, :dogfooding, :audit_prevention, :branch_protection]

  @severity_order %{
    "critical" => 1,
    "high" => 2,
    "medium" => 3,
    # `:warn` is emitted by research_extensions (6 rules) and workflow_audit.
    # Absent from this map it fell to the `Map.get/3` default of 5, so the
    # `rank <= threshold` filter below dropped every warn finding at the
    # default `--severity medium`. Ranked with medium: warn IS medium-tier.
    "warn" => 3,
    "low" => 4,
    "info" => 5
  }

  # Skip very large blobs during generic secret scanning to keep CLI latency
  # bounded on large monorepos.
  @max_secret_scan_bytes 1_000_000

  # ─── Escript entry point ──────────────────────────────────────────────

  @doc """
  Main entry point invoked by the escript runtime.

  Parses argv, dispatches to the appropriate command, and halts with
  an appropriate exit code:

    * `0` -- success (no findings at/above the severity threshold), or
      `--exit-zero` / `HYPATIA_EXIT_ZERO` was set and the scan ran cleanly.
    * `1` -- findings exist at/above the threshold (default behaviour).
      An advisory finding (`advisory: true`) never counts: see
      `report_sets/2`.
    * `2` -- error (bad arguments, scan failed, etc.).

  Findings are always written to stdout in the requested format. A
  one-line `[hypatia] scan complete: ...` summary is always written to
  stderr so CI logs are never silent on exit.
  """
  def main(argv) do
    # The command runs in a monitored process, so that no crash, not even an
    # exit signal from a linked process, leaves the VM with exit 1: that code
    # means "findings exist".
    {pid, ref} = spawn_monitor(fn -> run_guarded(argv) end)

    receive do
      {:DOWN, ^ref, :process, ^pid, :normal} -> :ok
      {:DOWN, ^ref, :process, ^pid, reason} -> crash(Exception.format_exit(reason))
    end
  end

  defp run_guarded(argv) do
    # Without a UTF-8 locale the VM writes latin1, which is not valid JSON.
    for device <- [:standard_io, :standard_error], do: :io.setopts(device, encoding: :unicode)
    run(argv)
  catch
    kind, reason -> crash(Exception.format(kind, reason, __STACKTRACE__))
  end

  defp crash(message) do
    IO.puts(:stderr, "[hypatia] error: " <> Hypatia.PathEscape.text(message))
    System.halt(2)
  end

  defp run(argv) do
    {opts, args, _invalid} =
      OptionParser.parse(argv,
        strict: [
          rules: :string,
          format: :string,
          severity: :string,
          path: :string,
          help: :boolean,
          version: :boolean,
          exit_zero: :boolean,
          advisory: :boolean,
          # pr-eligibility flags
          owner: :string,
          repo: :string,
          pr: :integer
        ],
        aliases: [
          r: :rules,
          f: :format,
          s: :severity,
          p: :path,
          h: :help,
          v: :version
        ]
      )

    # Environment variable overrides
    format = opts[:format] || System.get_env("HYPATIA_FORMAT") || "json"
    severity = opts[:severity] || System.get_env("HYPATIA_SEVERITY") || "medium"
    exit_zero = opts[:exit_zero] || env_flag?("HYPATIA_EXIT_ZERO")
    advisory = opts[:advisory] || env_flag?("HYPATIA_ADVISORY")

    config = %{
      format: format,
      severity: severity,
      rules: parse_rules(opts[:rules]),
      path: opts[:path],
      exit_zero: exit_zero,
      advisory: advisory
    }

    case args do
      ["scan" | rest] ->
        path = config.path || List.first(rest) || "."
        run_scan(path, config)

      ["report" | rest] ->
        path = config.path || List.first(rest) || "."
        run_report(path, config)

      ["pr-eligibility" | _] ->
        run_pr_eligibility(opts[:owner], opts[:repo], opts[:pr])

      ["secret-alerts" | _] ->
        run_secret_alerts(opts[:owner], opts[:repo])

      ["version"] ->
        IO.puts("hypatia #{@version}")

      ["help"] ->
        print_usage()

      [] ->
        cond do
          opts[:version] ->
            IO.puts("hypatia #{@version}")

          opts[:help] ->
            print_usage()

          true ->
            IO.puts(:stderr, "Error: no command specified. Run 'hypatia help' for usage.")
            System.halt(2)
        end

      [unknown | _] ->
        IO.puts(:stderr, "Error: unknown command '#{unknown}'. Run 'hypatia help' for usage.")
        System.halt(2)
    end
  end

  # ─── Scan command ─────────────────────────────────────────────────────

  defp run_scan(path, config) do
    abs_path = Path.expand(path)

    unless File.dir?(abs_path) do
      IO.puts(:stderr, "Error: '#{Hypatia.PathEscape.path(abs_path)}' is not a directory.")
      System.halt(2)
    end

    started = System.monotonic_time(:millisecond)
    findings = collect_findings(abs_path, config.rules)
    duration_ms = System.monotonic_time(:millisecond) - started

    Hypatia.Telemetry.scan_complete(duration_ms, length(findings),
      path: abs_path,
      severity_floor: config.severity
    )

    {shown, blocking} = report_sets(findings, config)

    output(shown, config.format)
    emit_finding_summary(blocking, config, length(shown) - length(blocking))

    cond do
      blocking == [] -> :ok
      config.exit_zero -> :ok
      true -> System.halt(1)
    end
  end

  @doc """
  Splits a scan's findings into `{shown, blocking}`.

  `shown` is what is written to stdout: every finding at or above the
  `config.severity` threshold, plus, when `config.advisory` is set
  (`--advisory` / `HYPATIA_ADVISORY`), every advisory finding below it.
  `blocking` decides exit 1: the shown findings at or above the threshold
  that are not advisory.

  An advisory finding carries `advisory: true`. It names a repair a fleet
  bot can route (WF026, WF027), and its rule must never fail a gate
  (AGENTIC `must-not-promote-to-blocking`). Before this split the only way
  to see one was to lower `--severity` to its level, which also made it, and
  everything else at that level, fail the scan. Advisory output is opt-in
  rather than always on because a gate that rejects every unbaselined
  finding it is shown (standards' governance baseline gate runs at threshold
  `info` over a default scan) would otherwise start failing on them.
  """
  @spec report_sets([map()], map()) :: {[map()], [map()]}
  def report_sets(findings, config) do
    threshold = Map.get(@severity_order, config.severity, 3)
    advisory? = Map.get(config, :advisory, false)

    within? = fn f ->
      sev = Map.get(f, :severity, "medium") |> to_string()
      Map.get(@severity_order, sev, 5) <= threshold
    end

    shown = Enum.filter(findings, &(within?.(&1) or (advisory? and advisory_finding?(&1))))
    {shown, Enum.filter(shown, &(within?.(&1) and not advisory_finding?(&1)))}
  end

  defp advisory_finding?(f), do: Map.get(f, :advisory) == true

  # ─── Report command ───────────────────────────────────────────────────

  defp run_report(path, config) do
    abs_path = Path.expand(path)

    unless File.dir?(abs_path) do
      IO.puts(:stderr, "Error: '#{Hypatia.PathEscape.path(abs_path)}' is not a directory.")
      System.halt(2)
    end

    findings = collect_findings(abs_path, config.rules)
    {shown, blocking} = report_sets(findings, config)

    # Report always uses text format with extra detail
    output_report(shown, abs_path)
    emit_finding_summary(blocking, config, length(shown) - length(blocking))

    cond do
      blocking == [] -> :ok
      config.exit_zero -> :ok
      true -> System.halt(1)
    end
  end

  # ─── PR eligibility command (AM010 / BP008) ──────────────────────────

  @doc false
  def run_pr_eligibility(owner, repo, pr_number)
      when is_binary(owner) and is_binary(repo) and is_integer(pr_number) do
    result = Mix.Tasks.Hypatia.PrEligibility.check_eligibility(owner, repo, pr_number)
    IO.puts(Jason.encode!(result, pretty: false))
  end

  def run_pr_eligibility(_, _, _) do
    IO.puts(:stderr, "Error: pr-eligibility requires --owner, --repo, and --pr.")
    IO.puts(:stderr, "Usage: hypatia pr-eligibility --owner OWNER --repo REPO --pr NUMBER")
    System.halt(2)
  end

  # ─── Secret-scanning alerts for one repo (estate sweep) ──────────────

  @doc false
  def run_secret_alerts(owner, repo) when is_binary(owner) and is_binary(repo) do
    {line, exit_code} = secret_alerts_output(owner, repo)
    IO.puts(line)
    if exit_code != 0, do: System.halt(exit_code)
  end

  def run_secret_alerts(_, _) do
    IO.puts(:stderr, "Error: secret-alerts requires --owner and --repo.")
    IO.puts(:stderr, "Usage: hypatia secret-alerts --owner OWNER --repo REPO")
    System.halt(2)
  end

  @doc false
  # One JSON line, and the exit code to return: 0 when the alerts were read
  # (with or without findings), 3 when they could not be. A sweep must be
  # able to tell "no alerts" from "could not look", so a refused token or a
  # repo with secret scanning disabled is never reported as clean.
  def secret_alerts_output(
        owner,
        repo,
        sweep \\ &Hypatia.Rules.SecretScanningAlerts.sweep/2
      ) do
    case sweep.(owner, repo) do
      {:ok, result} ->
        line =
          Jason.encode!(%{
            owner: owner,
            repo: repo,
            status: "ok",
            total: result.total,
            by_severity: result.by_severity,
            findings: Enum.map(result.findings, &annotate_secret_alert/1)
          })

        {line, 0}

      {:error, reason} ->
        {Jason.encode!(%{owner: owner, repo: repo, status: "error", error: reason}), 3}
    end
  end

  # Every finding names its support, evidence and derived level (HYP-01),
  # as the scan path does. The rule fields the sweep reads are kept as they
  # are; `rule_module`/`type` give the evidence token its rule name.
  defp annotate_secret_alert(finding) do
    finding
    |> Map.put(:rule_module, "secret_scanning_alerts")
    |> Map.put(:type, finding.rule)
    |> Hypatia.Verdict.annotate()
  end

  # ─── Diagnostic summary ──────────────────────────────────────────────
  #
  # Always emit a single-line summary on stderr after a scan/report so CI
  # logs never report a silent exit-1. Findings themselves go to stdout
  # in the requested format; this line is a separate operator-facing
  # signal that includes severity counts and the exit code about to be
  # returned. See hypatia#213.

  defp emit_finding_summary(filtered, config, advisory_count) do
    counts =
      Enum.reduce(filtered, %{}, fn f, acc ->
        sev = Map.get(f, :severity, "medium") |> to_string()
        Map.update(acc, sev, 1, &(&1 + 1))
      end)

    total = length(filtered)

    breakdown =
      ["critical", "high", "medium", "warn", "low", "info"]
      |> Enum.map(fn sev -> "#{sev}=#{Map.get(counts, sev, 0)}" end)
      |> Enum.join(", ")

    exit_code =
      cond do
        total == 0 -> 0
        config.exit_zero -> 0
        true -> 1
      end

    IO.puts(
      :stderr,
      "[hypatia] scan complete: #{total} findings >= #{config.severity} " <>
        "(#{breakdown}); exit #{exit_code}" <>
        if(config.exit_zero and total > 0, do: " (--exit-zero suppressed exit 1)", else: "")
    )

    # Advisory findings are written to stdout but counted neither above nor
    # toward the exit code (report_sets/2); their own line keeps that line's
    # shape.
    if advisory_count > 0 do
      IO.puts(
        :stderr,
        "[hypatia] advisory: #{advisory_count} finding(s) reported, " <>
          "not counted toward the exit code"
      )
    end

    # A separate line, so the summary above keeps its shape for any caller
    # that pattern-matches it. Levels are derived (Hypatia.Verdict), never
    # stored by a rule.
    levels = Hypatia.Verdict.level_counts(filtered)

    IO.puts(
      :stderr,
      "[hypatia] verdict levels: sound=#{levels["sound"]}, epi=#{levels["epi"]}, " <>
        "belief=#{levels["belief"]}"
    )
  end

  defp env_flag?(name) do
    case System.get_env(name) do
      nil -> false
      "" -> false
      "0" -> false
      "false" -> false
      "FALSE" -> false
      _ -> true
    end
  end

  # ─── Finding collection across rule modules ──────────────────────────

  @doc """
  Runs the selected rule modules against `repo_path` and returns normalized
  finding maps. Each map includes `rule_module`, `type`, `severity`, `file`,
  `reason`, and `action`; line-aware findings may also include `line`. Every
  map also carries the HYP-01 verdict fields `support`, `evidence` and the
  derived `level` (`Hypatia.Verdict`, `schema/findings.ncl`).
  Findings covered by configured suppressions are excluded.

  ## Parameters

  - repo_path: Path to the repository to scan.
  - rules: Rule module identifiers to run.

  ## Returns

  A list of normalized finding maps.

  `rules` is a list of module atoms (for example, `[:content_patterns,
  :structural_drift]`). GitHub alert modules (`:dependabot_alerts`,
  `:secret_scanning_alerts`, and `:code_scanning_alerts`) require network access
  and credentials; when unavailable, they write a warning to standard error and
  contribute no findings.
  """
  @spec collect_findings(String.t(), [atom()]) :: [map()]
  def collect_findings(repo_path, rules) do
    results = []

    # Root Hygiene
    results =
      if :root_hygiene in rules do
        root_files = list_root_files(repo_path)
        %{findings: findings} = Hypatia.Rules.RootHygiene.scan(root_files, repo_path)

        normalized =
          Enum.map(findings, fn f ->
            %{
              rule_module: "root_hygiene",
              severity: to_string(f.severity),
              type: to_string(f.type),
              file: Map.get(f, :file, ""),
              reason: Map.get(f, :reason, ""),
              action: to_string(Map.get(f, :action, :flag))
            }
          end)

        results ++ normalized
      else
        results
      end

    # Honest Completion
    results =
      if :honest_completion in rules do
        audit = Hypatia.Rules.HonestCompletion.audit(repo_path)

        normalized =
          Enum.map(audit.findings, fn f ->
            %{
              rule_module: "honest_completion",
              severity: to_string(Map.get(f, :severity, :medium)),
              type: to_string(Map.get(f, :type, :unknown)),
              file: repo_path,
              reason: Map.get(f, :detail, ""),
              action: "flag",
              deduction: Map.get(f, :deduction, 0)
            }
          end)

        # Add completion summary as a finding if there is a significant delta
        completion_findings =
          if audit.honesty_grade in [:inflated, :dishonest] do
            [
              %{
                rule_module: "honest_completion",
                severity: "high",
                type: "inflated_completion",
                file: repo_path,
                reason:
                  "Claimed #{audit.claimed_completion}% but adjusted to #{audit.adjusted_completion}% (grade: #{audit.honesty_grade})",
                action: "flag"
              }
            ]
          else
            []
          end

        results ++ normalized ++ completion_findings
      else
        results
      end

    # Workflow Audit
    results =
      if :workflow_audit in rules do
        workflows_dir = Path.join(repo_path, ".github/workflows")

        if File.dir?(workflows_dir) do
          {:ok, wf_files} = Hypatia.FileNames.ls(workflows_dir)

          yml_files =
            Enum.filter(wf_files, fn f ->
              String.ends_with?(f, ".yml") or String.ends_with?(f, ".yaml")
            end)

          wf_contents =
            yml_files
            |> Enum.map(fn f ->
              path = Path.join(workflows_dir, f)

              case File.read(path) do
                {:ok, content} -> {f, content}
                _ -> nil
              end
            end)
            |> Enum.reject(&is_nil/1)
            |> Map.new()

          %{findings: findings} =
            Hypatia.Rules.WorkflowAudit.audit(yml_files, wf_contents,
              has_codeql_supported_language: has_codeql_supported_language?(repo_path),
              # On a lockfile-enforced repository the lockfile IS the pin;
              # without it every symbolic ref reads as unpinned.
              actions_lock:
                case File.read(Path.join(workflows_dir, "actions.lock")) do
                  {:ok, lock} -> lock
                  _ -> nil
                end
            )

          normalized =
            Enum.map(findings, fn f ->
              # Findings produced by the newer detection helpers
              # (missing_timeout_minutes, WF013-WF016, flawed_regex) carry
              # a `:rule` key instead of the legacy `:type` key. Without
              # the fallthrough, those normalise to SARIF rule_id
              # `workflow_audit/unknown` — losing the actual rule label
              # and breaking the GitHub code-scanning UX (every finding
              # collapses into one nameless bucket). Fall through
              # `:type` -> `:rule` -> `:unknown`.
              type =
                Map.get(f, :type) ||
                  Map.get(f, :rule) ||
                  :unknown

              # A finding that declares an A5 `rule_id` keeps it: WF029 is
              # advertised as hypatia/ci_failure_triage/always_after_cancel,
              # and SARIF builds `hypatia/<rule_module>/<type>`.
              {rule_module, type} =
                case String.split(to_string(Map.get(f, :rule_id, "")), "/") do
                  ["hypatia", mod, t] -> {mod, t}
                  _ -> {"workflow_audit", type}
                end

              %{
                rule_module: rule_module,
                severity: to_string(Map.get(f, :severity, :medium)),
                type: to_string(type),
                # WorkflowAudit keys findings by bare basename (`ci.yml`) so
                # its missing-workflow checks can compare names; qualify at
                # this boundary so SARIF anchors to the real file and
                # `.hypatia-ignore` entries written as `.github/workflows/x`
                # match.
                file:
                  Map.get(f, :file, Map.get(f, :files, ""))
                  |> qualify_workflow_file()
                  |> listify(),
                reason: workflow_finding_message(f),
                action: to_string(Map.get(f, :action, Map.get(f, :fix, :flag)))
              }
              # `:action` stays the remediation VERB it already is
              # (`:pin_sha`, `:add_permissions`, `:narrow_permissions`, ...).
              # The machine-readable recipe ids ride alongside as their own
              # keys rather than overloading it -- same shape as the
              # structural_drift normalizer's `Map.take` above. Before this,
              # 7 `fix_recipe:` and 7 `recipe_id:` declarations in
              # workflow_audit.ex were read by nothing at all.
              # WF026/WF027/WF028 anchor to a line and name their repair script
              # and the SHAs or re-pointed reference involved; keep those so
              # SARIF points at the line and the fleet receives the advertised
              # script and replacement.
              |> Map.merge(
                Map.take(f, [
                  :fix_recipe,
                  :recipe_id,
                  :job,
                  :line,
                  :auto_fixable,
                  :fix_script,
                  :current_sha,
                  :replacement_sha,
                  :replacement,
                  :reusable,
                  :advisory,
                  :certainty,
                  :impact,
                  :gate_effect
                ])
              )
            end)

          results ++ normalized
        else
          results ++
            [
              %{
                rule_module: "workflow_audit",
                severity: "high",
                type: "no_workflows_dir",
                file: ".github/workflows",
                reason: "No .github/workflows/ directory found",
                action: "create"
              }
            ]
        end
      else
        results
      end

    # CI/CD Rules
    results =
      if :cicd_rules in rules do
        root_files = list_root_files(repo_path)

        repo_info = %{
          visibility: "public",
          has_deps:
            File.exists?(Path.join(repo_path, "mix.lock")) or
              File.exists?(Path.join(repo_path, "Cargo.lock")) or
              File.exists?(Path.join(repo_path, "deno.lock")),
          files: root_files,
          # `repo_path` is consulted by the must-have-file check to verify
          # *nested* paths (`.github/dependabot.yml`, `.github/workflows/*`)
          # exist on disk. Without it, the rule could only see root files
          # and so reported every nested requirement as missing — that was
          # the source of three baselined FPs (dependabot.yml, scorecard.yml,
          # the literal string "permissions: read-all") in hypatia#237.
          repo_path: repo_path
        }

        missing = Hypatia.Rules.CicdRules.check_repo_requirements(repo_info)

        normalized =
          Enum.map(missing, fn m ->
            %{
              rule_module: "cicd_rules",
              severity: "high",
              type: "missing_requirement",
              file: m.missing,
              reason: "Required file missing (condition: #{m.condition})",
              action: "create"
            }
          end)

        # Check for banned file extensions in the repo. Findings are filtered
        # through ScannerSuppression so a scoped exemption in `.hypatia-ignore`
        # (or a documented org-policy exemption) can suppress specific files
        # without re-baselining every scan.
        all_files = list_all_files(repo_path)
        banned = Hypatia.Rules.CodeSafety.banned_file_extensions()

        banned_findings =
          Enum.flat_map(banned, fn rule ->
            ext = String.replace(rule.glob, "*", "")

            matches =
              Enum.filter(all_files, fn f ->
                String.ends_with?(f, ext) and not String.contains?(f, "node_modules") and
                  not String.contains?(f, ".git/") and
                  not Hypatia.ScannerSuppression.suppressed?(
                    f,
                    "cicd_rules",
                    "banned_language_file",
                    repo_path: repo_path
                  )
              end)

            Enum.map(matches, fn file ->
              %{
                rule_module: "cicd_rules",
                severity: to_string(rule.severity),
                type: "banned_language_file",
                file: file,
                reason: rule.description,
                action: "flag"
              }
            end)
          end)

        results ++ normalized ++ banned_findings
      else
        results
      end

    # Research Extensions (RE001-RE012) - Snyk/StepSecurity/Endor/academic
    results =
      if :research_extensions in rules do
        case Hypatia.Rules.ResearchExtensions.scan(repo_path) do
          %{findings: findings} ->
            normalized =
              Enum.map(findings, fn f ->
                %{
                  rule_module: "research_extensions",
                  severity: to_string(f.severity),
                  type: f.rule,
                  file: Map.get(f, :file, "."),
                  # RE004 carries its line under `:detail`; the rest carry
                  # none. Both shapes degrade to nil, which SARIF renders
                  # as startLine 1 exactly as before.
                  line: get_in(f, [:detail, :line]) || Map.get(f, :line),
                  reason: f.reason,
                  action: to_string(f.action)
                }
                # RE011 and RE012 are `advisory: true` (flag-only): the class has to cross
                # this seam, or `report_sets/2` counts it toward exit 1.
                |> Map.merge(Map.take(f, [:advisory]))
              end)

            results ++ normalized

          _ ->
            results
        end
      else
        results
      end

    # Workflow Hardening (WH001-WH014) - GitHub Actions hardening.
    #
    # This family defines 22 rules and shipped with a full test suite, but was
    # absent from `@all_rule_modules` and had no normalizer here, so it had NO
    # production caller and emitted NOTHING estate-wide. `scan_all_estate_policies/2`
    # in `Rules` does call it, but that function itself is called only from tests.
    # WH014 (#784) was therefore recorded complete while being inert.
    #
    # `:detail` is a MAP here (as the comment on `workflow_finding_message/1`
    # warns), so the line is read out of it rather than used as the message, and
    # the authored `:reason` is what renders.
    results =
      if :workflow_hardening in rules do
        case Hypatia.Rules.WorkflowHardening.scan(repo_path) do
          %{findings: findings} ->
            # A stale actions.lock ref is reported by workflow_audit as
            # `actions_lock_stale` when that family also runs; WH004 keeps it
            # only for standalone hardening scans, so drop the duplicate here.
            # workflow_audit's unpinned-action check is built on WH004
            # (wh004_scan_content/2) and reports the lockfile itself, so when
            # both families run WH004 and its lockfile findings would repeat
            # every unpinned, exempt or stale ref. Standalone hardening scans
            # keep them.
            # The lockfile finding is dropped only when workflow_audit itself
            # reported it: an unreadable lock (a directory, :eacces) reaches
            # workflow_audit as nil and only hardening reports it.
            audit_reported_lock? =
              Enum.any?(
                results,
                &(Map.get(&1, :rule_module) == "workflow_audit" and
                    Map.get(&1, :type) == "invalid_actions_lock")
              )

            # WH002 "absent" repeats workflow_audit's missing_permissions for the
            # same file; keep WH002's write-all forms, which say more.
            audit_missing_perms =
              for r <- results,
                  Map.get(r, :rule_module) == "workflow_audit",
                  Map.get(r, :type) == "missing_permissions",
                  into: MapSet.new(),
                  do: Path.basename(to_string(Map.get(r, :file, "")))

            findings =
              if :workflow_audit in rules do
                Enum.reject(
                  findings,
                  &(&1.rule == "WH004" or
                      (&1.rule == "invalid_actions_lock" and audit_reported_lock?) or
                      (&1.rule == "WH002" and &1.reason =~ "absent" and
                         MapSet.member?(audit_missing_perms, Path.basename(to_string(&1.file)))))
                )
              else
                findings
              end

            normalized =
              Enum.map(findings, fn f ->
                %{
                  rule_module: "workflow_hardening",
                  severity: to_string(f.severity),
                  type: f.rule,
                  file: Map.get(f, :file, "."),
                  line: get_in(f, [:detail, :line]) || Map.get(f, :line),
                  reason: f.reason,
                  action: to_string(f.action)
                }
                # RE011 is `advisory: true` (flag-only): the class has to cross
                # this seam, or `report_sets/2` counts it toward exit 1.
                |> Map.merge(Map.take(f, [:advisory]))
              end)

            results ++ normalized

          _ ->
            results
        end
      else
        results
      end

    # Code Safety
    results =
      if :code_safety in rules do
        code_findings = scan_code_safety(repo_path)
        results ++ code_findings
      else
        results
      end

    # Migration Rules (ReScript deprecated API detection)
    results =
      if :migration_rules in rules do
        rescript_files = find_files_by_ext(repo_path, ".res")

        migration_findings =
          rescript_files
          # Filter out files that suppression covers (e.g. soundness
          # fixtures under test/soundness/fixtures/ deliberately use
          # deprecated APIs so the scanner has something to flag).
          # Previously this path bypassed ScannerSuppression entirely,
          # producing a false-positive HIGH on every fixture.
          |> Enum.reject(fn file ->
            Hypatia.ScannerSuppression.suppressed?(
              file,
              "migration_rules",
              "deprecated_api",
              repo_path: repo_path
            )
          end)
          |> Enum.flat_map(fn file ->
            case File.read(file) do
              {:ok, content} ->
                deprecated = Hypatia.Rules.MigrationRules.scan_deprecated_usage(content)

                Enum.map(deprecated, fn d ->
                  %{
                    rule_module: "migration_rules",
                    severity: to_string(d.severity),
                    type: "deprecated_api",
                    file: file,
                    reason:
                      "#{d.api} deprecated -- use #{d.replacement} (#{d.count} occurrences)",
                    action: to_string(d.strategy)
                  }
                end)

              _ ->
                []
            end
          end)

        results ++ migration_findings
      else
        results
      end

    # Scorecard (local scan)
    results =
      if :scorecard in rules do
        repo_name = Path.basename(repo_path)

        case Hypatia.ScorecardIngestor.local_scan(repo_path, repo_name) do
          {:ok, patterns} ->
            normalized =
              Enum.map(patterns, fn p ->
                %{
                  rule_module: "scorecard",
                  severity: String.downcase(Map.get(p, "severity", "medium")),
                  type: Map.get(p, "category", "unknown"),
                  file: repo_path,
                  reason: Map.get(p, "description", ""),
                  action: if(Map.get(p, "auto_fixable", false), do: "auto_fix", else: "flag"),
                  remediation: Map.get(p, "remediation", ""),
                  scorecard_check: Map.get(p, "scorecard_check", "")
                }
              end)

            results ++ normalized

          _ ->
            results
        end
      else
        results
      end

    # Green Web Foundation checks
    results =
      if :green_web in rules do
        root_files = list_root_files(repo_path)

        # Collect file contents for workflow and deployment files
        workflows_dir = Path.join(repo_path, ".github/workflows")

        wf_contents =
          if File.dir?(workflows_dir) do
            case Hypatia.FileNames.ls(workflows_dir) do
              {:ok, wf_files} ->
                wf_files
                |> Enum.filter(fn f ->
                  String.ends_with?(f, ".yml") or String.ends_with?(f, ".yaml")
                end)
                |> Enum.map(fn f ->
                  path = Path.join(workflows_dir, f)

                  case File.read(path) do
                    {:ok, content} -> {f, content}
                    _ -> nil
                  end
                end)
                |> Enum.reject(&is_nil/1)
                |> Map.new()

              _ ->
                %{}
            end
          else
            %{}
          end

        findings = Hypatia.Rules.GreenWeb.audit(repo_path, root_files, wf_contents)

        normalized =
          Enum.map(findings, fn f ->
            %{
              rule_module: "green_web",
              severity: to_string(Map.get(f, :severity, :info)),
              type: to_string(Map.get(f, :type, :unknown)),
              file: Map.get(f, :file, ""),
              reason: Map.get(f, :detail, ""),
              action: "flag"
            }
          end)

        results ++ normalized
      else
        results
      end

    # Git State
    results =
      if :git_state in rules do
        case Hypatia.Rules.GitState.scan(repo_path) do
          %{findings: findings} ->
            normalized =
              Enum.map(findings, fn f ->
                %{
                  rule_module: "git_state",
                  severity: to_string(f.severity),
                  type: f.rule,
                  file: Map.get(f, :file, "."),
                  reason: f.reason,
                  action: to_string(f.action)
                }
              end)

            results ++ normalized

          _ ->
            results
        end
      else
        results
      end

    # Dependabot Alerts
    results =
      if :dependabot_alerts in rules do
        case Hypatia.Rules.DependabotAlerts.scan_from_path(repo_path) do
          {:ok, %{findings: findings}} ->
            normalized =
              Enum.map(findings, fn f ->
                %{
                  rule_module: "dependabot_alerts",
                  severity: to_string(f.severity),
                  type: f.rule,
                  file: Map.get(f, :file, ""),
                  reason: f.reason,
                  action: to_string(f.action)
                }
              end)

            results ++ normalized

          {:error, reason} ->
            IO.puts(:stderr, "Warning: Dependabot alerts unavailable: #{reason}")
            results
        end
      else
        results
      end

    # Secret Scanning Alerts
    results =
      if :secret_scanning_alerts in rules do
        case Hypatia.Rules.SecretScanningAlerts.scan_from_path(repo_path) do
          {:ok, %{findings: findings}} ->
            normalized = Enum.map(findings, &normalize_secret_alert/1)

            results ++ normalized

          {:error, reason} ->
            IO.puts(:stderr, "Warning: Secret-scanning alerts unavailable: #{reason}")
            results
        end
      else
        results
      end

    # Code Scanning Alerts
    results =
      if :code_scanning_alerts in rules do
        case Hypatia.Rules.CodeScanningAlerts.scan_from_path(repo_path) do
          {:ok, %{findings: findings}} ->
            normalized =
              Enum.map(findings, fn f ->
                %{
                  rule_module: "code_scanning_alerts",
                  severity: to_string(f.severity),
                  type: f.rule,
                  file: Map.get(f, :file, ""),
                  reason: f.reason,
                  action: to_string(f.action)
                }
              end)

            results ++ normalized

          {:error, reason} ->
            IO.puts(:stderr, "Warning: Code-scanning alerts unavailable: #{reason}")
            results
        end
      else
        results
      end

    # Structural Drift
    results =
      if :structural_drift in rules do
        case Hypatia.Rules.StructuralDrift.scan(repo_path) do
          %{findings: findings} ->
            normalized =
              Enum.map(findings, fn f ->
                %{
                  rule_module: "structural_drift",
                  severity: to_string(f.severity),
                  type: f.rule,
                  file: Map.get(f, :file, "."),
                  reason: f.reason,
                  action: to_string(f.action)
                }
                |> Map.merge(
                  Map.take(f, [:line, :category, :recipe_id, :fix_script, :target, :advisory])
                )
              end)

            results ++ normalized

          _ ->
            results
        end
      else
        results
      end

    # Standards-authored HYP-S009. The evaluator is dormant for repositories
    # that do not carry the canonical rule definition.
    results =
      if :implementation_inside_canon in rules do
        case Hypatia.Rules.ImplementationInsideCanon.scan(repo_path) do
          {:ok, %{findings: findings}} ->
            results ++ findings

          {:error, reason} ->
            IO.puts(:stderr, "Warning: HYP-S009 unavailable: #{inspect(reason)}")
            results
        end
      else
        results
      end

    # ─── Content-pattern rules ───────────────────────────────────────────
    #
    # `CicdRules.scan_content_patterns/1` is a glob+regex, per-line content
    # engine over the `@blocked_patterns` table. It shipped complete but
    # unwired: until now nothing in `lib/` called it, so every table entry
    # carrying `:pattern` + `:applies_to` was dormant and only its unit test
    # ever exercised it. Wiring it here makes rule authoring a matter of
    # adding a table row rather than writing a module.
    #
    # This is the only branch that emits a real `:line`. Everything else
    # normalizes without one, which is why SARIF's `startLine` was uniformly
    # 1 before this landed. Suppression is NOT applied here -- the uniform
    # pass below funnels every finding through ScannerSuppression exactly
    # once, and doing it twice would be both redundant and a second place
    # for exemptions to silently diverge.
    results =
      if :content_patterns in rules do
        normalized =
          repo_path
          |> Hypatia.Rules.CicdRules.scan_content_patterns()
          |> Enum.map(fn f ->
            %{
              rule_module: "content_patterns",
              severity: to_string(Map.get(f, :severity, "medium")),
              type: to_string(f.rule),
              file: f.file,
              line: f.line,
              reason: f.reason,
              action: "flag"
            }
          end)

        results ++ normalized
      else
        results
      end

    results = results ++ opt_in_findings(repo_path, rules)

    # ─── Uniform suppression pass ──────────────────────────────────────
    #
    # Several rule paths above (structural_drift, code_scanning_alerts,
    # git_state, workflow_audit) historically appended findings directly,
    # bypassing ScannerSuppression — so `.hypatia-ignore` entries and the
    # built-in @default_exemptions never took effect for them (e.g. the
    # `code_scanning_alerts/CSA002:hyperpolymath/hypatia` and
    # `structural_drift/SD013:.gitignore` entries that were present but
    # silently inert). Funnel *every* assembled finding through the same
    # path-based predicate here, exactly once. suppressed?/4 still hard-
    # refuses to suppress total-ban findings (banned_language_file), so
    # this cannot silence the language gate.
    results
    |> Enum.reject(fn f ->
      Hypatia.ScannerSuppression.suppressed?(
        Map.get(f, :file, ""),
        Map.get(f, :rule_module, ""),
        to_string(Map.get(f, :type, "")),
        repo_path: repo_path
      )
    end)
    |> reject_frozen_history(repo_path)
    # HYP-01: every finding names its support. Same funnel, exactly once, so
    # no rule module can emit a finding without `support`, `evidence` and a
    # derived `level` (schema/findings.ncl; Hypatia.Verdict).
    |> Enum.map(&Hypatia.Verdict.annotate/1)
  end

  # Leaves out what the verdict grid does not grade, so the baseline gate that
  # reads this output does not either. The number goes to stderr: an exclusion
  # is stated, never silent.
  defp reject_frozen_history(findings, repo_path) do
    {frozen, kept} =
      Enum.split_with(findings, fn f ->
        Hypatia.ScannerSuppression.frozen_history?(
          Map.get(f, :file, ""),
          Map.get(f, :rule_module, ""),
          to_string(Map.get(f, :type, "")),
          repo_path: repo_path
        )
      end)

    if frozen != [] do
      prefixes = Enum.join(Hypatia.ScannerSuppression.frozen_history_prefixes(), ", ")

      IO.puts(
        :stderr,
        "[hypatia] frozen history not reported: #{length(frozen)} finding(s) under #{prefixes}"
      )
    end

    kept
  end

  @doc false
  # A secret-scanning finding in the scan's shared shape. The located line is
  # kept when there is one, so the verdict span and SARIF point at the secret,
  # and so is `detail`: the alert number, its URL and, when the finding is
  # repository-level, why no file location was available.
  def normalize_secret_alert(f) do
    %{
      rule_module: "secret_scanning_alerts",
      severity: to_string(f.severity),
      type: f.rule,
      file: Map.get(f, :file, ""),
      reason: f.reason,
      action: to_string(f.action)
    }
    |> Map.merge(Map.take(f, [:line, :detail]))
  end

  # ─── Opt-in rule modules ─────────────────────────────────────────────
  #
  # These 4 families had detectors and tests but no scan caller. They run
  # only when named in `--rules` (see @opt_in_rule_modules) until canary
  # scans have cleared their false positives; the estate gate's
  # `block-on-high` would otherwise turn every new finding into a red CI.
  defp opt_in_findings(repo_path, rules) do
    Enum.flat_map(@opt_in_rule_modules, fn mod ->
      if mod in rules, do: run_opt_in(mod, repo_path), else: []
    end)
  end

  # SC and BP findings share the WorkflowHardening shape. SupplyChain runs
  # its local checks only; BranchProtection reads owner/repo from the
  # `origin` remote and returns nothing without GITHUB_TOKEN.
  defp run_opt_in(mod, repo_path) when mod in [:supply_chain, :branch_protection] do
    scanner =
      if mod == :supply_chain,
        do: Hypatia.Rules.SupplyChain,
        else: Hypatia.Rules.BranchProtection

    %{findings: findings} = scanner.scan(repo_path)

    Enum.map(findings, fn f ->
      %{
        rule_module: to_string(mod),
        severity: to_string(f.severity),
        type: f.rule,
        file: Map.get(f, :file, "."),
        line: Map.get(f, :line),
        reason: f.reason,
        action: to_string(f.action)
      }
    end)
  end

  defp run_opt_in(:dogfooding, repo_path) do
    repo_path
    |> Hypatia.Rules.Dogfooding.check()
    |> Enum.map(fn f ->
      %{
        rule_module: "dogfooding",
        severity: to_string(f.severity),
        type: f.rule,
        # Repo-relative, so ScannerSuppression's path exemptions apply.
        file: if(f.file, do: Path.relative_to(f.file, repo_path), else: "."),
        line: Map.get(f, :line),
        reason: f.description,
        action: "flag"
      }
    end)
  end

  # AuditPrevention takes evidence, not a path. Supplied: every file path,
  # plus the contents of workflows, Cargo.toml and Rust/JS sources (AP001,
  # AP002 and AP007 look for limits or allowlists in source). Evidence it
  # needs from elsewhere (language count, repo tags, review counts,
  # Scorecard score) is not supplied, so AP004, AP006, AP009, AP010 and
  # AP013 stay silent rather than guess.
  defp run_opt_in(:audit_prevention, repo_path) do
    files = Enum.map(list_all_files(repo_path), &Path.relative_to(&1, repo_path))

    contents =
      for path <- files,
          String.starts_with?(path, ".github/workflows/") or path == "Cargo.toml" or
            Path.extname(path) in [".rs", ".js", ".mjs", ".cjs"],
          full = Path.join(repo_path, path),
          {:ok, %File.Stat{size: size}} <- [File.stat(full)],
          size <= @max_secret_scan_bytes,
          {:ok, body} <- [File.read(full)],
          into: %{},
          do: {path, body}

    %{files: files, contents: contents}
    |> Hypatia.Rules.AuditPrevention.check_all()
    |> Enum.map(fn f ->
      %{
        rule_module: "audit_prevention",
        severity: to_string(f.severity),
        type: f.rule,
        file: ".",
        reason: f.description,
        action: to_string(f.action)
      }
    end)
  end

  # ─── Code safety scanning ────────────────────────────────────────────

  @language_extensions %{
    "rust" => [".rs"],
    "rescript" => [".res"],
    "idris2" => [".idr"],
    "haskell" => [".hs"],
    "ocaml" => [".ml", ".mli"],
    "coq" => [".v"],
    "lean" => [".lean"],
    "agda" => [".agda"],
    "isabelle" => [".thy"],
    "hol4" => [".sml"],
    "zig" => [".zig"],
    "fstar" => [".fst", ".fsti"],
    "ada" => [".adb", ".ads"],
    "nickel" => [".ncl"],
    "elixir" => [".ex", ".exs"],
    "erlang" => [".erl", ".hrl"],
    "shell" => [".sh"],
    "javascript" => [".js", ".mjs"],
    "typescript" => [".ts", ".tsx"]
  }

  defp scan_code_safety(repo_path) do
    language_findings =
      Enum.flat_map(@language_extensions, fn {language, exts} ->
        files =
          Enum.flat_map(exts, fn ext ->
            find_files_by_ext(repo_path, ext)
          end)

        Enum.flat_map(files, fn file ->
          case File.read(file) do
            {:ok, content} ->
              findings = Hypatia.Rules.CodeSafety.scan_content(content, language)
              # Two-stage suppression:
              #
              #   1. Path-based — files under `lib/rules/`, `scripts/fix-scripts/`,
              #      `test/`, `.audittraining/`, etc. are training corpora /
              #      remediation scripts for the very rules being checked.
              #      Content-pattern rules firing in them is self-recursion.
              #
              #   2. File-level allow directive — first 20 lines may declare
              #      `# hypatia: allow code_safety/<rule>` for intentional usage
              #      (e.g. an Idris2 proof file that legitimately needs
              #      `believe_me`). One declaration covers every match.
              findings
              |> Enum.reject(fn f ->
                Hypatia.ScannerSuppression.suppressed?(
                  file,
                  "code_safety",
                  to_string(f.rule),
                  repo_path: repo_path
                ) or
                  Hypatia.ScannerSuppression.file_allowed?(
                    content,
                    "code_safety",
                    to_string(f.rule)
                  )
              end)
              |> Enum.map(fn f ->
                %{
                  rule_module: "code_safety",
                  severity: cli_context_severity(file, f.rule, f.severity),
                  type: to_string(f.rule),
                  file: file,
                  # First match line — SARIF's region.startLine reads this
                  # (sarif.ex) and previously defaulted to 1 for every
                  # code_safety finding (the main.zig:1 defect, issue #834).
                  line: List.first(f.lines, 1),
                  reason:
                    "#{f.description} (#{f.occurrences} occurrences, #{f.cwe}, " <>
                      "line #{Enum.join(f.lines, ", ")})",
                  action: "flag"
                }
              end)

            _ ->
              []
          end
        end)
      end)

    # Native secret scanning across generic text files (including .scm and
    # non-language-specific configs/docs) so leaks are not extension-gated.
    secret_findings =
      repo_path
      |> list_all_files()
      |> Enum.flat_map(&scan_file_for_secrets(&1, repo_path))

    parser_debt =
      find_files_by_ext(repo_path, ".ex")
      |> Enum.flat_map(fn file ->
        case File.read(file) do
          {:ok, content} ->
            Hypatia.Rules.StructuredFormat.scan_content(content)
            |> Enum.map(&Map.put(&1, :file, file))

          _ ->
            []
        end
      end)

    language_findings ++ secret_findings ++ parser_debt
  end

  # Downgrade `unwrap*` / `panic_macro` / `expect_in_hot_path` etc. when
  # they fire inside CLI entry-point code or test code, where idiomatic
  # Rust uses `.unwrap()` to convert "bad CLI input or test fixture
  # failure" into a non-zero exit with a panic. The dangerous-by-default
  # rule still fires for library code; CLI and test contexts are
  # downgraded to `:low`.
  #
  # In-scope contexts: `cli/`, any `main.rs`, any `bin/<name>.rs`, any
  # `build.rs`, the `tools/` directory (RSR convention for one-shot
  # binaries), `fixer/`, and `tests/` directories (integration tests
  # often unwrap to surface assertion failures). Library code under
  # `adapters/src/`, `data/src/`, etc. is unaffected.
  defp cli_context_severity(file, rule, original_severity) do
    if cli_context_rule?(rule) and cli_context_file?(file) do
      to_string(:low)
    else
      to_string(original_severity)
    end
  end

  defp cli_context_rule?(rule)
       when rule in [
              :unwrap_without_check,
              :unwrap_dangerous_default,
              :expect_in_hot_path,
              :panic_macro,
              :todo_macro,
              :unimplemented_macro
            ],
       do: true

  defp cli_context_rule?(_), do: false

  defp cli_context_file?(file) do
    basename = Path.basename(file)

    # `/integration/` covers both `integration/tests/*` and the
    # `integration/src/{lib,ci_simulation/*}.rs` test-utility tree.
    basename in ["main.rs", "build.rs"] or
      String.contains?(file, "/cli/") or
      String.contains?(file, "/bin/") or
      String.contains?(file, "/tools/") or
      String.contains?(file, "/fixer/") or
      String.contains?(file, "/tests/") or
      String.contains?(file, "/integration/") or
      String.ends_with?(file, "_test.rs") or
      String.ends_with?(file, "/scenarios.rs") or
      String.ends_with?(file, "/assertions.rs")
  end

  # Path exemptions, GHA-secret-reference awareness, and inline allow
  # directives all funnel through Hypatia.ScannerSuppression. This is
  # deliberately a small predicate set — provenance-aware suppression that
  # would otherwise be re-discovered every run (training corpora, fixture
  # files, the rule definitions themselves, `${{ secrets.X }}` references
  # which point at the secret store, not leaks). Anything beyond that
  # belongs in .hypatia-baseline.json so it stays visible during review.
  defp scan_file_for_secrets(file, repo_path) do
    rule_module = "security_errors"
    rule_type = "secret_detected"

    with false <-
           Hypatia.ScannerSuppression.suppressed?(file, rule_module, rule_type,
             repo_path: repo_path
           ),
         {:ok, %File.Stat{type: :regular, size: size}} when size <= @max_secret_scan_bytes <-
           File.stat(file),
         {:ok, content} <- File.read(file),
         true <- not String.contains?(content, <<0>>),
         false <-
           Hypatia.ScannerSuppression.file_allowed?(content, rule_module, rule_type) do
      detect_secrets_with_context(content, file, rule_module, rule_type)
    else
      _ -> []
    end
  end

  defp detect_secrets_with_context(content, file, rule_module, rule_type) do
    # Per-line scan so each finding can carry line number and consult
    # inline-allow directives + GHA-secret-reference exemption. Reduces
    # the line set to a uniq `(line_number, label)` so a single line that
    # matches multiple regex patterns still produces one finding.
    lines = String.split(content, "\n")

    lines
    |> Enum.with_index()
    |> Enum.flat_map(fn {line, idx} ->
      prev = if idx > 0, do: Enum.at(lines, idx - 1), else: nil

      cond do
        Hypatia.ScannerSuppression.context_safe_line?(rule_type, line) ->
          []

        Hypatia.ScannerSuppression.inline_allowed?(line, prev, rule_module, rule_type) ->
          []

        true ->
          Hypatia.Rules.SecurityErrors.detect_secrets(line)
          |> Enum.uniq()
          |> Enum.reject(
            &Hypatia.ScannerSuppression.comment_masked_secret_label?(&1, line, idx + 1)
          )
          |> Enum.reject(
            &Hypatia.ScannerSuppression.proof_source_ambiguous_label?(&1, file, line)
          )
          |> Enum.map(fn label ->
            # Placeholder-shaped values and commented-out lines downgrade to
            # medium/report instead of critical/revoke_rotate_and_purge
            # (#746, #748): 45 measured false positives were template
            # placeholders; the gate blocks on critical, so a placeholder
            # must not read as a live leak.
            {severity, action, suffix} =
              Hypatia.ScannerSuppression.secret_line_disposition(line, idx + 1)

            %{
              rule_module: rule_module,
              severity: severity,
              type: rule_type,
              file: file,
              line: idx + 1,
              reason: "Secret found: #{label}#{suffix}",
              action: action
            }
          end)
      end
    end)
  end

  # ─── Output formatting ───────────────────────────────────────────────

  defp output(findings, "json") do
    findings
    |> Enum.map(&(&1 |> json_compat_severity() |> Hypatia.PathEscape.finding()))
    |> Jason.encode!(pretty: true)
    |> IO.puts()
  end

  defp output(findings, "sarif") do
    # SARIF 2.1.0 — see lib/hypatia/sarif.ex. Output goes to stdout
    # so workflows can redirect to a .sarif file and upload-sarif
    # picks it up directly (no Node.js converter needed).
    IO.puts(Hypatia.SARIF.render(findings))
  end

  defp output(findings, "github") do
    # GitHub Actions annotation format
    findings
    |> Enum.map(&Hypatia.PathEscape.finding/1)
    |> Enum.each(fn f ->
      annotation =
        case f.severity do
          "critical" -> "error"
          "high" -> "error"
          "medium" -> "warning"
          "warn" -> "warning"
          _ -> "notice"
        end

      file = Map.get(f, :file, "")
      reason = Map.get(f, :reason, "")
      IO.puts("::#{annotation} file=#{file}::#{reason} [#{Hypatia.Verdict.describe(f)}]")
    end)
  end

  defp output(findings, _text) do
    findings = Enum.map(findings, &Hypatia.PathEscape.finding/1)

    if findings == [] do
      IO.puts(:stderr, "No findings.")
    else
      IO.puts(:stderr, "Found #{length(findings)} issue(s):\n")

      findings
      |> Enum.group_by(& &1.severity)
      |> Enum.sort_by(fn {sev, _} -> Map.get(@severity_order, sev, 5) end)
      |> Enum.each(fn {severity, group} ->
        IO.puts(:stderr, "  [#{String.upcase(severity)}] (#{length(group)} findings)")

        Enum.each(group, fn f ->
          IO.puts(:stderr, "    #{f.file}: #{f.reason} [#{Hypatia.Verdict.describe(f)}]")
        end)

        IO.puts(:stderr, "")
      end)
    end
  end

  # Compatibility shim (standards#787 D260). Callers pinned to standards'
  # hypatia-scan-reusable.yml before bd9313a6 validate the JSON against
  # critical/high/medium/low/info and reject the whole array on one "warn",
  # so ~350 repos failed with "Hypatia did not produce one valid findings
  # array". warn already ranks with medium (@severity_order), so this loses
  # no information. Remove once no caller is pinned to a rejecting copy.
  defp json_compat_severity(%{severity: "warn"} = f), do: %{f | severity: "medium"}
  defp json_compat_severity(f), do: f

  defp output_report(findings, repo_path) do
    findings = Enum.map(findings, &Hypatia.PathEscape.finding/1)
    repo_path = Hypatia.PathEscape.path(repo_path)

    IO.puts("=" |> String.duplicate(72))
    IO.puts("  Hypatia Security & Policy Report")
    IO.puts("  Repository: #{repo_path}")
    IO.puts("  Date: #{DateTime.utc_now() |> DateTime.to_string()}")
    IO.puts("  Version: #{@version}")
    IO.puts("=" |> String.duplicate(72))
    IO.puts("")

    if findings == [] do
      IO.puts("  No issues found. Repository passes all checks.")
    else
      IO.puts("  Total findings: #{length(findings)}")
      IO.puts("")

      by_module = Enum.group_by(findings, & &1.rule_module)

      Enum.each(by_module, fn {mod, group} ->
        IO.puts("  --- #{format_module_name(mod)} ---")

        group
        |> Enum.sort_by(fn f -> Map.get(@severity_order, f.severity, 5) end)
        |> Enum.each(fn f ->
          IO.puts("  [#{String.upcase(f.severity)}] #{f.type}")
          IO.puts("    File:   #{f.file}")
          IO.puts("    Reason: #{f.reason}")
          IO.puts("    Action: #{f.action}")

          if Map.has_key?(f, :remediation) and f.remediation != "" do
            IO.puts("    Fix:    #{f.remediation}")
          end

          IO.puts("")
        end)
      end)
    end

    IO.puts("=" |> String.duplicate(72))
  end

  # ─── Helpers ──────────────────────────────────────────────────────────

  @doc false
  def parse_rules(nil), do: @all_rule_modules

  def parse_rules(rules_str) do
    rules_str
    |> String.split(",", trim: true)
    |> Enum.map(&String.trim/1)
    |> Enum.map(&String.to_existing_atom/1)
    |> Enum.filter(&(&1 in @all_rule_modules or &1 in @opt_in_rule_modules))
    |> case do
      [] -> @all_rule_modules
      rules -> rules
    end
  end

  # CodeQL supports JavaScript/TypeScript, Python, Go, Java/Kotlin, Ruby,
  # C#, C/C++, Swift. A repo whose source is purely Rust + Elixir + Idris
  # (etc.) has nothing for CodeQL to scan, so the standard "every repo gets
  # a codeql.yml" requirement is dropped to avoid a perpetual unclearable
  # finding. See hypatia#237 triage.
  @codeql_extensions ~w(.js .jsx .ts .tsx .mjs .py .go .java .kt .rb .cs
                        .cpp .cc .cxx .c .h .hpp .swift)

  defp has_codeql_supported_language?(repo_path) do
    Enum.any?(@codeql_extensions, fn ext ->
      case find_files_by_ext(repo_path, ext) do
        [_ | _] -> true
        _ -> false
      end
    end)
  end

  defp list_root_files(repo_path) do
    case Hypatia.FileNames.ls(repo_path) do
      {:ok, entries} ->
        Enum.filter(entries, fn e ->
          not File.dir?(Path.join(repo_path, e))
        end)

      _ ->
        []
    end
  end

  defp list_all_files(repo_path) do
    case System.cmd(
           "find",
           [
             repo_path,
             "-type",
             "f",
             "-not",
             "-path",
             "*/.git/*",
             "-not",
             "-path",
             "*/node_modules/*",
             "-not",
             "-path",
             "*/_build/*",
             "-not",
             "-path",
             "*/deps/*",
             "-not",
             "-path",
             "*/target/*"
           ],
           stderr_to_stdout: true
         ) do
      {output, 0} ->
        output |> String.split("\n", trim: true)

      _ ->
        []
    end
  end

  defp find_files_by_ext(repo_path, ext) do
    case System.cmd(
           "find",
           [
             repo_path,
             "-type",
             "f",
             "-name",
             "*#{ext}",
             "-not",
             "-path",
             "*/.git/*",
             "-not",
             "-path",
             "*/node_modules/*",
             "-not",
             "-path",
             "*/_build/*",
             "-not",
             "-path",
             "*/deps/*",
             "-not",
             "-path",
             "*/target/*"
           ],
           stderr_to_stdout: true
         ) do
      {output, 0} ->
        output |> String.split("\n", trim: true)

      _ ->
        []
    end
  end

  @doc false
  # `workflow_audit.ex` authors its message under THREE different keys --
  # measured on 71d9b19: `reason:` 18, `detail:` 11, `description:` 3 -- and
  # this normalizer used to read only `:detail`. Everything else fell through
  # to `describe_workflow_finding/1` and shipped a generated placeholder:
  # `missing_timeout_minutes`, the estate's widest class at 2,526 alerts over
  # 292 repos, rendered as "Issue in ci.yml" in both the JSON and the SARIF
  # `message.text`, while the real remediation text sat unused in the source.
  #
  # Public because the test suite asserts the rendered message DIFFERS from the
  # placeholder. A test asserting only "reason is a non-empty string" passes
  # against the broken version -- which is how this survived.
  #
  # `is_binary/1` guards each limb: several rule modules emit a MAP under
  # `:detail` as structured metadata (branch_protection, baseline_health,
  # secret_scanning_alerts, code_scanning_alerts, workflow_hardening). None of
  # those reach this normalizer today, but an unguarded limb would render a map
  # as the alert message the moment one did.
  def workflow_finding_message(f) do
    cond do
      is_binary(Map.get(f, :detail)) -> f.detail
      is_binary(Map.get(f, :reason)) -> f.reason
      is_binary(Map.get(f, :description)) -> f.description
      true -> describe_workflow_finding(f)
    end
  end

  # Last resort only: every one of these strings is GENERATED, not authored. If
  # a rule's findings render through here, that rule is not emitting a message
  # under any of the three keys above -- fix the rule, do not extend this list.
  defp describe_workflow_finding(f) do
    cond do
      Map.has_key?(f, :action_ref) -> "Action #{f.action_ref} needs attention"
      Map.has_key?(f, :file) -> "Issue in #{f.file}"
      true -> "Workflow issue detected"
    end
  end

  @doc """
  Qualifies bare workflow filenames relative to `.github/workflows`.

  Accepts a filename or a list of filenames, returning the qualified path or
  a list of qualified paths. Strings containing `/`, empty strings, and
  non-string values are returned unchanged. Lists are processed recursively.
  """
  def qualify_workflow_file(names) when is_list(names),
    do: Enum.map(names, &qualify_workflow_file/1)

  def qualify_workflow_file(name) when is_binary(name) and name != "" do
    if String.contains?(name, "/"), do: name, else: Path.join(".github/workflows", name)
  end

  def qualify_workflow_file(other), do: other

  defp listify(val) when is_list(val), do: Enum.join(val, ", ")
  defp listify(val), do: to_string(val)

  defp format_module_name("root_hygiene"), do: "Root Hygiene"
  defp format_module_name("honest_completion"), do: "Honest Completion Audit"
  defp format_module_name("workflow_audit"), do: "Workflow Audit"
  defp format_module_name("cicd_rules"), do: "CI/CD Rules"
  defp format_module_name("code_safety"), do: "Code Safety"
  defp format_module_name("migration_rules"), do: "Migration Rules"
  defp format_module_name("scorecard"), do: "OpenSSF Scorecard"
  defp format_module_name("green_web"), do: "Green Web Foundation"
  defp format_module_name("git_state"), do: "Git State Sync"
  defp format_module_name("dependabot_alerts"), do: "Dependabot Alerts"
  defp format_module_name("secret_scanning_alerts"), do: "Secret Scanning Alerts"
  defp format_module_name("code_scanning_alerts"), do: "Code Scanning Alerts"
  defp format_module_name(other), do: other

  defp print_usage do
    IO.puts("""
    Hypatia #{@version} - Neurosymbolic Code Safety Scanner

    USAGE:
        hypatia <command> [options]

    COMMANDS:
        scan <path>                      Scan directory for security and policy issues
        report <path>                    Generate detailed report with remediation advice
        pr-eligibility                   Query AM010 admin-merge eligibility for a PR
          --owner OWNER                  GitHub owner (org or user)
          --repo REPO                    Repository name
          --pr NUMBER                    PR number
        secret-alerts                    Secret-scanning alerts for one repo (one JSON line)
          --owner OWNER                  GitHub owner (org or user)
          --repo REPO                    Repository name
                                         Token: HYPATIA_SECRET_ALERTS_TOKEN, else GITHUB_TOKEN.
                                         Exit 3 when the alerts cannot be fetched.
        version                          Show version
        help                             Show this help

    pr-eligibility OUTPUT (JSON on stdout):
        {"eligible":true|false,"reason":"AM010"|"licence_requires_owner"|null,
         "phantom_contexts":[...],"required_contexts":[...]}

    OPTIONS:
        --rules, -r <list>      Comma-separated rule modules (default: all)
                                Available: root_hygiene,honest_completion,
                                workflow_audit,cicd_rules,research_extensions,
                                code_safety,migration_rules,scorecard,green_web,
                                git_state,dependabot_alerts,
                                secret_scanning_alerts,code_scanning_alerts,
                                structural_drift,implementation_inside_canon,content_patterns
        --format, -f <fmt>      Output format: json (default), text, github, sarif
        --severity, -s <lvl>    Minimum severity: critical, high, medium (default), low
        --path, -p <dir>        Path to scan (alternative to positional arg)
        --exit-zero             Always exit 0 after a successful scan, even when
                                findings exist. Use in CI when a downstream step
                                gates on severity counts. (See HYPATIA_EXIT_ZERO.)
        --advisory              Also report advisory findings (advisory: true,
                                e.g. WF026/WF027) below the --severity threshold.
                                They never count toward exit 1.
                                (See HYPATIA_ADVISORY.)

    EXIT CODES:
        0   No findings at or above the configured severity threshold,
            OR --exit-zero / HYPATIA_EXIT_ZERO was set and the scan ran cleanly.
        1   Non-advisory findings exist at/above the threshold (default
            behaviour). Advisory findings never cause exit 1.
        2   Error (bad arguments, scan failed, any crash).

    FILE NAMES:
        A name that is not UTF-8 is written with each bad byte as \\xHH and
        each backslash doubled (%HH in SARIF); so is a name that already reads
        that way, so two names never look the same. JSON marks such a finding
        "file_escaped": true.

    ENVIRONMENT:
        HYPATIA_FORMAT          Override --format
        HYPATIA_SEVERITY        Override --severity
        HYPATIA_EXIT_ZERO       If set to a truthy value (1, true, anything
                                non-empty/non-zero), behaves as --exit-zero.
        HYPATIA_ADVISORY        If set to a truthy value, behaves as --advisory.
        HYPATIA_SCOPE_EXCLUDES  Path prefixes of frozen history, comma-separated,
                                not reported (default 9-archive/; empty: none).
                                Secrets and banned languages are always reported.

    EXAMPLES:
        hypatia scan .
        hypatia scan ~/repos/my-project --format text
        hypatia scan . --rules root_hygiene,code_safety --severity high
        hypatia scan . --exit-zero        # CI: emit findings, never fail step
        hypatia scan . --advisory         # also report routable advisory findings
        hypatia report . > report.txt
        HYPATIA_FORMAT=json hypatia scan .
    """)
  end
end
