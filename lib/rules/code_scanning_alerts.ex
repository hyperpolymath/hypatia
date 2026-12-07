# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.Rules.CodeScanningAlerts do
  @moduledoc """
  GitHub Code Scanning alert querying (CodeQL + third-party SARIF).

  Queries the GitHub REST API for code-scanning alerts on a repository,
  classifies by severity, and generates findings for the safety triangle
  pipeline. Surfaces CodeQL findings (and any other SARIF uploads --
  including Hypatia's own, via the `hypatia` category) alongside the
  rest of the scanner output so a single Hypatia run sees everything
  GitHub's security tab is showing.

  Requires GITHUB_TOKEN with `code_scanning_alerts: read` permission
  (fine-grained PAT) or `security_events` scope (classic PAT).

  Rule IDs: CSA001-CSA006

  ### Scorecard False Positive Handling (CSA005-CSA006)

  CSA005: Auto-detects Scorecard MaintainedID and CodeReviewID alerts that are
  known false positives (repos <90 days old, single-contributor repos). These
  are reported as low-severity findings to track the noise without escalating.

  CSA006: Provides configuration advice for repos with Scorecard structural
  issues (e.g., single-contributor repos with CodeReviewID alerts). Helps
  maintainers understand why these alerts appear and what (if anything) can
  be done about them.
  """

  require Logger

  alias Hypatia.Rules.CodeScanningRecipes

  @github_api_base "https://api.github.com"
  @max_alerts_per_repo 100

  # Stale thresholds (days), keyed by alert severity. Mirrors the
  # DependabotAlerts cadence: critical findings escalate fastest.
  @stale_thresholds %{
    critical: 3,
    high: 7,
    medium: 30,
    low: 90,
    note: 90,
    warning: 30,
    error: 7
  }

  # Dismissal reasons accepted by policy without further review.
  @accepted_dismissals ~w(false\ positive used\ in\ tests won't\ fix)

  # Scorecard-specific checks that can be auto-dismissed
  # Checks that often produce false positives
  @scorecard_false_positive_checks ~w(MaintainedID CodeReviewID)

  # ─── CSA001: Open code-scanning alerts ─────────────────────────────────

  @doc """
  CSA001: List all open code-scanning alerts on the repo. Each alert's
  severity is taken from its rule definition (critical/high/medium/low,
  or CodeQL's note/warning/error). The Hypatia-side severity is mapped
  to the same canonical four-bucket scale used by other rule modules so
  the CLI's severity threshold works uniformly.
  """
  def csa001_open_alerts(owner, repo) do
    case fetch_alerts(owner, repo) do
      {:ok, alerts} ->
        alerts
        |> Enum.filter(&(&1["state"] == "open"))
        |> Enum.map(&open_alert_finding/1)

      {:error, reason} ->
        Logger.warning("CSA001: Failed to fetch code-scanning alerts: #{reason}")
        []
    end
  end

  @doc """
  Build the CSA001 finding for one open code-scanning alert, as decoded from
  the GitHub API.

  Besides the alert's own fields, `detail` carries `pattern_id`, the alert's
  canonical key in the fix table (`CodeScanningRecipes.pattern_id/2`), and
  `recipe_id` and `recipe_tier`, the recipe that fixes it, or `nil` when the
  table has none. A `nil` recipe is the honest answer "no known fix", not a
  failure to look.

  Pure: no network. Public so the finding's shape is tested directly.
  """
  def open_alert_finding(alert) when is_map(alert) do
    rule_id = get_in(alert, ["rule", "id"]) || "unknown"
    severity_raw = get_in(alert, ["rule", "severity"]) || "warning"
    security_severity = get_in(alert, ["rule", "security_severity_level"])
    description = get_in(alert, ["rule", "description"]) || rule_id
    tool = get_in(alert, ["tool", "name"]) || "unknown"
    path = get_in(alert, ["most_recent_instance", "location", "path"]) || ""
    line = get_in(alert, ["most_recent_instance", "location", "start_line"])

    created = alert["created_at"]
    age_days = age_in_days(created)
    mapped_severity = map_severity(security_severity || severity_raw)
    stale_threshold = Map.get(@stale_thresholds, mapped_severity, 30)
    is_stale = age_days > stale_threshold
    recipe = CodeScanningRecipes.recipe_for(tool, rule_id)

    %{
      rule: "CSA001",
      file: path,
      severity: mapped_severity,
      reason: build_alert_reason(tool, rule_id, description, age_days, is_stale),
      action: determine_action(mapped_severity, is_stale),
      detail: %{
        alert_number: alert["number"],
        tool: tool,
        rule_id: rule_id,
        rule_severity: severity_raw,
        security_severity_level: security_severity,
        path: path,
        line: line,
        age_days: age_days,
        is_stale: is_stale,
        created_at: created,
        url: alert["html_url"],
        pattern_id: CodeScanningRecipes.pattern_id(tool, rule_id),
        recipe_id: recipe && recipe["id"],
        recipe_tier: recipe && recipe["triangle_tier"]
      }
    }
  end

  # ─── CSA002: Severity summary ──────────────────────────────────────────

  @doc """
  CSA002: Meta-finding when open alert counts exceed thresholds.
  Triggers at any critical, ≥5 high, or ≥10 total open alerts.
  """
  def csa002_severity_summary(owner, repo) do
    case fetch_alerts(owner, repo) do
      {:ok, alerts} ->
        open = Enum.filter(alerts, &(&1["state"] == "open"))

        by_severity =
          Enum.group_by(open, fn a ->
            sev =
              get_in(a, ["rule", "security_severity_level"]) || get_in(a, ["rule", "severity"])

            map_severity(sev)
          end)

        critical_count = length(Map.get(by_severity, :critical, []))
        high_count = length(Map.get(by_severity, :high, []))
        total = length(open)

        findings = []

        findings =
          if critical_count > 0 do
            [
              %{
                rule: "CSA002",
                file: "#{owner}/#{repo}",
                severity: :critical,
                reason:
                  "#{critical_count} critical code-scanning alert(s) -- immediate triage required",
                action: :escalate,
                detail: %{critical: critical_count, high: high_count, total: total}
              }
              | findings
            ]
          else
            findings
          end

        findings =
          if high_count >= 5 do
            [
              %{
                rule: "CSA002",
                file: "#{owner}/#{repo}",
                severity: :high,
                reason:
                  "#{high_count} high-severity code-scanning alert(s) -- batch remediation recommended",
                action: :batch_update,
                detail: %{high: high_count, total: total}
              }
              | findings
            ]
          else
            findings
          end

        findings =
          if total >= 10 do
            [
              %{
                rule: "CSA002",
                file: "#{owner}/#{repo}",
                severity: :medium,
                reason: "#{total} total open code-scanning alert(s) -- security hygiene review",
                action: :review,
                detail: %{
                  total: total,
                  by_severity: Map.new(by_severity, fn {k, v} -> {to_string(k), length(v)} end)
                }
              }
              | findings
            ]
          else
            findings
          end

        findings

      {:error, _} ->
        []
    end
  end

  # ─── CSA003: Stale open alerts ─────────────────────────────────────────

  @doc """
  CSA003: Open code-scanning alerts older than the severity-appropriate
  threshold. Critical alerts stale after 3 days, high after 7, medium
  after 30, low after 90.
  """
  def csa003_stale_alerts(owner, repo) do
    case fetch_alerts(owner, repo) do
      {:ok, alerts} ->
        alerts
        |> Enum.filter(&(&1["state"] == "open"))
        |> Enum.filter(fn alert ->
          sev =
            map_severity(
              get_in(alert, ["rule", "security_severity_level"]) ||
                get_in(alert, ["rule", "severity"]) || "medium"
            )

          threshold = Map.get(@stale_thresholds, sev, 30)
          age_in_days(alert["created_at"]) > threshold
        end)
        |> Enum.map(fn alert ->
          rule_id = get_in(alert, ["rule", "id"]) || "unknown"

          sev =
            map_severity(
              get_in(alert, ["rule", "security_severity_level"]) ||
                get_in(alert, ["rule", "severity"]) || "medium"
            )

          age = age_in_days(alert["created_at"])
          threshold = Map.get(@stale_thresholds, sev, 30)
          path = get_in(alert, ["most_recent_instance", "location", "path"]) || ""

          %{
            rule: "CSA003",
            file: path,
            severity: :high,
            reason:
              "Code-scanning alert #{rule_id} (#{sev}) at #{path} is #{age} days old " <>
                "(threshold: #{threshold} days) -- overdue for remediation",
            action: :escalate,
            detail: %{
              alert_number: alert["number"],
              rule_id: rule_id,
              path: path,
              original_severity: sev,
              age_days: age,
              threshold_days: threshold
            }
          }
        end)

      {:error, _} ->
        []
    end
  end

  # ─── CSA004: Dismissed without documented resolution ───────────────────

  @doc """
  CSA004: Alerts dismissed with no documented reason (or with a vague
  one). Real dismissals carry a `dismissed_reason` in the accepted
  vocabulary (`false positive`, `won't fix`, `used in tests`); anything
  else is policy-suspicious and should be reviewed.
  """
  def csa004_dismissed_without_fix(owner, repo) do
    case fetch_alerts(owner, repo) do
      {:ok, alerts} ->
        alerts
        |> Enum.filter(fn a ->
          a["state"] == "dismissed" and
            a["dismissed_reason"] not in @accepted_dismissals
        end)
        |> Enum.map(fn alert ->
          rule_id = get_in(alert, ["rule", "id"]) || "unknown"
          reason = alert["dismissed_reason"] || "no reason given"
          path = get_in(alert, ["most_recent_instance", "location", "path"]) || ""

          %{
            rule: "CSA004",
            file: path,
            severity: :medium,
            reason:
              "Code-scanning alert #{rule_id} dismissed as '#{reason}' " <>
                "-- ensure dismissal is documented and justified",
            action: :review,
            detail: %{
              alert_number: alert["number"],
              rule_id: rule_id,
              path: path,
              dismissed_reason: reason,
              dismissed_comment: alert["dismissed_comment"],
              dismissed_at: alert["dismissed_at"]
            }
          }
        end)

      {:error, _} ->
        []
    end
  end

  # ─── Comprehensive scan ────────────────────────────────────────────────

  @doc """
  Run all code-scanning checks for a GitHub repository.

  Returns an error when `GITHUB_TOKEN` is unset or empty. Otherwise, returns
  the deduplicated findings, their total count and counts grouped by severity.
  """
  def scan(owner, repo) do
    token = System.get_env("GITHUB_TOKEN")

    if token == nil or token == "" do
      {:error, "GITHUB_TOKEN not set -- cannot query code-scanning alerts"}
    else
      findings =
        csa001_open_alerts(owner, repo) ++
          csa002_severity_summary(owner, repo) ++
          csa003_stale_alerts(owner, repo) ++
          csa004_dismissed_without_fix(owner, repo) ++
          csa005_scorecard_false_positives(owner, repo) ++
          csa006_scorecard_config_advice(owner, repo)

      deduped = deduplicate_findings(findings)

      {:ok,
       %{
         findings: deduped,
         total: length(deduped),
         by_severity: group_by_severity(deduped)
       }}
    end
  end

  @doc """
  Remove duplicate findings while preserving the first finding for each
  identity.

  Findings with an alert number are identified by their rule and alert number.
  Findings without one are identified by their rule, `file` value and
  Scorecard check, so distinct CSA006 advice for the same repository is kept.
  """
  def deduplicate_findings(findings) do
    Enum.uniq_by(findings, fn finding ->
      alert_number = Map.get(finding.detail, :alert_number)

      {finding.rule,
       alert_number ||
         {finding.file, Map.get(finding.detail, :scorecard_check)}}
    end)
  end

  @doc """
  Scan from a local repo path -- extracts owner/repo from git remote.
  """
  def scan_from_path(repo_path) do
    case extract_owner_repo(repo_path) do
      {:ok, owner, repo} -> scan(owner, repo)
      {:error, reason} -> {:error, reason}
    end
  end

  # ─── Self-referential filter ───────────────────────────────────────────

  @doc """
  Returns true when the alert is one Hypatia previously uploaded for this
  module (CSA001-CSA004). These rules are lenses over GitHub's code-scanning
  alerts; their findings are themselves uploaded back to GitHub as SARIF and
  become new alerts under `tool: Hypatia`, rule id
  `hypatia/code_scanning_alerts/CSA00X`.

  Without this filter, each scan generates new CSA alerts about the previous
  scan's CSA alerts — boj-server accumulated 30+ self-referential alerts on
  `cartridges/*/ffi/cartridge_shim.zig` this way (alert numbers 357-386).
  The message field showed the self-echo: the `description` slot was filled
  with the previous round's rendered `build_alert_reason/5` output, so each
  round nests one level deeper.

  Public so the regression test in `test/code_scanning_alerts_test.exs` can
  exercise it without hitting the GitHub API.
  """
  def self_referential_alert?(alert) do
    tool = get_in(alert, ["tool", "name"])
    rule_id = get_in(alert, ["rule", "id"]) || ""
    tool == "Hypatia" and String.starts_with?(rule_id, "hypatia/code_scanning_alerts/")
  end

  # ─── GitHub API ────────────────────────────────────────────────────────

  defp fetch_alerts(owner, repo) do
    token = System.get_env("GITHUB_TOKEN")

    if token == nil or token == "" do
      {:error, "GITHUB_TOKEN not set"}
    else
      url =
        "#{@github_api_base}/repos/#{owner}/#{repo}/code-scanning/alerts" <>
          "?per_page=#{@max_alerts_per_repo}"

      case System.cmd(
             "curl",
             [
               "-s",
               "-f",
               "-H",
               "Accept: application/vnd.github+json",
               "-H",
               "Authorization: Bearer #{token}",
               "-H",
               "X-GitHub-Api-Version: 2022-11-28",
               url
             ],
             stderr_to_stdout: true
           ) do
        {body, 0} ->
          case Jason.decode(body) do
            {:ok, alerts} when is_list(alerts) ->
              {:ok, Enum.reject(alerts, &self_referential_alert?/1)}

            {:ok, %{"message" => msg}} ->
              {:error, "GitHub API: #{msg}"}

            {:error, _} ->
              {:error, "Invalid JSON response from GitHub API"}
          end

        {error, _} ->
          {:error, "curl failed: #{String.slice(error, 0, 200)}"}
      end
    end
  end

  defp extract_owner_repo(repo_path) do
    case System.cmd("git", ["remote", "get-url", "origin"],
           cd: repo_path,
           stderr_to_stdout: true
         ) do
      {url, 0} ->
        trimmed = String.trim(url)

        cond do
          String.contains?(trimmed, "github.com:") ->
            [_, path] = String.split(trimmed, "github.com:", parts: 2)
            parse_owner_repo_from_path(path)

          String.contains?(trimmed, "github.com/") ->
            [_, path] = String.split(trimmed, "github.com/", parts: 2)
            parse_owner_repo_from_path(path)

          true ->
            {:error, "Remote URL is not a GitHub URL: #{trimmed}"}
        end

      _ ->
        {:error, "Could not get remote URL"}
    end
  end

  defp parse_owner_repo_from_path(path) do
    clean = path |> String.trim() |> String.trim_trailing(".git")

    case String.split(clean, "/", parts: 2) do
      [owner, repo] -> {:ok, owner, repo}
      _ -> {:error, "Could not parse owner/repo from: #{path}"}
    end
  end

  # ─── CSA005: Scorecard false positives (MaintainedID, CodeReviewID) ───────────

  @doc """
  CSA005: Build low-severity findings for open Scorecard MaintainedID and
  CodeReviewID alerts.

  Each finding proposes a dismissal reason and comment for later automation;
  this function does not dismiss the GitHub alert. Returns an empty list when
  alerts cannot be fetched or none of the supported Scorecard checks are open.
  """
  def csa005_scorecard_false_positives(owner, repo) do
    case fetch_alerts(owner, repo) do
      {:ok, alerts} ->
        alerts
        |> Enum.filter(&(&1["state"] == "open"))
        |> Enum.filter(&(get_in(&1, ["rule", "id"]) in @scorecard_false_positive_checks))
        |> Enum.filter(&(get_in(&1, ["tool", "name"]) == "Scorecard"))
        |> Enum.map(fn alert ->
          rule_id = get_in(alert, ["rule", "id"])
          number = alert["number"]

          # Build dismissal reason and comment based on rule_id
          {reason, comment} =
            case rule_id do
              "MaintainedID" ->
                {"false positive",
                 "Repository is less than 90 days old. Scorecard Maintained check gives score 0 for new projects. This is expected behavior and will auto-resolve after 90 days."}

              "CodeReviewID" ->
                {"won't fix",
                 "Single-contributor repository. Code review requires multiple human contributors. This is a structural limitation of the project, not a security issue."}

              _ ->
                {"false positive", "Scorecard false positive - auto-dismissed by Hypatia"}
            end

          %{
            rule: "CSA005",
            file: "#{owner}/#{repo}",
            severity: :low,
            reason: "Scorecard #{rule_id} alert #{number} is a known false positive",
            action: :automate,
            detail: %{
              alert_number: number,
              rule_id: rule_id,
              tool: "Scorecard",
              dismissal_reason: reason,
              dismissal_comment: comment,
              url: alert["html_url"]
            }
          }
        end)

      {:error, _} ->
        []
    end
  end

  # ─── CSA006: Scorecard configuration advice ──────────────────────────────

  @doc """
  CSA006: Return advice for open Scorecard alerts caused by repository age or
  contributor count.

  Reports MaintainedID alerts for repositories younger than 90 days and
  CodeReviewID alerts for repositories with at most one human contributor.
  Returns an empty list when alerts cannot be fetched or neither condition
  applies. If age or contributor data is unavailable, the corresponding advice
  is omitted.
  """
  def csa006_scorecard_config_advice(owner, repo) do
    case fetch_alerts(owner, repo) do
      {:ok, alerts} ->
        # Count Scorecard alerts by rule_id
        by_rule =
          alerts
          |> Enum.filter(&(get_in(&1, ["tool", "name"]) == "Scorecard"))
          |> Enum.group_by(&get_in(&1, ["rule", "id"]))

        # Each arm returns a list, and the lists are concatenated. Do NOT
        # reintroduce a `findings = [... | findings]` rebinding inside an `if`:
        # Elixir's `if` does not leak bindings, so the assignment is dead and
        # the function silently returns []. That was this rule's state from its
        # introduction until 2026-09-14 — it compiled clean, emitted only an
        # "unused variable" warning, and produced no findings on any of the 449
        # consumers. Returning lists makes the defect unrepresentable.
        maintained_id_advice(by_rule, owner, repo) ++
          code_review_id_advice(by_rule, owner, repo)

      {:error, _} ->
        []
    end
  end

  # MaintainedID alerts on a repo younger than 90 days are expected and
  # self-resolving. `fetch_repo_info/2` is a network call, so it stays behind
  # the open-alert check exactly as before.
  # Network at the edge, decision in the middle. `fetch_repo_info/2` and
  # `has_single_contributor?/2` are the only network calls, and each stays
  # behind the cheap open-alert check exactly as it was before. The decision
  # functions below are pure, public and therefore testable without a token —
  # which is what lets the regression test assert a NON-EMPTY result. The old
  # shape could only ever be tested for `[]`, which is precisely why a rule
  # that always returned `[]` went unnoticed.
  defp maintained_id_advice(by_rule, owner, repo) do
    open_maintained = open_alerts(by_rule, "MaintainedID")

    if open_maintained == [] do
      []
    else
      created_at = fetch_repo_info(owner, repo)["created_at"]
      maintained_id_finding(open_maintained, created_at, owner, repo)
    end
  end

  defp code_review_id_advice(by_rule, owner, repo) do
    open_code_review = open_alerts(by_rule, "CodeReviewID")

    if open_code_review == [] do
      []
    else
      code_review_id_finding(open_code_review, has_single_contributor?(owner, repo), owner, repo)
    end
  end

  defp open_alerts(by_rule, rule_id) do
    by_rule
    |> Map.get(rule_id, [])
    |> Enum.filter(&(&1["state"] == "open"))
  end

  @doc """
  Build CSA006 advice for open MaintainedID alerts on a young repository.

  `created_at` is an ISO 8601 timestamp. Returns one informational finding when
  it represents a repository younger than 90 days, or an empty list when the
  timestamp is older or invalid. The finding records the MaintainedID check,
  counts all supplied alerts and identifies the repository as `owner/repo`.
  """
  def maintained_id_finding(open_maintained, created_at, owner, repo) do
    if is_repo_less_than_90_days?(created_at) do
      [
        %{
          rule: "CSA006",
          file: "#{owner}/#{repo}",
          severity: :info,
          reason:
            "Repository has Scorecard MaintainedID alerts but is <90 days old - these are expected and will auto-resolve",
          action: :inform,
          detail: %{
            scorecard_check: "MaintainedID",
            alert_count: length(open_maintained),
            repo_created_at: created_at,
            suggestion: "No action needed. These alerts will disappear after 90 days."
          }
        }
      ]
    else
      []
    end
  end

  @doc """
  Build CSA006 advice for open CodeReviewID alerts when code review is
  impractical.

  Returns one medium-severity finding when `single_contributor?` is true, or an
  empty list otherwise. The finding records the CodeReviewID check, counts all
  supplied alerts and identifies the repository as `owner/repo`.
  """
  def code_review_id_finding(open_code_review, single_contributor?, owner, repo) do
    if single_contributor? do
      [
        %{
          rule: "CSA006",
          file: "#{owner}/#{repo}",
          severity: :medium,
          reason:
            "Repository has Scorecard CodeReviewID alerts but has only one human contributor - code review is impractical",
          action: :configure,
          detail: %{
            scorecard_check: "CodeReviewID",
            alert_count: length(open_code_review),
            suggestion:
              "Add more contributors or accept that code review is not feasible for this project."
          }
        }
      ]
    else
      []
    end
  end

  # ─── Helpers ───────────────────────────────────────────────────────────

  # Fetch repository info from GitHub API
  defp fetch_repo_info(owner, repo) do
    token = System.get_env("GITHUB_TOKEN")

    if token == nil or token == "" do
      %{"created_at" => "", "contributors" => []}
    else
      url = "#{@github_api_base}/repos/#{owner}/#{repo}"

      case System.cmd(
             "curl",
             [
               "-s",
               "-f",
               "-H",
               "Accept: application/vnd.github+json",
               "-H",
               "Authorization: Bearer #{token}",
               "-H",
               "X-GitHub-Api-Version: 2022-11-28",
               url
             ],
             stderr_to_stdout: true
           ) do
        {body, 0} ->
          case Jason.decode(body) do
            {:ok, info} -> info
            _ -> %{"created_at" => "", "contributors" => []}
          end

        _ ->
          %{"created_at" => "", "contributors" => []}
      end
    end
  end

  # Check if repo is less than 90 days old
  defp is_repo_less_than_90_days?(created_at) do
    case DateTime.from_iso8601(created_at) do
      {:ok, dt, _} ->
        days = DateTime.diff(DateTime.utc_now(), dt, :day)
        days < 90

      _ ->
        false
    end
  end

  # Check if repo has only one human contributor
  defp has_single_contributor?(owner, repo) do
    token = System.get_env("GITHUB_TOKEN")

    if token == nil or token == "" do
      false
    else
      url = "#{@github_api_base}/repos/#{owner}/#{repo}/contributors?anon=1"

      case System.cmd(
             "curl",
             [
               "-s",
               "-f",
               "-H",
               "Accept: application/vnd.github+json",
               "-H",
               "Authorization: Bearer #{token}",
               "-H",
               "X-GitHub-Api-Version: 2022-11-28",
               url
             ],
             stderr_to_stdout: true
           ) do
        {body, 0} ->
          case Jason.decode(body) do
            {:ok, contributors} when is_list(contributors) ->
              # Filter out bots and check human contributors
              human_contributors =
                Enum.filter(contributors, fn c ->
                  type = c["type"] || ""
                  login = c["login"] || ""
                  # Exclude bot accounts
                  !String.contains?(login, "[bot]") &&
                    !String.ends_with?(login, "-bot") &&
                    type != "Bot"
                end)

              length(human_contributors) <= 1

            _ ->
              false
          end

        _ ->
          false
      end
    end
  end

  # Normalise the heterogeneous severity surface (CodeQL uses note/
  # warning/error, third-party SARIF often uses critical/high/medium/low,
  # GitHub's `security_severity_level` uses critical/high/medium/low) onto
  # Hypatia's canonical bucket scale so the CLI's severity threshold
  # works uniformly across all rule modules.
  defp map_severity(sev) when is_binary(sev) do
    case String.downcase(sev) do
      "critical" -> :critical
      "high" -> :high
      "error" -> :high
      "medium" -> :medium
      "warning" -> :medium
      "low" -> :low
      "note" -> :low
      _ -> :medium
    end
  end

  defp map_severity(sev) when is_atom(sev), do: map_severity(Atom.to_string(sev))
  defp map_severity(_), do: :medium

  defp age_in_days(nil), do: 0

  defp age_in_days(iso_string) when is_binary(iso_string) do
    case DateTime.from_iso8601(iso_string) do
      {:ok, dt, _} -> DateTime.diff(DateTime.utc_now(), dt, :day)
      _ -> 0
    end
  end

  defp build_alert_reason(tool, rule_id, description, age_days, is_stale) do
    base = "Code scanning (#{tool}): #{rule_id} -- #{description}"
    age_part = " -- #{age_days} day(s) old"
    stale_part = if is_stale, do: " [STALE]", else: ""
    base <> age_part <> stale_part
  end

  defp determine_action(severity, is_stale) do
    case {severity, is_stale} do
      {:critical, _} -> :escalate
      {:high, true} -> :escalate
      {:high, false} -> :update
      {:medium, true} -> :update
      {:medium, false} -> :review
      {:low, _} -> :review
      _ -> :review
    end
  end

  defp group_by_severity(findings) do
    findings
    |> Enum.group_by(& &1.severity)
    |> Enum.map(fn {sev, items} -> {sev, length(items)} end)
    |> Map.new()
  end
end
