# SPDX-License-Identifier: MPL-2.0
defmodule Hypatia.StandardsSecretScanTest do
  use ExUnit.Case, async: true
  alias Hypatia.StandardsSecretScan

  @sha String.duplicate("a", 40)
  @repository %{"full_name" => "metadatastician/standards"}
  @run %{
    "id" => 15,
    "run_attempt" => 2,
    "event" => "push",
    "path" => ".github/workflows/secret-scanner.yml",
    "head_sha" => @sha,
    "head_branch" => "main",
    "repository" => @repository,
    "head_repository" => @repository,
    "conclusion" => "success",
    "status" => "completed"
  }
  defp job(name, steps) do
    %{
      "name" => name,
      "run_id" => 15,
      "run_attempt" => 2,
      "head_sha" => @sha,
      "status" => "completed",
      "conclusion" => "success",
      "steps" =>
        Enum.map(steps, &%{"name" => &1, "conclusion" => "success", "status" => "completed"})
    }
  end

  defp jobs do
    %{
      "total_count" => 3,
      "jobs" => [
        job("scan / rust-secrets", ["Check for hardcoded secrets in Rust"]),
        job("scan / shell-secrets", ["Check for hardcoded secrets in shell scripts"]),
        job("scan / gitleaks", [
          "History scope",
          "Gitleaks secret scan (gating)",
          "Gitleaks secret scan — git history (gating)",
          "Gitleaks secret scan — AsciiDoc mirror (gating)"
        ])
      ]
    }
  end

  test "accepts a complete attempt and binds repository, workflow, revision and event" do
    assert StandardsSecretScan.verdict(@run, jobs(), @sha) == :pass

    for {key, value} <- [
          {"event", "pull_request"},
          {"status", "queued"},
          {"head_sha", "old"},
          {"head_branch", "other"},
          {"path", "other"},
          {"repository", %{}},
          {"head_repository", %{}},
          {"run_attempt", 1}
        ] do
      assert StandardsSecretScan.verdict(Map.put(@run, key, value), jobs(), @sha) == :unverified
    end

    assert StandardsSecretScan.verify(".", nil) == :unverified
  end

  test "incomplete, skipped and failed scan evidence remain distinct" do
    assert StandardsSecretScan.verdict(@run, Map.put(jobs(), "total_count", 4), @sha) ==
             :unverified

    assert StandardsSecretScan.verdict(
             @run,
             put_in(jobs(), ["jobs", Access.at(0), "name"], "scan / gitleaks"),
             @sha
           ) == :unverified

    assert StandardsSecretScan.verdict(
             @run,
             put_in(jobs(), ["jobs", Access.at(0), "steps"], "bad"),
             @sha
           ) == :unverified

    path = ["jobs", Access.at(0), "steps", Access.at(0), "conclusion"]
    assert StandardsSecretScan.verdict(@run, put_in(jobs(), path, "skipped"), @sha) == :unverified
    assert StandardsSecretScan.verdict(@run, put_in(jobs(), path, "failure"), @sha) == :fail

    assert StandardsSecretScan.verdict(%{@run | "conclusion" => "failure"}, jobs(), @sha) ==
             :unverified

    assert StandardsSecretScan.verdict(
             @run,
             put_in(jobs(), ["jobs", Access.at(0), "run_attempt"], 1),
             @sha
           ) == :unverified
  end
end
