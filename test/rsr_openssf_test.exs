# SPDX-License-Identifier: MPL-2.0
defmodule Hypatia.RsrOpenSSFTest do
  use ExUnit.Case, async: false
  alias Hypatia.Rules.{RsrConformance, RsrCriteria}
  alias Hypatia.ScorecardIngestor
  @ssot Path.expand("fixtures/a2ml/rsr-criteria-v2.a2ml", __DIR__)
  @moduletag :tmp_dir

  setup %{tmp_dir: tmp} do
    repo = Path.join(tmp, "repo")
    File.mkdir!(repo)
    {_, 0} = System.cmd("git", ["init", "-q"], cd: repo)

    {_, 0} =
      System.cmd("git", ["remote", "add", "origin", "https://github.com/example/project.git"],
        cd: repo
      )

    {_, 0} =
      System.cmd(
        "git",
        [
          "-c",
          "user.name=Tester",
          "-c",
          "user.email=test@example.invalid",
          "-c",
          "commit.gpgsign=false",
          "-c",
          "core.hooksPath=/dev/null",
          "commit",
          "--allow-empty",
          "-qm",
          "fixture"
        ],
        cd: repo
      )

    {head, 0} = System.cmd("git", ["rev-parse", "HEAD"], cd: repo)
    lookup = Path.join(tmp, "curl")
    File.write!(lookup, "#!/bin/sh\ncat \"$(dirname \"$0\")/response\"\n")
    File.chmod!(lookup, 0o755)
    path = System.fetch_env!("PATH")
    System.put_env("PATH", tmp <> ":" <> path)
    on_exit(fn -> System.put_env("PATH", path) end)
    {:ok, catalogue} = RsrCriteria.load(@ssot)

    %{
      repo: repo,
      sha: String.trim(head),
      response: Path.join(tmp, "response"),
      catalogue: catalogue
    }
  end

  defp report(c, slug, commit, score) do
    File.write!(
      c.response,
      Jason.encode!(%{
        repo: %{name: "github.com/" <> slug, commit: commit},
        score: score,
        date: "2026-12-08T11:24:23Z"
      })
    )
  end

  defp verdicts(c, options) do
    {:ok, sc} = RsrConformance.score(c.catalogue, c.repo, options)
    for %{id: id, verdict: v} <- sc.results, id in ["4.2.1", "4.2.2"], do: v
  end

  test "scores exact official thresholds and keeps the default offline", c do
    opts = [openssf_repository: "example/project", source_commit: c.sha]

    for {n, expected} <- [
          {6.9, [:fail, :fail]},
          {7, [:pass, :fail]},
          {8.9, [:pass, :fail]},
          {9, [:pass, :pass]}
        ] do
      report(c, "example/project", c.sha, n)
      assert verdicts(c, opts) == expected
    end

    assert verdicts(c, []) == [:unverified, :unverified]
  end

  test "refuses stale, foreign, malformed and out-of-range reports", c do
    for {slug, commit, n} <- [
          {"example/other", c.sha, 10},
          {"example/project", String.duplicate("0", 40), 10},
          {"example/project", c.sha, "10"},
          {"example/project", c.sha, 11},
          {"example/project", c.sha, -1}
        ] do
      report(c, slug, commit, n)

      assert :unverified ==
               ScorecardIngestor.published_aggregate(c.repo, "example/project", c.sha)
    end

    File.write!(c.response, "unavailable")
    assert :unverified == ScorecardIngestor.published_aggregate(c.repo, "example/project", c.sha)
  end

  test "matches the checkout, origin and cleanliness before using a score", c do
    report(c, "example/project", c.sha, 10)

    assert :unverified ==
             ScorecardIngestor.published_aggregate(
               c.repo,
               "example/project",
               String.duplicate("0", 40)
             )

    assert :unverified == ScorecardIngestor.published_aggregate(c.repo, "example/other", c.sha)
    File.write!(Path.join(c.repo, "local"), "unstaged")
    assert :unverified == ScorecardIngestor.published_aggregate(c.repo, "example/project", c.sha)
  end
end
