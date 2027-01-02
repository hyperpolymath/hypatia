# SPDX-License-Identifier: MPL-2.0
defmodule Hypatia.WorkflowPermissionModelTest do
  use ExUnit.Case, async: true

  alias Hypatia.Rules
  alias Hypatia.Rules.{CicdRules, SupplyChain, WorkflowAudit}

  test "the workflow scanner owns the permissions rule and reads flow job scopes" do
    rule = Enum.find(CicdRules.blocked_patterns(), &(&1.id == :missing_permissions))
    assert rule.reader == :workflow_permissions
    assert CicdRules.check_commit_blocks([]) == []

    granted = "jobs: {build: {'permissions': {contents: read}}}\n"
    refute Enum.any?(Rules.scan_workflow(granted), &(&1.rule == "missing_permissions"))

    data = "jobs:\n  build:\n    steps:\n      - run: |\n          permissions: read-all\n"
    assert Enum.any?(Rules.scan_workflow(data), &(&1.rule == "missing_permissions"))
  end

  test "the typo must be a workflow key" do
    docs = %{
      "root.yml" => "{'npermissions': read-all, jobs: {}}",
      "data.yml" => "env: {npermissions: read-all}"
    }

    assert [%{type: :npermissions_typo, file: "root.yml"}] =
             WorkflowAudit.check_npermissions_typo(docs)
  end

  test "only read-only push and PR jobs without a concurrency group qualify" do
    source = "on: [push]\njobs: {build: {permissions: {contents: read}}}\n"

    check = fn content ->
      WorkflowAudit.check_concurrency_missing_readonly(%{"ci.yml" => content})
    end

    assert [%{rule: "WF021"}] = check.(source)
    assert [] = check.(String.replace(source, "read", "'write'"))
    assert [] = check.(String.replace(source, "push", "workflow_dispatch"))
    assert [] = check.(String.replace(source, "build:", "other: {}, build:"))
    assert [] = check.("concurrency: {group: main}\n" <> source)
    assert [] = check.(String.replace(source, "permissions:", "concurrency: a, permissions:"))
  end

  test "WF021 ignores PR references in reusable and check-suite workflows" do
    for event <- ["workflow_call", "check_suite"] do
      source = """
      on:
        #{event}:
      permissions: {contents: read}
      jobs:
        inspect:
          # On pull_request the caller supplies the commit.
          env:
            PR_ID: ${{ github.event.check_suite.pull_requests[0].id }}
            PR_HEAD: ${{ github.event.pull_request.head.repo.full_name }}
          runs-on: ubuntu-latest
      """

      assert [] = WorkflowAudit.check_concurrency_missing_readonly(%{"ci.yml" => source})
    end
  end

  test "runner labels include aliases and lists, excluding group names and scripts" do
    source = """
    x-labels: &labels [linux, 'self-hosted']
    jobs:
      a: {runs-on: {group: team, labels: *labels}}
    """

    assert [%{rule: "SC007", line: 3, severity: :critical}] =
             SupplyChain.sc007_workflow("org", "repo", "a.yml", source)

    data = """
    jobs:
      a:
        runs-on: {group: self-hosted}
        steps:
          - run: |
              runs-on: self-hosted
    """

    assert [] = SupplyChain.sc007_workflow("org", "repo", "b.yml", data)
  end

  test "Chapel checks use parsed job labels and ignore run block examples" do
    source = """
    jobs:
      build:
        'runs-on': 'ubuntu-latest'
        steps:
          - run: |
              echo CHAPEL_DEB_URL
              runs-on: ubuntu-24.04
    """

    assert [%{rule: "WF024", runs_on: ["ubuntu-latest"]}] =
             WorkflowAudit.check_chapel_abi_runs_on_mismatch(%{"build.yml" => source})
  end

  test "unreadable input cannot produce a repair recommendation" do
    bad = "jobs: {}\njobs: {}\n# CHAPEL_DEB_URL\n"
    docs = %{"bad.yml" => bad}

    assert [%{line: 2, action: :report}] = SupplyChain.sc007_workflow("o", "r", "bad.yml", bad)

    for check <- [
          &WorkflowAudit.check_npermissions_typo/1,
          &WorkflowAudit.check_concurrency_missing_readonly/1
        ] do
      assert [%{line: 2, type: :incomplete_workflow_analysis, action: :report}] = check.(docs)
    end

    issues = Rules.scan_workflow(bad)
    assert Enum.any?(issues, &(&1.rule == "incomplete_permission_analysis"))
    refute Enum.any?(issues, &(&1.rule == "missing_permissions"))
  end
end
