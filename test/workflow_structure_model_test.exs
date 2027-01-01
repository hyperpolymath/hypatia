# SPDX-License-Identifier: MPL-2.0
defmodule Hypatia.WorkflowStructureModelTest do
  use ExUnit.Case, async: true
  alias Hypatia.Rules.WorkflowHardening

  defp repository(source) do
    repo =
      Path.join(System.tmp_dir!(), "workflow-structure-#{System.unique_integer([:positive])}")

    File.mkdir_p!(Path.join(repo, ".github/workflows"))
    File.write!(Path.join(repo, ".github/workflows/test.yml"), source)
    on_exit(fn -> File.rm_rf!(repo) end)
    repo
  end

  test "WH001 scans a flow step's decoded run value" do
    source = ~S"""
    jobs: {test: {steps: [{run: 'echo ${{ github.event.pull_request.title }}'}]}}
    """

    repo = repository(source)

    assert [%{rule: "WH001", line: 1}] = WorkflowHardening.wh001_template_injection(repo)
  end

  test "WH001 ignores an environment variable named run" do
    source = ~S"""
    jobs:
      test:
        steps:
          - env:
              run: ${{ github.event.pull_request.title }}
            run: echo ready
    """

    repo = repository(source)

    assert [] = WorkflowHardening.wh001_template_injection(repo)
  end

  test "WH001 locates an aliased run at its use" do
    source = ~S"""
    x-step: &step
      run: echo ${{ github.event.pull_request.title }}
    jobs:
      test:
        steps:
          - *step
    """

    repo = repository(source)

    assert [%{detail: %{line: 6}}] = WorkflowHardening.wh001_template_injection(repo)
  end

  test "WH001 checks adjacent block scripts once each at the expression line" do
    source = ~S"""
    jobs:
      test:
        steps:
          - run: |
              echo ${{ github.event.pull_request.title }}
          - run: |
              echo ${{ github.event.issue.title }}
    """

    repo = repository(source)

    assert [%{detail: %{line: 5}}, %{detail: %{line: 7}}] =
             WorkflowHardening.wh001_template_injection(repo)
  end

  test "WH006 sees a flow job's missing timeout" do
    repo = repository("jobs: {test: {runs-on: ubuntu-latest, steps: [{run: echo}]}}\n")

    assert [%{rule: "WH006", detail: %{job: "test", line: 1}}] =
             WorkflowHardening.wh006_missing_job_timeout(repo)
  end

  test "WH006 does not borrow a step's timeout for the job" do
    source = """
    jobs:
      test:
        steps:
          - timeout-minutes: 3
            run: echo
    """

    repo = repository(source)

    assert [%{rule: "WH006"}] = WorkflowHardening.wh006_missing_job_timeout(repo)
  end

  test "WH006 accepts quoted job keys and exempts a reusable call" do
    source = """
    'jobs':
      test: {timeout-minutes: 5, steps: [{run: echo}]}
      shared: {uses: 'owner/repo/.github/workflows/ci.yml@main'}
    """

    repo = repository(source)

    assert [] = WorkflowHardening.wh006_missing_job_timeout(repo)
  end

  test "an unreadable document carries a located warning for each incomplete check" do
    repo = repository("jobs: {}\njobs: {}\n")

    for {rule, check} <- [
          {"WH001", &WorkflowHardening.wh001_template_injection/1},
          {"WH006", &WorkflowHardening.wh006_missing_job_timeout/1}
        ] do
      assert [%{rule: ^rule, severity: :warn, line: 2, detail: detail}] = check.(repo)
      assert detail.analysis_status == :unreadable
      assert detail.line == 2
      assert detail.column == 1
      assert is_binary(detail.parse_error)
    end
  end

  test "an empty stream has no job or run to inspect" do
    repo = repository("# no jobs yet\n")
    assert [] = WorkflowHardening.wh001_template_injection(repo)
    assert [] = WorkflowHardening.wh006_missing_job_timeout(repo)
  end
end
