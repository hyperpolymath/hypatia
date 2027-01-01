# SPDX-License-Identifier: MPL-2.0
defmodule Hypatia.Wh013WorkflowModelTest do
  use ExUnit.Case, async: true
  alias Hypatia.Rules.WorkflowHardening

  defp findings(source) do
    repo = Path.join(System.tmp_dir!(), "wh013-model-#{System.unique_integer([:positive])}")
    File.mkdir_p!(Path.join(repo, ".github/workflows"))
    File.write!(Path.join(repo, ".github/workflows/write.yml"), source)
    on_exit(fn -> File.rm_rf!(repo) end)
    WorkflowHardening.wh013_permission_starved_write(repo)
  end

  test "flow jobs and decoded run values reveal an ungranted write" do
    assert [%{severity: :high, line: 2}] =
             findings("""
             jobs:
               write: {steps: [{run: 'git push origin HEAD'}]}
             """)
  end

  test "flow permissions grant the parsed writer" do
    assert [] =
             findings("""
             jobs:
               write:
                 permissions: {contents: write}
                 steps:
                   - run: git push origin HEAD
             """)
  end

  test "a run key in environment data does not perform a write" do
    assert [] =
             findings("""
             jobs:
               read:
                 steps:
                   - env:
                       run: git push origin HEAD
                     run: echo ready
             """)
  end

  test "a permissions-shaped action input does not grant the job" do
    assert [%{severity: :high}] =
             findings("""
             jobs:
               write:
                 steps:
                   - uses: example/action@v1
                     with:
                       contents: write
                   - run: git push origin HEAD
             """)
  end

  test "a job environment overrides the inherited credential" do
    assert [%{severity: :high}] =
             findings(~S"""
             env:
               GH_TOKEN: ${{ secrets.PUBLISH_PAT }}
             jobs:
               write:
                 env:
                   GH_TOKEN: ${{ github.token }}
                 steps:
                   - run: gh release create v1
             """)
  end

  test "a step environment overrides the inherited credential" do
    assert [%{severity: :high}] =
             findings(~S"""
             env:
               GH_TOKEN: ${{ secrets.PUBLISH_PAT }}
             jobs:
               write:
                 steps:
                   - env:
                       GH_TOKEN: ${{ github.token }}
                     run: gh release create v1
             """)
  end

  test "an unshadowed inherited credential remains recognized" do
    assert [] =
             findings(~S"""
             env: {GH_TOKEN: '${{ secrets.PUBLISH_PAT }}'}
             jobs:
               write: {steps: [{run: 'gh release create v1'}]}
             """)
  end

  test "an aliased masked write retains its own continue-on-error" do
    assert [%{severity: :warn, line: 7}] =
             findings(~S"""
             x-write: &write
               run: gh release create v1
               continue-on-error: true
               env:
                 GH_TOKEN: ${{ secrets.PUBLISH_PAT }}
             jobs:
               publish: {steps: [*write]}
             """)
  end

  test "a YAML comment cannot mask a shell write" do
    assert [%{fix_recipe: "grant-contents-write-to-writing-job"}] =
             findings("""
             jobs:
               write:
                 steps:
                   - run: git push origin HEAD # || true
             """)
  end

  test "a local commit does not require extra permissions for a separately authorized push" do
    workflow = ~S"""
    jobs:
      record:
        steps:
          - run: git commit -m refresh
          - env:
              GH_TOKEN: ${{ secrets.PUBLISH_PAT }}
            run: git push origin HEAD
    """

    assert [] = findings(workflow)
    assert WorkflowHardening.performs_contents_write?("git commit -m refresh")
    uncredentialed = String.replace(workflow, "secrets.PUBLISH_PAT", "github.token")
    assert [%{severity: :high, line: 5}] = findings(uncredentialed)
  end

  test "a continued push with a quoted lease respects the actual remote" do
    workflow = ~S"""
    jobs:
      mirror:
        steps:
          - run: |
              git push \
                --force-with-lease="refs/heads/$DEST:$EXPECTED" \
                backup HEAD:refs/heads/main
    """

    assert [] = findings(workflow)

    for remote <- ["origin", "$REMOTE", "backup$SUFFIX"] do
      assert [%{severity: :high}] = findings(String.replace(workflow, "backup", remote))
    end

    assert WorkflowHardening.performs_contents_write?("git push\necho done")
  end

  test "unrelated credentials on a sibling step do not cover the writer" do
    assert [%{severity: :high, line: 7}] =
             findings(~S"""
             jobs:
               publish:
                 steps:
                   - uses: example/observe@v1
                     env: {GH_TOKEN: '${{ secrets.READ_PAT }}'}
                     with: {token: '${{ secrets.READ_PAT }}'}
                   - run: gh release create v1
             """)
  end

  test "checkout credentials depend on persistence and order" do
    assert [%{severity: :high, line: 8}] =
             findings(~S"""
             jobs:
               publish:
                 steps:
                   - uses: actions/checkout@v4
                     with:
                       token: ${{ secrets.PUBLISH_PAT }}
                       persist-credentials: false
                   - run: git push origin HEAD
                   - uses: actions/checkout@v4
                     with: {token: '${{ secrets.PUBLISH_PAT }}'}
             """)
  end

  test "only a persisted non-default checkout token covers the auto-commit writer" do
    source = ~S"""
    jobs:
      publish:
        steps:
          - uses: actions/checkout@v4
            with: {token: '${{ secrets.PUBLISH_PAT }}', persist-credentials: true}
          - uses: stefanzweifel/git-auto-commit-action@v5
    """

    assert [] = findings(source)
    assert [%{severity: :high}] = findings(String.replace(source, "true", "false"))
    assert [%{severity: :high}] = findings(String.replace(source, "PUBLISH_PAT", "GITHUB_TOKEN"))

    writer = "stefanzweifel/git-auto-commit-action"
    release = String.replace(source, writer, "ncipollo/release-action")
    assert [%{severity: :high}] = findings(release)
  end

  test "a checkout token cannot authorize a release through gh" do
    assert [%{severity: :high}] =
             findings(~S"""
             jobs:
               publish:
                 steps:
                   - uses: actions/checkout@v4
                     with: {token: '${{ secrets.PUBLISH_PAT }}'}
                   - run: git push origin HEAD && gh release create v1
             """)
  end

  test "unreadable YAML is located incomplete analysis" do
    assert [%{severity: :warn, line: 2, detail: %{analysis_status: :unreadable}}] =
             findings("jobs: {}\njobs: {write: {steps: [{run: git push origin HEAD}]}}\n")
  end

  test "effective environment keeps unrelated values and honors an empty override" do
    {:ok, workflow} =
      Hypatia.Workflow.parse("""
      env: {X: first, Y: keep}
      jobs:
        write:
          env: {X: second}
          steps:
            - env: {X: ''}
              run: echo ready
      """)

    [job] = workflow.jobs
    [step] = job.steps
    env = Hypatia.Workflow.effective_env(workflow, job, step)
    assert Hypatia.Workflow.text(env["X"]) == ""
    assert Hypatia.Workflow.text(env["Y"]) == "keep"
  end

  test "effective environment preserves an alias use location" do
    {:ok, workflow} =
      Hypatia.Workflow.parse("""
      x-env: &values
        X: inherited
      jobs:
        write:
          env: *values
          steps:
            - run: echo ready
      """)

    [job] = workflow.jobs
    [step] = job.steps
    env = Hypatia.Workflow.effective_env(workflow, job, step)
    [{"inherited", line_of}] = Hypatia.Workflow.strings(env["X"])
    assert line_of.(0) == 5
  end
end
