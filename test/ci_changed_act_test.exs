# SPDX-License-Identifier: MPL-2.0
defmodule Hypatia.CiChangedActTest do
  use ExUnit.Case, async: false
  alias Hypatia.CiChanged

  @moduletag :act_integration
  @moduletag timeout: 180_000

  test "real noninteractive act runs the prerequisites and reads changed scripts and fixtures" do
    assert System.find_executable("act"),
           "provision the pinned act executable and container daemon"

    repo =
      Path.join(
        System.tmp_dir!(),
        "hypatia-real-act-#{System.pid()}-#{System.os_time(:nanosecond)}"
      )

    File.mkdir_p!(Path.join(repo, ".github/workflows"))
    File.mkdir_p!(Path.join(repo, "scripts"))
    File.mkdir_p!(Path.join(repo, "fixtures"))
    on_exit(fn -> File.rm_rf!(repo) end)

    File.write!(Path.join(repo, ".github/workflows/ci.yml"), """
    on: push
    permissions: read-all
    jobs:
      prepare:
        runs-on: ubuntu-24.04
        steps:
          - uses: actions/checkout@v7
          - run: echo HYPATIA_REAL_ACT_PREREQUISITE
      build:
        needs: prepare
        runs-on: ubuntu-24.04
        steps:
          - uses: actions/checkout@v7
          - run: bash scripts/input.sh
    """)

    script = Path.join(repo, "scripts/input.sh")
    fixture = Path.join(repo, "fixtures/input.txt")
    File.write!(script, "exit 0\n")
    File.write!(fixture, "accepted\n")

    git!(repo, ["init", "-q"])
    git!(repo, ["add", "."])
    git!(repo, ["commit", "-qm", "baseline"])

    File.write!(script, """
    set -eu
    test ! -t 0
    test -z "${GITHUB_TOKEN:-}"
    test "$(cat fixtures/input.txt)" = accepted
    printf 'HYPATIA_REAL_ACT_CHANGED_INPUT\n'
    """)

    jobs = CiChanged.plan(repo, "HEAD").jobs
    build = Enum.find(jobs, &(&1.job == "build"))
    assert %{local_blocker: nil, prerequisites: ["prepare"]} = build

    assert [%{outcome: :completed, output: output}] = CiChanged.execute_jobs(repo, [build])
    assert output =~ "HYPATIA_REAL_ACT_PREREQUISITE"
    assert output =~ "HYPATIA_REAL_ACT_CHANGED_INPUT"

    # Set the working script as the baseline so only the fixture changes.
    git!(repo, ["commit", "-qam", "accept changed script"])
    File.write!(fixture, "rejected\n")
    jobs = CiChanged.plan(repo, "HEAD").jobs
    build = Enum.find(jobs, &(&1.job == "build"))
    assert [%{outcome: :failed}] = CiChanged.execute_jobs(repo, [build])
  end

  defp git!(repo, args) do
    config = ~w(-c commit.gpgsign=false -c user.name=Test -c user.email=test@example.org)
    assert {_, 0} = System.cmd("git", config ++ args, cd: repo, stderr_to_stdout: true)
  end
end
