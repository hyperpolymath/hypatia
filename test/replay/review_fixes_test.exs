# SPDX-License-Identifier: MPL-2.0
# Review findings on #1344 to #1346: what the collector runs and when, and which
# rows of a corpus belong to the past.

defmodule Hypatia.Replay.ReviewFixesTest do
  use ExUnit.Case, async: false

  alias Hypatia.Replay.{Collector, Evaluate}

  setup do
    root = Path.join(System.tmp_dir!(), "review-fixes-#{System.unique_integer([:positive])}")
    File.mkdir_p!(Path.join(root, "home"))
    on_exit(fn -> File.rm_rf!(root) end)
    %{root: root}
  end

  defp git(dir, args, date \\ "2026-01-01T12:00:00Z") do
    env = [{"GIT_AUTHOR_DATE", date}, {"GIT_COMMITTER_DATE", date}]

    who = [
      "-c",
      "user.name=t",
      "-c",
      "user.email=t@example.invalid",
      "-c",
      "commit.gpgsign=false"
    ]

    {out, 0} = System.cmd("git", who ++ args, cd: dir, env: env, stderr_to_stdout: true)
    String.trim(out)
  end

  test "a dated snapshot does not take a commit of a branch that was merged later", %{root: root} do
    origin = Path.join(root, "origin")
    File.mkdir_p!(origin)
    git(origin, ["init", "-q", "-b", "main"])
    commit = fn name, date -> git(origin, ["commit", "-q", "--allow-empty", "-m", name], date) end

    commit.("on main", "2026-02-15T12:00:00Z")
    wanted = git(origin, ["rev-parse", "HEAD"])
    git(origin, ["switch", "-q", "-c", "feature"])
    commit.("on a branch", "2026-03-01T12:00:00Z")
    git(origin, ["switch", "-q", "main"])
    git(origin, ["merge", "-q", "--no-ff", "-m", "merge", "feature"], "2026-04-01T12:00:00Z")

    tree = Path.join(root, "clone")
    assert :ok = Collector.clone("file://" <> origin, "2026-03-20", tree, root)
    assert git(tree, ["rev-parse", "HEAD"]) == wanted
  end

  # `unshare -n` needs root on most hosts; where it cannot run, no script does.
  @sandbox match?({_, 0}, System.cmd("unshare", ["-n", "true"], stderr_to_stdout: true))

  @tag skip: not @sandbox
  test "a script that reads the tree gets the whole tree", %{root: root} do
    tree = Path.join(root, "tree")
    File.mkdir_p!(tree)
    File.write!(Path.join(tree, "a.yml"), "a\n")
    File.write!(Path.join(tree, "helper.sh"), "h\n")

    # Each script exits 0 when it can see the file that has no finding.
    for {name, code} <- [{"fix-workflow-tmp.sh", 0}, {"other.sh", 1}] do
      path = Path.join(root, name)
      File.write!(path, "test -f \"$1/helper.sh\"\n")
      assert Collector.fix(path, tree, "none", ["a.yml"], root, []) == code
    end
  end

  test "a row is historical only when its own commit was there at an earlier snapshot" do
    row = fn at, snapshots -> %{"committed_at" => at, "snapshots" => snapshots} end

    assert Evaluate.historical?(row.("2026-03-01T10:00:00Z", ["2026-03-20", "2026-12-25"]))
    # Today's observation, merged with an earlier one of the same file.
    refute Evaluate.historical?(row.("2026-12-24T10:00:00Z", ["2026-09-30", "2026-12-25"]))
    refute Evaluate.historical?(row.("2026-03-01T10:00:00Z", ["2026-12-25"]))
  end

  test "a row that routes to another recipe now is refused", %{root: root} do
    row = %{
      "id" => "x",
      "repo" => "r",
      "recipe_id" => "recipe-that-was",
      "recipe_confidence" => 0.9,
      "category" => "PathTraversal",
      "description" => "Hardcoded /tmp/ path without mktemp in a.sh",
      "severity" => "Medium",
      "file" => "a.sh",
      "strategy_without" => "report_only"
    }

    # Routing writes a pattern registry, so it gets a store of its own.
    store = Path.join(root, "store")
    File.mkdir_p!(Path.join(store, "patterns"))
    File.cp_r!("data/verisim/recipes", Path.join(store, "recipes"))
    before = Application.fetch_env(:hypatia, :verisimdb_data_path)
    Application.put_env(:hypatia, :verisimdb_data_path, store)

    on_exit(fn ->
      case before do
        {:ok, path} -> Application.put_env(:hypatia, :verisimdb_data_path, path)
        :error -> Application.delete_env(:hypatia, :verisimdb_data_path)
      end
    end)

    head = Hypatia.Neural.FixOutcome.init()

    assert_raise ArgumentError, ~r/was collected with "recipe-that-was"/, fn ->
      Evaluate.judge_all([row], head, store)
    end
  end
end
