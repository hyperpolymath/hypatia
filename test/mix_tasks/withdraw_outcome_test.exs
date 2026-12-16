# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

# E0-07: `mix hypatia.withdraw_outcome --id ID --reason REASON --by NAME`.
defmodule Mix.Tasks.Hypatia.WithdrawOutcomeTest do
  use ExUnit.Case, async: false

  alias Mix.Tasks.Hypatia.WithdrawOutcome

  @moduletag timeout: 120_000

  setup do
    old_shell = Mix.shell()

    root =
      System.tmp_dir!()
      |> Path.join("hypatia_withdraw_outcome_test_#{:erlang.unique_integer([:positive])}")

    File.mkdir_p!(Path.join(root, "outcomes"))

    row = %{
      "event_id" => "e0-07-task-row-1",
      "recipe_id" => "recipe-e0-07-task",
      "repo" => "repo-a",
      "outcome" => "success",
      "verification" => "verified"
    }

    File.write!(
      Path.join([root, "outcomes", "2026-01.jsonl"]),
      Jason.encode!(row) <> "\n"
    )

    Mix.shell(Mix.Shell.Process)

    on_exit(fn ->
      Mix.shell(old_shell)
      File.rm_rf!(root)
    end)

    %{root: root}
  end

  defp args(root, extra \\ []) do
    [
      "--id",
      "e0-07-task-row-1",
      "--reason",
      "duplicate",
      "--by",
      "Jonathan",
      "--data-root",
      root
    ] ++ extra
  end

  test "withdraws the row and says so; a second run is a logged no-op",
       %{root: root} do
    WithdrawOutcome.run(args(root))
    assert_received {:mix_shell, :info, [message]}
    assert message =~ "withdrawn: e0-07-task-row-1"

    withdrawals =
      root
      |> Path.join("withdrawals")
      |> File.ls!()
      |> Enum.flat_map(fn file ->
        [root, "withdrawals", file]
        |> Path.join()
        |> File.read!()
        |> String.split("\n", trim: true)
      end)

    assert [line] = withdrawals
    assert Jason.decode!(line)["grounds"] == ["duplicate"]
    assert Jason.decode!(line)["scope"] == "row"

    WithdrawOutcome.run(args(root))
    assert_received {:mix_shell, :info, [message]}
    assert message =~ "already withdrawn: e0-07-task-row-1"

    # Both attempts are in the audit log.
    assert {:ok, audit} = Hypatia.OutcomeTracker.withdrawal_audit(root)
    assert Enum.map(audit, & &1.classification) == [:withdrawn, :already_withdrawn]
  end

  test "a reason outside the closed set exits 1 and writes nothing", %{root: root} do
    assert catch_exit(
             WithdrawOutcome.run([
               "--id",
               "e0-07-task-row-1",
               "--reason",
               "other",
               "--by",
               "Jonathan",
               "--data-root",
               root
             ])
           ) == {:shutdown, 1}

    assert_received {:mix_shell, :error, [message]}
    assert message =~ "not withdrawn"
    refute File.exists?(Path.join(root, "withdrawals"))
  end

  test "missing options exit 1 and name the usage", %{root: root} do
    assert catch_exit(WithdrawOutcome.run(["--data-root", root])) == {:shutdown, 1}
    assert_received {:mix_shell, :error, [message]}
    assert message =~ "mix hypatia.withdraw_outcome --id ID --reason REASON --by NAME"
  end
end
