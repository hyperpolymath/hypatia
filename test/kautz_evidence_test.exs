# SPDX-License-Identifier: MPL-2.0
# The evidence file of the Kautz checker is written from a receipt. These controls
# show which receipts earn level 2 and which do not, through the real checker.

defmodule Hypatia.KautzEvidenceTest do
  use ExUnit.Case, async: true

  @tool Path.expand("../tools/kautz-level", __DIR__)
  @as_of ~U[2026-12-25 00:00:00Z]

  setup do
    dir = Path.join(System.tmp_dir!(), "kautz-#{System.unique_integer([:positive])}")
    File.mkdir_p!(Path.join(dir, "dispatch"))
    on_exit(fn -> File.rm_rf!(dir) end)
    %{dir: dir}
  end

  defp receipt(basis, pass) do
    %{
      "experiment" => "E5",
      "basis" => basis,
      "pass" => pass,
      "plan_rule_alone" => pass,
      "rules" => %{"R1_size" => true, "R2_precision" => pass},
      "arms" => %{"N" => %{"precision" => 0.9}, "S0" => %{"precision" => 0.1}},
      "held_out" => %{"rows" => 500}
    }
  end

  defp change(days_ago, overrides) do
    decision = %{"from" => "review", "to" => "report_only", "cause" => "fix_outcome_probability"}
    at = @as_of |> DateTime.add(-days_ago * 86_400) |> DateTime.to_iso8601()
    %{"timestamp" => at, "neural_decision" => Map.merge(decision, overrides)}
  end

  defp level(dir, receipt, changes) do
    File.write!(Path.join(dir, "receipt.json"), Jason.encode!(receipt))

    File.write!(
      Path.join(dir, "dispatch/dispatch-2026-12-24.jsonl"),
      Enum.map(changes, &[Jason.encode!(&1), "\n"])
    )

    evidence = Path.join(dir, "evidence.json")

    {out, 0} =
      System.cmd(
        "bash",
        [
          Path.join(@tool, "evidence_from_receipt.sh"),
          "--receipt",
          Path.join(dir, "receipt.json")
        ] ++
          ["--evidence", Path.join(@tool, "hypatia-evidence.json"), "--out", evidence] ++
          ["--as-of", "2026-12-25", "--dispatch-dir", Path.join(dir, "dispatch")],
        stderr_to_stdout: true
      )

    assert out == ""

    {checked, 0} =
      System.cmd("bash", [Path.join(@tool, "kautz_level_check.sh"), "--evidence", evidence])

    {Jason.decode!(checked)["level"], Jason.decode!(File.read!(evidence))}
  end

  defp weekly(overrides \\ %{}), do: Enum.map([1, 8, 15, 22], &change(&1, overrides))

  test "a pass on production outcomes with weekly changes earns level 2", %{dir: dir} do
    assert {"2", evidence} = level(dir, receipt("production", true), weekly())
    assert evidence["measured_receipt"] =~ "precision 0.9 with the network, 0.1 without, n=500"
  end

  test "so does a pass of the weekly live test, and nothing less than a pass", %{dir: dir} do
    assert {"2", _} = level(dir, receipt("live_weekly", true), weekly())
    assert {"K0-partial", _} = level(dir, receipt("live_weekly", false), weekly())
    assert {"K0-partial", _} = level(dir, receipt("live_weekly", true), Enum.drop(weekly(), 1))
  end

  test "a pass on sandbox outcomes is provisional and earns nothing", %{dir: dir} do
    assert {"K0-partial", evidence} = level(dir, receipt("sandbox_replay", true), weekly())
    assert evidence["measured_receipt"] == nil
    refute evidence["neural_output_changes_decisions"]
    assert evidence["provisional_k2"]["e5_pass"]
  end

  test "a failed replay earns nothing and names the rule", %{dir: dir} do
    assert {"K0-partial", evidence} = level(dir, receipt("production", false), weekly())
    assert evidence["provisional_k2"]["failed_rules"] == ["R2_precision"]
  end

  test "a week without a change by a network breaks it", %{dir: dir} do
    assert {"K0-partial", _} = level(dir, receipt("production", true), Enum.drop(weekly(), 1))
    assert {"K0-partial", _} = level(dir, receipt("production", true), [])
  end

  test "a change by a symbolic gate, or no change, is not a change by a network", %{dir: dir} do
    gate = weekly(%{"cause" => "outcome_maturity_gate"})
    untrained = weekly(%{"cause" => "no_outcome_trained_network"})
    same = weekly(%{"to" => "review"})

    for changes <- [gate, untrained, same],
        do: assert({"K0-partial", _} = level(dir, receipt("production", true), changes))
  end

  test "the fields it does not own are copied", %{dir: dir} do
    {_, evidence} = level(dir, receipt("sandbox_replay", false), [])
    base = @tool |> Path.join("hypatia-evidence.json") |> File.read!() |> Jason.decode!()
    owned = ["measured_receipt", "neural_output_changes_decisions", "provisional_k2"]
    assert Map.drop(evidence, owned) == Map.drop(base, owned)
  end

  test "the checker's own fixtures keep their levels" do
    for {name, level} <- [
          {"symbolic-only", "none"},
          {"neural-only", "1"},
          {"type2-measured", "2"},
          {"type3", "3"}
        ] do
      fixture = Path.join([@tool, "fixtures", name, "ev.json"])

      {out, 0} =
        System.cmd("bash", [Path.join(@tool, "kautz_level_check.sh"), "--evidence", fixture])

      assert Jason.decode!(out)["level"] == level
    end
  end
end
