# SPDX-License-Identifier: MPL-2.0

defmodule Hypatia.FrozenHistoryScopeTest do
  # Not async: HYPATIA_SCOPE_EXCLUDES is process-wide state.
  use ExUnit.Case, async: false

  import ExUnit.CaptureIO

  @env "HYPATIA_SCOPE_EXCLUDES"

  # One real fault per file, written both inside and outside the frozen tree.
  @faults %{
    "scripts/demo.sh" => {"eval_in_shell", "#!/bin/sh\neval \"$1\"\n"},
    "docs/guide.adoc" => {"http_in_docs", "= Guide\n\nSee http://mizar.org/system/\n"}
  }

  setup do
    previous = System.get_env(@env)
    System.delete_env(@env)

    repo = Path.join(System.tmp_dir!(), "frozen-#{System.unique_integer([:positive])}")

    for {file, {_type, body}} <- @faults, prefix <- ["", "9-archive/", "src/9-archive/"] do
      path = Path.join(repo, prefix <> file)
      File.mkdir_p!(Path.dirname(path))
      File.write!(path, body)
    end

    on_exit(fn ->
      File.rm_rf!(repo)
      if previous, do: System.put_env(@env, previous), else: System.delete_env(@env)
    end)

    %{repo: repo}
  end

  defp scan(repo) do
    {findings, stderr} =
      with_io(:stderr, fn -> Hypatia.CLI.collect_findings(repo, [:content_patterns]) end)

    {MapSet.new(findings, &{&1.type, Path.relative_to(&1.file, repo)}), stderr}
  end

  test "findings under 9-archive/ are left out, and the number is stated", %{repo: repo} do
    {found, stderr} = scan(repo)

    for {file, {type, _}} <- @faults do
      refute {type, "9-archive/" <> file} in found
    end

    assert stderr =~ "not reported: 2 finding(s) under 9-archive/"
  end

  test "the same findings outside the top-level 9-archive/ are still reported", %{repo: repo} do
    {found, _} = scan(repo)

    for {file, {type, _}} <- @faults do
      assert {type, file} in found
      assert {type, "src/9-archive/" <> file} in found
    end
  end

  test "an empty scope list grades everything, as the verdict grid input does", %{repo: repo} do
    System.put_env(@env, "")
    {found, stderr} = scan(repo)

    for {file, {type, _}} <- @faults do
      assert {type, "9-archive/" <> file} in found
    end

    refute stderr =~ "not reported"
  end

  test "secrets and the total language ban are reported even in frozen history" do
    for {module, type} <- [
          {"security_errors", "secret_detected"},
          {"secret_scanning_alerts", "SSA001"},
          {"cicd_rules", "banned_language_file"}
        ] do
      refute Hypatia.ScannerSuppression.frozen_history?("9-archive/x.py", module, type)
    end

    assert Hypatia.ScannerSuppression.frozen_history?(
             "./9-archive/x.sh",
             "content_patterns",
             "eval_in_shell"
           )
  end
end
