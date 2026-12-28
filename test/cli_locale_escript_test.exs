# SPDX-License-Identifier: MPL-2.0

defmodule Hypatia.CLILocaleEscriptTest do
  @moduledoc """
  The built escript must write UTF-8, and read UTF-8 paths, whatever the
  caller's locale is. Under `LANG=C` the VM took stdout and file names as
  latin1: an em dash in a finding came out as `\\x{2014}`, which is not JSON,
  and a scan path with a non-ASCII character was "not a directory".

  This runs the built binary, not `Hypatia.CLI.main/1`: the locale is read
  when a VM starts, and `emu_args` exists only in the escript.
  """
  use ExUnit.Case, async: false

  @moduletag timeout: 300_000

  @c_locale [{"LANG", "C"}, {"LC_ALL", "C"}]
  # One path segment with a character below U+0100 and one above it: latin1
  # writes the first as a lone byte and the second as an escape.
  @dir_name "caf\u00e9-\u2014"

  setup_all do
    tmp = Path.join(System.tmp_dir!(), "hypatia-locale-#{System.unique_integer([:positive])}")
    # `rm`, not File.rm_rf!/1: when the test VM itself runs under a latin1
    # locale it cannot remove the names it created.
    on_exit(fn -> System.cmd("rm", ["-rf", tmp]) end)

    repo = Path.join(tmp, @dir_name)
    File.mkdir_p!(Path.join(repo, "src"))
    # A banned-language file gives a finding whose path holds @dir_name. No
    # SECURITY.md gives a finding whose reason names the directory.
    File.write!(Path.join([repo, "src", "main.py"]), "import os\n")

    # Built here, into the temporary directory, so that a stale ./hypatia is
    # never what gets tested.
    escript = Path.join(tmp, "hypatia")

    {log, status} =
      System.cmd("mix", ["escript.build"],
        env: [{"MIX_ENV", "dev"}, {"HYPATIA_ESCRIPT_PATH", escript}, {"LC_ALL", "C.UTF-8"}],
        stderr_to_stdout: true
      )

    assert status == 0, log
    %{escript: escript, repo: repo}
  end

  defp scan(%{escript: escript, repo: repo}, format) do
    {stdout, status} =
      System.cmd(
        escript,
        ["scan", repo, "--format", format, "--severity", "info", "--exit-zero"],
        env: @c_locale
      )

    assert status == 0
    assert String.valid?(stdout), "#{format} output is not UTF-8"
    stdout
  end

  test "json output parses and keeps non-ASCII text", context do
    findings = context |> scan("json") |> Jason.decode!()

    assert Enum.any?(findings, &String.contains?(&1["file"], @dir_name))
    assert Enum.any?(findings, &String.contains?(&1["reason"], @dir_name))
  end

  test "sarif output parses and keeps non-ASCII text", context do
    output = scan(context, "sarif")

    assert %{"runs" => [_ | _]} = Jason.decode!(output)
    assert String.contains?(output, @dir_name)
  end

  test "github annotations keep non-ASCII text", context do
    output = scan(context, "github")

    assert String.starts_with?(output, "::")
    assert String.contains?(output, @dir_name)
  end

  test "text output on stderr keeps non-ASCII text", %{escript: escript, repo: repo} do
    {output, 0} =
      System.cmd(escript, ["scan", repo, "--format", "text", "--exit-zero"],
        env: @c_locale,
        stderr_to_stdout: true
      )

    assert String.valid?(output)
    assert String.contains?(output, @dir_name)
  end
end
