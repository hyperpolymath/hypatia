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

  @all_rules "root_hygiene,honest_completion,workflow_audit,workflow_hardening,code_safety," <>
               "cicd_rules,structural_drift,supply_chain,dogfooding,audit_prevention"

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
    # Names that are not UTF-8 (a lone 0xE9 byte): a source file, a file at the
    # root, a directory and a workflow. Workflows are listed by a different
    # path from sources.
    raw = Path.join(tmp, "raw")
    bad = <<"bad", 0xE9>>

    workflow =
      "on: push\njobs:\n  a:\n    runs-on: ubuntu-latest\n    steps:\n      - uses: a/b@v1\n"

    for {path, body} <- [
          {["src", bad <> ".py"], "import os\n"},
          {[bad <> ".sh"], "echo x\n"},
          {[bad, "main.py"], "import os\n"},
          {[".github", "workflows", bad <> ".yml"], workflow}
        ] do
      # Not Path.join/1: the names must reach the disk as these bytes.
      full = Enum.join([raw | path], "/")
      File.mkdir_p!(Path.dirname(full))
      File.write!(full, body)
    end

    %{escript: escript, repo: repo, raw: raw, tmp: tmp}
  end

  defp run(%{escript: escript}, args, locale) do
    System.cmd(escript, args, env: locale)
  end

  for {name, locale} <- [c: @c_locale, utf8: [{"LC_ALL", "C.UTF-8"}]] do
    test "file names that are not UTF-8 are reported in every format (#{name})",
         %{raw: raw} = context do
      for format <- ~w(json sarif github) do
        args = ["scan", raw, "--format", format, "--severity", "info", "--exit-zero"]
        {stdout, status} = run(context, args ++ ["--rules", @all_rules], unquote(locale))

        assert status == 0
        assert String.valid?(stdout)

        for file <- ["bad%E9.py", ".github/workflows/bad%E9.yml"] do
          assert String.contains?(stdout, file), "#{format} does not report #{file}"
        end

        refute String.contains?(stdout, "Non-unicode filename")
        if format != "github", do: Jason.decode!(stdout)
      end

      for command <- [["scan", raw, "--format", "text"], ["report", raw]] do
        {output, 0} =
          System.cmd(context.escript, command ++ ["--exit-zero"],
            env: unquote(locale),
            stderr_to_stdout: true
          )

        assert String.valid?(output)
        assert String.contains?(output, "bad%E9.py")
      end
    end
  end

  test "a crash exits 2, not the 1 that means findings exist", %{tmp: tmp} = context do
    repo = Path.join(tmp, "crash")
    File.mkdir_p!(Path.join(repo, ".github/workflows"))
    # A workflow that is listed but cannot be read. The scan does not handle
    # this, which is what makes it a real crash; use another trigger if it does.
    File.ln_s!("missing", Path.join(repo, ".github/workflows/ci.yml"))

    {stdout, status} = run(context, ["scan", repo, "--exit-zero"], @c_locale)

    assert status == 2
    assert stdout == ""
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
