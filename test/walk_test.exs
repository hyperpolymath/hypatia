# SPDX-License-Identifier: MPL-2.0

defmodule Hypatia.WalkTest do
  use ExUnit.Case, async: true

  alias Hypatia.Walk

  @bad <<"bad", 0xE9, ".yml">>

  setup do
    root = Path.join(System.tmp_dir!(), "hypatia-walk-#{System.unique_integer([:positive])}")
    on_exit(fn -> System.cmd("rm", ["-rf", root]) end)

    for file <- ~w(a.yml b.yaml c.sh Justfile x.deed .hidden.yml
                   .github/workflows/ci.yml .github/workflows/r.yaml
                   scripts/s.sh deep/er/est/d.yml deep/.dot/e.yml) do
      path = Path.join(root, file)
      File.mkdir_p!(Path.dirname(path))
      File.write!(path, "x")
    end

    %{root: root}
  end

  # Every pattern shape the rules pass to `wildcard/2`.
  @patterns [
    "*.yml",
    ".github/workflows/*",
    ".github/workflows/*.yml",
    ".github/workflows/*.{yml,yaml}",
    "scripts/*.sh",
    "**/*",
    "**/*.yml",
    "**/Justfile",
    "nothing/*.yml",
    "a.yml"
  ]

  test "on ordinary names it finds what Path.wildcard finds", %{root: root} do
    for pattern <- @patterns, match_dot <- [false, true] do
      full = Path.join(root, pattern)

      assert Walk.wildcard(full, match_dot: match_dot) ==
               Enum.sort(Path.wildcard(full, match_dot: match_dot)),
             "#{pattern} match_dot: #{match_dot}"
    end
  end

  test "a name that is not UTF-8 is listed and matched", %{root: root} do
    dir = Path.join(root, ".github/workflows")
    File.write!(dir <> "/" <> @bad, "x")

    assert @bad in Walk.ls!(dir)
    assert Path.join(dir, @bad) in Walk.wildcard(Path.join(dir, "*.yml"))
    assert Path.join(dir, @bad) in Walk.wildcard(Path.join(root, "**/*"), match_dot: true)
  end

  test "printable/1 escapes only strings that are not UTF-8" do
    finding = %{file: <<"src/", @bad::binary>>, reason: "café —", evidence: [%{line: 1}]}

    assert %{file: "src/bad%E9.yml", reason: "café —", evidence: [%{line: 1}]} =
             Walk.printable(finding)
  end

  # A new File.ls or Path.wildcard in a module that reads a scanned repository
  # would skip files again without any test noticing.
  test "modules that read a scanned repository list through Hypatia.Walk" do
    # These two list Hypatia's own rule inputs, not a scanned repository.
    own_inputs = ~w(lib/rules/code_scanning_recipes.ex lib/rules/rule_loader.ex)

    scanned =
      (Path.wildcard("lib/rules/**/*.ex") -- own_inputs) ++
        ~w(lib/hypatia/cli.ex lib/hypatia/deed.ex lib/hypatia/ci_changed.ex
           lib/scorecard_ingestor.ex)

    offenders =
      for file <- scanned,
          {line, number} <- file |> File.read!() |> String.split("\n") |> Enum.with_index(1),
          line =~ ~r/\b(File\.ls!?|Path\.wildcard)\b/,
          not (line =~ ~r/^\s*#/),
          do: "#{file}:#{number}"

    assert offenders == []
  end
end
