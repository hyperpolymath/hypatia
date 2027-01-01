# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.RsrContentTest do
  use ExUnit.Case, async: true

  alias Hypatia.RsrContent
  alias Hypatia.Rules.{RsrConformance, RsrCriteria}

  @moduletag :tmp_dir
  @spdx "SPDX-License-Identifier: "
  @ssot "test/fixtures/a2ml/rsr-criteria-v2.a2ml"

  # A checkout holding `files`, all of them tracked.
  defp repo(tmp, files) do
    git(tmp, ["init", "-q"])

    for {path, text} <- files do
      full = Path.join(tmp, path)
      File.mkdir_p!(Path.dirname(full))
      File.write!(full, text)
    end

    git(tmp, ["add", "-A", "-f"])
    tmp
  end

  defp git(dir, args), do: {_, 0} = System.cmd("git", args, cd: dir, stderr_to_stdout: true)

  defp check(tmp, id, files, http_docs \\ []),
    do: tmp |> repo(files) |> RsrContent.assess(http_docs) |> Map.fetch!(id)

  test "a tree that is not the root of a checkout is unverified throughout", %{tmp_dir: tmp} do
    File.write!(Path.join(tmp, "a.sh"), "echo hi\n")

    for target <- [tmp, Path.join(tmp, "missing")] do
      result = RsrContent.assess(target, [])
      assert Enum.sort(Map.keys(result)) == Enum.sort(RsrContent.ids())
      assert Enum.all?(result, fn {_, {verdict, _}} -> verdict == :unverified end)
    end
  end

  test "an untracked file is not the repository's", %{tmp_dir: tmp} do
    repo(tmp, %{"a.sh" => "# #{@spdx}MPL-2.0\n"})
    File.write!(Path.join(tmp, "b.sh"), "echo hi\n")
    assert RsrContent.assess(tmp, [])["4.1.1"] == {:pass, []}
  end

  describe "4.1.1 SPDX headers" do
    test "passes when every source file has one, or a REUSE sidecar", %{tmp_dir: tmp} do
      assert check(tmp, "4.1.1", %{
               "a.sh" => "#!/bin/sh\n# #{@spdx}MPL-2.0\n",
               "b.rs" => "fn main() {}\n",
               "b.rs.license" => "#{@spdx}MPL-2.0\n",
               "vendor/c.rs" => "fn c() {}\n",
               "9-archive/d.sh" => "echo old\n",
               "test/fixtures/e.sh" => "echo fixture\n",
               "gen/f.res.js" => "var x;\n"
             }) == {:pass, []}
    end

    test "fails on a source file or a test without one, and names it", %{tmp_dir: tmp} do
      assert check(tmp, "4.1.1", %{
               "a.sh" => "# #{@spdx}MPL-2.0\n",
               "b.rs" => "fn main() {}\n",
               "test/c.exs" => "1\n"
             }) == {:fail, ["b.rs", "test/c.exs"]}
    end

    test "source in other languages is read, not passed over", %{tmp_dir: tmp} do
      assert check(tmp, "4.1.1", %{
               "main.c" => "int main(void) { return 0; }\n",
               "Main.java" => "class Main {}\n",
               "app.py" => "print('hi')\n",
               "ok.cpp" => "// #{@spdx}MPL-2.0\nint x;\n",
               "ok.go" => "// #{@spdx}MPL-2.0\npackage main\n"
             }) == {:fail, ["Main.java", "app.py", "main.c"]}
    end

    test "a header past line 20 is not a header", %{tmp_dir: tmp} do
      late = String.duplicate("#\n", 20) <> "# #{@spdx}MPL-2.0\n"
      assert {:fail, ["a.sh"]} = check(tmp, "4.1.1", %{"a.sh" => late})
    end

    test "REUSE.toml may cover a miss, so it is unverified", %{tmp_dir: tmp} do
      assert {:unverified, ["REUSE.toml is not read", "b.rs"]} =
               check(tmp, "4.1.1", %{"b.rs" => "fn main() {}\n", "REUSE.toml" => "version = 1\n"})
    end
  end

  describe "7.1.3 SPDX identifiers" do
    test "accepts expressions, shipped texts, placeholders and closing marks", %{tmp_dir: tmp} do
      assert check(tmp, "7.1.3", %{
               "a.rs" => "// #{@spdx}(MIT OR Apache-2.0) AND MPL-2.0+\n",
               "b.rs" => "// #{@spdx}Apache-2.0 WITH LLVM-exception\n",
               "c.ml" => "(* #{@spdx}MPL-2.0 *)\n",
               "d.md" => "<!-- #{@spdx}CC-BY-SA-4.0 -->\n",
               "e.adoc" => "// #{@spdx}PMPL-1.0-or-later\n",
               "f.adoc" => "**#{@spdx}CC-BY-SA-4.0**\n",
               "g.sh" => "# #{@spdx}{{LICENSE}}\n",
               "h.sh" => "# #{@spdx}__LICENSE__\n",
               "i.toml" => "# #{@spdx}MPL-2.0 // SPDX-FileCopyrightText: 2026\n",
               "LICENSES/PMPL-1.0-or-later.txt" => "text\n"
             }) == {:pass, []}
    end

    test "fails on an identifier that names no licence", %{tmp_dir: tmp} do
      assert check(tmp, "7.1.3", %{
               "a.sh" => "# #{@spdx}MPL-2.0-or-later\n",
               "b.sh" => "# #{@spdx}\n",
               "c.sh" => "# #{@spdx}MPL-2.0\n",
               "d.adoc" => "// #{@spdx}PMPL-1.0-or-later\n"
             }) ==
               {:fail, ["a.sh: MPL-2.0-or-later", "b.sh: (empty)", "d.adoc: PMPL-1.0-or-later"]}
    end

    test "a sidecar's identifier is judged, valid or not", %{tmp_dir: tmp} do
      assert check(tmp, "7.1.3", %{
               "main.rs" => "fn main() {}\n",
               "main.rs.license" => "#{@spdx}Not-A-License\n",
               "README.md" => "<!-- #{@spdx}MIT -->\n"
             }) == {:fail, ["main.rs.license: Not-A-License"]}
    end

    test "a valid sidecar alone is a header to check", %{tmp_dir: tmp} do
      assert check(tmp, "7.1.3", %{
               "main.c" => "int main(void) { return 0; }\n",
               "main.c.license" => "SPDX-FileCopyrightText: 2026\n#{@spdx}MPL-2.0\n"
             }) == {:pass, []}
    end

    test "text about SPDX is not a header, and no header is no evidence", %{tmp_dir: tmp} do
      assert {:unverified, ["no SPDX header to check"]} =
               check(tmp, "7.1.3", %{"a.adoc" => "Write `#{@spdx}anything` first.\n"})
    end
  end

  describe "4.1.4 HTTPS only" do
    test "passes over namespaces, loopback, reserved hosts and tests", %{tmp_dir: tmp} do
      assert check(tmp, "4.1.4", %{
               "a.js" => "const ns = 'http://www.w3.org/2000/svg', d = 'http://localhost:80';\n",
               "b.yml" =>
                 "u: http://db.internal/x\nv: http://api.example.com\n" <>
                   "w: http://127.0.0.1:8080/x\nx: http://192.168.1.1/x\n" <>
                   "y: http://[::1]/x\nz: http://[fd00::1]/x\n",
               "c.sh" => "grep -E 'http://[^l]' .\n",
               "tests/d.sh" => "curl http://plain.net/\n"
             }) == {:pass, []}
    end

    test "fails on a plaintext URL in code or configuration", %{tmp_dir: tmp} do
      assert check(tmp, "4.1.4", %{
               "a.sh" => "x=1\ncurl http://plain.net/\n",
               "b.yml" => "url: http://plain.net\n"
             }) == {:fail, ["a.sh:2", "b.yml:1"]}
    end

    test "fails on a plaintext URL with a public IP host", %{tmp_dir: tmp} do
      assert check(tmp, "4.1.4", %{
               "fetch.sh" => "curl http://93.184.216.34/artifact\n",
               "v6.sh" => "curl http://[2001:db8::1]/artifact\n",
               "named.sh" => "curl http://127.0.0.1.evil.example/\n"
             }) == {:fail, ["fetch.sh:1", "named.sh:1", "v6.sh:1"]}
    end

    test "a directive exempts the line, and only for its own type", %{tmp_dir: tmp} do
      ok = "# hypatia: allow rsr_content/http_url -- checks the redirect\n"
      other = "# hypatia: allow rsr_content/weak_hash -- wrong type\n"
      url = "curl http://plain.net/\n"

      assert check(tmp, "4.1.4", %{"a.sh" => ok <> url, "b.sh" => other <> url}) ==
               {:fail, ["b.sh:2"]}
    end

    test "takes the scanner's prose findings, and is unverified without them", %{tmp_dir: tmp} do
      files = %{"a.sh" => "true\n", "README.adoc" => "See the site.\n"}
      assert check(tmp, "4.1.4", files, ["README.adoc:3"]) == {:fail, ["README.adoc:3"]}
      assert {:unverified, _} = check(tmp, "4.1.4", files, :unavailable)
    end

    test "prose findings outside the tracked tree do not count", %{tmp_dir: tmp} do
      files = %{
        "main.sh" => "# #{@spdx}MPL-2.0\ntrue\n",
        "vendor/README.md" => "See http://plain.net/\n"
      }

      assert check(tmp, "4.1.4", files, ["scratch.md:1", "vendor/README.md:1"]) == {:pass, []}
    end
  end

  describe "4.1.5 weak hashes" do
    test "a use is a question, never a failure", %{tmp_dir: tmp} do
      uses = [
        {"a.sh", "sha1sum x\n"},
        {"b.sh", "openssl dgst -md5 x\n"},
        {"c.ex", ":crypto.hash(:sha, x)\n"},
        {"d.js", "createHash('sha1')\n"},
        {"e.rs", "Md5::digest(x)\n"},
        {"f.sh", "shasum x\n"},
        {"g.ex", ":erlang.md5(x)\n"},
        {"h.sh", "h=$(cat x | shasum | cut -c1-40)\n"},
        {"i.sh", "h=$(cat x | shasum)\n"},
        {"j.sh", "cat x | shasum -a 1\n"}
      ]

      assert check(tmp, "4.1.5", Map.new(uses)) ==
               {:unverified, Enum.map(uses, fn {path, _} -> path <> ":1" end)}
    end

    test "passes on strong hashes, names, comments and explained uses", %{tmp_dir: tmp} do
      assert check(tmp, "4.1.5", %{
               "a.sh" => "sha256sum x\nshasum -a 256 x\n# md5sum is banned\n",
               "e.sh" => "if command -v shasum >/dev/null; then shasum -a 256 x; fi\n",
               "f.sh" => "die \"needs sha256sum, shasum or openssl\"\n",
               "b.sh" => "commit=sha1-abc\n",
               "c.ex" => ":crypto.hash(:sha256, x)\n",
               "d.sh" => "# hypatia: allow rsr_content/weak_hash -- groups files\nsha1sum x\n"
             }) == {:pass, []}
    end
  end

  describe "6.1.5 silent skips" do
    test "fails in recipes and workflows, not in other files", %{tmp_dir: tmp} do
      line = "    cargo test || echo \"SKIP: no cargo\"\n"

      assert check(tmp, "6.1.5", %{
               "Justfile" => "test:\n" <> line,
               "build/just/a.just" => "b:\n    x || { echo 'skipping'; }\n",
               ".github/workflows/ci.yml" => "      run: |\n" <> line,
               "docs/a.adoc" => line,
               "README.adoc" => line
             }) == {:fail, [".github/workflows/ci.yml:2", "Justfile:2", "build/just/a.just:2"]}
    end

    test "judges the whole handler, not only the echo line", %{tmp_dir: tmp} do
      assert check(tmp, "6.1.5", %{
               ".github/workflows/ci.yml" => """
               jobs:
                 a:
                   steps:
                     - run: |
                         cargo test || { echo "cannot skip tests"
                           exit 1
                         }
                         lint || {
                           echo "cannot skip lint"
                           false
                         }
               """
             }) == {:pass, []}
    end

    test "fails when a multiline handler closes without failing", %{tmp_dir: tmp} do
      assert check(tmp, "6.1.5", %{
               ".github/workflows/ci.yml" => """
               jobs:
                 a:
                   steps:
                     - run: |
                         cargo test || { echo "skipping tests"
                         }
                         lint || {
                           echo "skipping lint"
                         }
               """
             }) == {:fail, [".github/workflows/ci.yml:5", ".github/workflows/ci.yml:8"]}
    end

    test "an unclosed handler is unverified, not a failure", %{tmp_dir: tmp} do
      assert {:unverified, [".github/workflows/ci.yml:2"]} =
               check(tmp, "6.1.5", %{
                 ".github/workflows/ci.yml" =>
                   "      run: |\n        cargo test || { echo \"skipping tests\"\n"
               })
    end

    test "passes when the branch still fails, or only reports", %{tmp_dir: tmp} do
      assert check(tmp, "6.1.5", %{
               "Justfile" => """
               test:
                   cargo test || { echo "cannot skip"; exit 1; }
                   # x || echo skip
                   lint || echo "lint found problems"
               """
             }) == {:pass, []}
    end
  end

  describe "8.1.2 locked dependencies" do
    @cargo "[package]\nname = \"a\"\n[dependencies]\nserde = \"1\"\n"

    test "a lock beside or above the manifest counts", %{tmp_dir: tmp} do
      assert check(tmp, "8.1.2", %{
               "Cargo.toml" => "[workspace]\n",
               "Cargo.lock" => "",
               "crates/a/Cargo.toml" => @cargo,
               "web/package.json" => ~s({"dependencies":{"x":"1"}}),
               "web/bun.lock" => "",
               "none/package.json" => ~s({"name":"n","dependencies":{}}),
               "tests/b/Cargo.toml" => @cargo
             }) == {:pass, []}
    end

    test "a lock below or in a sibling directory does not", %{tmp_dir: tmp} do
      assert check(tmp, "8.1.2", %{
               "Cargo.toml" => @cargo,
               "sub/Cargo.lock" => "",
               "a/mix.exs" => "defp deps, do: [{:jason, \"~> 1.4\"}]\n",
               "b/mix.lock" => ""
             }) == {:fail, ["Cargo.toml", "a/mix.exs"]}
    end

    test "an empty dependency table declares no dependencies", %{tmp_dir: tmp} do
      assert check(tmp, "8.1.2", %{
               "Cargo.toml" =>
                 "[package]\nname = \"a\"\n\n[dependencies]\n# none yet\n\n[dev-dependencies]\n",
               "gleam.toml" => "name = \"a\"\n\n[dependencies]\n\n[dev-dependencies]\n",
               "crates/b/Cargo.toml" =>
                 "[package]\nname = \"b\"\n[target.'cfg(unix)'.dependencies]\n"
             }) == {:pass, []}
    end

    test "a dependency sub-table is an entry, empty table or not", %{tmp_dir: tmp} do
      assert check(tmp, "8.1.2", %{
               "Cargo.toml" => "[package]\nname = \"a\"\n[dependencies.serde]\nversion = \"1\"\n",
               "crates/b/Cargo.toml" =>
                 "[package]\nname = \"b\"\n[target.'cfg(unix)'.dependencies]\nserde = \"1\"\n"
             }) == {:fail, ["Cargo.toml", "crates/b/Cargo.toml"]}
    end

    test "a manifest it cannot judge is unverified, unless another one fails", %{tmp_dir: tmp} do
      assert {:unverified, ["not handled: Project.toml"]} =
               check(tmp, "8.1.2", %{"Project.toml" => "[deps]\n"})

      assert {:fail, ["Cargo.toml"]} = check(tmp, "8.1.2", %{"Cargo.toml" => @cargo})
    end
  end

  describe "in the scorecard" do
    defp verdicts(tmp) do
      {:ok, catalogue} = RsrCriteria.load(@ssot)
      {:ok, card} = RsrConformance.score(catalogue, tmp)
      Map.new(card.results, &{&1.id, {&1.verdict, &1.evidence}})
    end

    test "carries the content verdicts and what decided them", %{tmp_dir: tmp} do
      result = tmp |> repo(%{"a.sh" => "sha1sum x\n"}) |> verdicts()
      assert result["4.1.1"] == {:fail, ["a.sh"]}
      assert result["4.1.5"] == {:unverified, ["a.sh:1"]}
      assert result["8.1.2"] == {:pass, []}
      assert result["6.1.4"] == {:unverified, []}
    end

    test "6.1.4 fails on an injectable or permission-less workflow", %{tmp_dir: tmp} do
      result =
        tmp
        |> repo(%{
          ".github/workflows/a.yml" => """
          # #{@spdx}MPL-2.0
          on: issues
          permissions:
            contents: read
          jobs:
            a:
              runs-on: ubuntu-latest
              timeout-minutes: 5
              steps:
                - run: echo "${{ github.event.issue.title }}"
          """,
          ".github/workflows/b.yml" => """
          # #{@spdx}MPL-2.0
          on: push
          jobs:
            b:
              runs-on: ubuntu-latest
              timeout-minutes: 5
              steps:
                - run: "true"
          """
        })
        |> verdicts()

      assert {:fail, evidence} = result["6.1.4"]
      assert Enum.any?(evidence, &(&1 =~ "a.yml" and &1 =~ "WH001"))
      assert Enum.any?(evidence, &(&1 =~ "b.yml"))
    end

    test "6.1.4 passes on a hardened workflow", %{tmp_dir: tmp} do
      result =
        tmp
        |> repo(%{
          ".github/workflows/a.yml" => """
          # #{@spdx}MPL-2.0
          name: a
          on: push
          permissions:
            contents: read
          jobs:
            a:
              runs-on: ubuntu-latest
              timeout-minutes: 5
              steps:
                - run: "true"
          """
        })
        |> verdicts()

      assert result["6.1.4"] == {:pass, []}
    end
  end
end
