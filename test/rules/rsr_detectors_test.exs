# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.Rules.RsrDetectorsTest do
  # The frozen-history scope reads HYPATIA_SCOPE_EXCLUDES.
  use ExUnit.Case, async: false

  alias Hypatia.Rules.RsrDetectors, as: D

  @spdx "# SPDX-License-Identifier: MPL-2.0\n"

  setup do
    dir = Path.join(System.tmp_dir!(), "rsr-detectors-#{System.unique_integer([:positive])}")
    File.mkdir_p!(dir)
    on_exit(fn -> File.rm_rf!(dir) end)
    {:ok, dir: dir}
  end

  defp put(dir, rel, body) do
    path = Path.join(dir, rel)
    File.mkdir_p!(Path.dirname(path))
    File.write!(path, body)
  end

  defp paths(id, dir), do: D.findings(id, dir) |> Enum.map(&elem(&1, 0)) |> Enum.sort()

  describe "4.1.1 spdx-headers" do
    test "a source file with no header fails; one with it passes", %{dir: dir} do
      put(dir, "ok.sh", "#!/bin/sh\n" <> @spdx <> "echo hi\n")
      put(dir, "bad.sh", "#!/bin/sh\necho hi\n")
      put(dir, "notes.adoc", "= Not source\n")
      assert paths("4.1.1", dir) == ["bad.sh"]
      assert D.verdict("4.1.1", dir) == :fail
    end

    test "a quoted tag in code is not a header", %{dir: dir} do
      put(dir, "check.sh", "#!/bin/sh\ngrep -q \"SPDX-License-Identifier:\" \"$1\"\n")
      put(dir, "ok.sh", @spdx <> "grep -q \"SPDX-License-Identifier:\" \"$1\"\n")
      assert paths("4.1.1", dir) == ["check.sh"]
    end

    test "fixtures, generated output, vendored trees and frozen history are out of scope",
         %{dir: dir} do
      put(dir, "test/fixtures/no-spdx.sh", "echo\n")
      put(dir, "src/App.res.js", "x\n")
      put(dir, "lib/js/out.js", "x\n")
      put(dir, "deps/thing/a.ex", "x\n")
      put(dir, "9-archive/old.sh", "echo\n")
      assert D.findings("4.1.1", dir) == []
    end

    test "a source file that is not UTF-8 is judged on its bytes", %{dir: dir} do
      put(dir, "latin1.sh", "# caf\xE9\n" <> @spdx)
      put(dir, "latin1-bad.sh", "# caf\xE9\necho\n")
      assert paths("4.1.1", dir) == ["latin1-bad.sh"]
    end

    test "Coq/Verilog .v source is in the inventory", %{dir: dir} do
      put(dir, "theories/Smoke.v", "Theorem t : True. Proof. exact I. Qed.\n")
      assert paths("4.1.1", dir) == ["theories/Smoke.v"]
    end

    test "a header past line 10 does not count", %{dir: dir} do
      put(dir, "late.sh", String.duplicate("#\n", 10) <> @spdx)
      assert paths("4.1.1", dir) == ["late.sh"]
    end
  end

  describe "4.1.4 https-only" do
    test "a plaintext URL to a public host fails", %{dir: dir} do
      put(dir, "README.adoc", "See http://downloads.example-mirror.org/file.tar\n")

      assert [{"README.adoc", 1, "plaintext URL http://downloads.example-mirror.org/file.tar"}] =
               D.findings("4.1.4", dir)
    end

    test "identifiers, loopback, reserved and single-label names pass", %{dir: dir} do
      put(dir, "a.xml", ~s(<svg xmlns="http://www.w3.org/2000/svg">\n))
      put(dir, "b.sh", ~s(curl http://localhost:8080/x\ncurl http://127.0.0.1/\n))
      put(dir, "c.adoc", "http://data.example.net/+ and http://api.internal:9000\n")
      put(dir, "compose.yaml", "url: http://rust-api:8080/api/v1\n")
      put(dir, "d.json", ~s({"$schema": "http://json-schema.org/draft-07/schema#"}\n))
      put(dir, "e.sh", ~s(grep -E 'http://[^l]' f\nsed 's|http://www.w3.org|x|'\n))
      put(dir, "f.sh", "curl http://[::1]:4000/\n")
      assert D.findings("4.1.4", dir) == []
    end

    test "a namespace or archive URL does not hide a download beside it", %{dir: dir} do
      put(
        dir,
        "a.html",
        ~s(<html xmlns="http://www.w3.org/1999/xhtml"><a href="http://downloads.vendor.org/f.tar">x</a></html>\n)
      )

      put(
        dir,
        "b.adoc",
        "old http://web.archive.org/web/2020/http://gone.org/ new http://live.org/x\n"
      )

      assert paths("4.1.4", dir) == ["a.html", "b.adoc"]
    end

    test "credentials in the authority do not exempt the host", %{dir: dir} do
      put(dir, "a.sh", "curl http://user:password@downloads.vendor.org/file.tar\n")
      put(dir, "b.sh", "curl http://user:password@localhost:8080/x\n")
      assert paths("4.1.4", dir) == ["a.sh"]
    end

    test "a public IPv6 literal is not a single-label host", %{dir: dir} do
      put(dir, "a.sh", "curl http://[2001:4860:4860::8888]/file.tar\n")
      put(dir, "b.sh", "curl http://[::1]:4000/\n")
      assert paths("4.1.4", dir) == ["a.sh"]
    end

    test "licence texts and test trees are out of scope", %{dir: dir} do
      put(dir, "LICENSE", "http://mozilla.org/MPL/2.0/\n")
      put(dir, "LICENSES/MPL-2.0.txt", "http://mozilla.org/MPL/2.0/\n")
      put(dir, "tests/refuse.sh", "check http://evil.example-host.com refused\n")
      assert D.findings("4.1.4", dir) == []
    end

    test "an allow directive with a reason, on the line or above, leaves the line out",
         %{dir: dir} do
      put(dir, "doc.adoc", """
      # hypatia: allow content_patterns/http_in_docs -- this tests the redirect to HTTPS
      curl -I http://axel-protocol.org
      curl -I http://other-site.org # hypatia: allow rsr/4.1.4 -- redirect check
      """)

      assert D.findings("4.1.4", dir) == []
    end

    test "an allow directive without a reason, or for another rule, does not", %{dir: dir} do
      put(dir, "doc.adoc", """
      # hypatia: allow rsr/4.1.4
      curl http://one-site.org
      # hypatia: allow rsr/4.1.5 -- wrong criterion
      curl http://two-site.org
      """)

      assert D.findings("4.1.4", dir) |> Enum.map(&elem(&1, 1)) == [2, 4]
    end
  end

  describe "4.1.5 no-weak-hash" do
    test "calls fail; comments and messages that name the tool do not", %{dir: dir} do
      put(dir, "a.sh", @spdx <> "h=$(printf x | sha1sum)\n")
      put(dir, "b.ex", @spdx <> ":crypto.hash(:md5, data)\n")
      put(dir, "c.sh", @spdx <> "# needs sha1sum or openssl\necho 'install md5sum' >&2\n")
      put(dir, "d.ex", @spdx <> ":crypto.hash(:sha256, data)\n")
      assert paths("4.1.5", dir) == ["a.sh", "b.ex"]
    end

    test "a print pipeline or substitution that computes a hash fails", %{dir: dir} do
      put(dir, "a.sh", @spdx <> "printf x | sha1sum\n")
      put(dir, "b.sh", @spdx <> "echo \"$(sha1sum secret)\"\n")
      put(dir, "c.sh", @spdx <> "echo sha1sum-is-weak\n")
      assert paths("4.1.5", dir) == ["a.sh", "b.sh"]
    end

    test "bare shasum is SHA-1 by default; a strong algorithm is not", %{dir: dir} do
      put(dir, "a.sh", @spdx <> "shasum artifact.tar\n")
      put(dir, "b.sh", @spdx <> "shasum -a 256 artifact.tar\n")
      assert paths("4.1.5", dir) == ["a.sh"]
    end

    test "SHA-512 truncated shasum algorithms are strong", %{dir: dir} do
      put(dir, "a.sh", @spdx <> "shasum -a 512224 artifact.tar\n")
      put(dir, "b.sh", @spdx <> "shasum -a 512256 artifact.tar\n")
      assert D.findings("4.1.5", dir) == []
    end

    test "a strong shasum algorithm after other options is not weak", %{dir: dir} do
      put(dir, "a.sh", @spdx <> "shasum --binary --algorithm 256 artifact.tar\n")
      put(dir, "b.sh", @spdx <> "shasum -b -a 512 artifact.tar\n")
      put(dir, "c.sh", @spdx <> "shasum --binary artifact.tar\n")
      put(dir, "d.sh", @spdx <> "shasum --algorithm 1 artifact.tar\n")
      assert paths("4.1.5", dir) == ["c.sh", "d.sh"]
    end

    test "a trailing comment naming a weak hash computes none", %{dir: dir} do
      put(dir, "a.sh", @spdx <> "sha256sum artifact.tar # replaces sha1sum\n")
      assert paths("4.1.5", dir) == []
    end

    test "slash comments are comments only in slash-comment languages", %{dir: dir} do
      put(
        dir,
        "a.js",
        @spdx <> ~s|const d = createHash("sha256"); // previously createHash("md5")\n|
      )

      put(dir, "b.js", @spdx <> ~s|;createHash("md5").update(data).digest("hex")\n|)
      put(dir, "c.sh", @spdx <> "sha256sum f //server/share\n")
      assert paths("4.1.5", dir) == ["b.js"]
    end

    test "a justified non-security use can be allowed", %{dir: dir} do
      put(dir, "uuid5.sh", """
      #{@spdx}# hypatia: allow rsr/4.1.5 -- UUIDv5 is defined over SHA-1 (RFC 9562); not a security use
      printf '%s' "$ns$name" | sha1sum
      """)

      assert D.findings("4.1.5", dir) == []
    end
  end

  describe "6.1.5 no-silent-skip" do
    test "a build recipe that turns a missing tool into success fails", %{dir: dir} do
      put(dir, "Justfile", """
      #{@spdx}
      sbom:
          @command -v syft >/dev/null && syft . || echo "syft not found"

      test:
          cargo test || echo "tests skipped"
      """)

      assert D.findings("6.1.5", dir) |> Enum.map(&elem(&1, 1)) == [4, 7]
    end

    test "diagnostic recipes may print a failure; a loud failure is not silent", %{dir: dir} do
      put(dir, "Justfile", """
      #{@spdx}
      doctor:
          @command -v just >/dev/null && echo ok || echo "[FAIL] just not found"

      help recipe="":
          just --show "{{recipe}}" 2>/dev/null || echo "Recipe not found"

      build:
          cargo build || { echo "build failed"; exit 1; }
      """)

      assert D.findings("6.1.5", dir) == []
    end

    test "comments and a fallback followed by a loud failure are not silent", %{dir: dir} do
      put(dir, "Justfile", """
      #{@spdx}
      build:
          # cargo test || echo "tests skipped"
          command -v syft || echo "syft not found"; exit 1

      check:
          command -v syft || echo "syft not found"
          exit 1
      """)

      assert D.findings("6.1.5", dir) == []
    end

    test "an exit named in a comment or a message is not a loud failure", %{dir: dir} do
      put(dir, "Justfile", """
      #{@spdx}
      build:
          command -v tool || echo "tool not found" # should use ; exit 1

      check:
          command -v tool || echo "tool not found; exit 1"
      """)

      assert D.findings("6.1.5", dir) |> Enum.map(&elem(&1, 1)) == [4, 7]
    end

    test "a silent skip named in a trailing comment is not a finding", %{dir: dir} do
      put(dir, "Justfile", """
      #{@spdx}
      build:
          cargo build # formerly cargo build || echo skipped
      """)

      assert D.findings("6.1.5", dir) == []
    end

    test "a fallback printed as text is not a silent skip", %{dir: dir} do
      put(dir, "Justfile", """
      #{@spdx}
      build:
          @echo "Running: cargo build || exit 0"
          cargo build

      check:
          @echo "$(cargo test || echo skipped)"
      """)

      assert D.findings("6.1.5", dir) |> Enum.map(&elem(&1, 1)) == [8]
    end

    test "exit 0 before a later exit 1 is still silent", %{dir: dir} do
      put(dir, "Justfile", """
      #{@spdx}
      build:
          command -v tool || exit 0; exit 1
      """)

      assert [{"Justfile", _, _}] = D.findings("6.1.5", dir)
    end

    test "a Mustfile check that passes when its tool is absent fails", %{dir: dir} do
      put(dir, "Mustfile", """
      checks:
        - name: version-floor
          run: "bash -c 'command -v just >/dev/null || exit 0; just --version'"
      """)

      assert [{"Mustfile", 3, _}] = D.findings("6.1.5", dir)
    end

    test "YAML quotes on a Mustfile run value do not hide the fallback", %{dir: dir} do
      put(dir, "Mustfile", """
      checks:
        - name: a
          run: "false || echo skipped"
        - name: b
          run: 'false || echo skipped'
      """)

      assert paths("6.1.5", dir) == ["Mustfile", "Mustfile"]
    end
  end

  describe "7.1.3 spdx-audit" do
    setup %{dir: dir} do
      put(dir, "LICENSES/MPL-2.0.txt", "text\n")
      put(dir, "LICENSES/CC-BY-SA-4.0.txt", "text\n")
      :ok
    end

    test "ids with a LICENSES/ text pass, whatever comment syntax carries them", %{dir: dir} do
      put(dir, "a.sh", "# SPDX-License-Identifier: MPL-2.0\n")
      put(dir, "b.v", "(* SPDX-License-Identifier: MPL-2.0 *)\n")
      put(dir, "c.adoc", "// SPDX-License-Identifier: CC-BY-SA-4.0\n")
      put(dir, "d.adoc", "*SPDX-License-Identifier: CC-BY-SA-4.0*\n")
      put(dir, "e.html", "<!-- SPDX-License-Identifier: MPL-2.0 -->\n")
      put(dir, "f.json", ~s({\n  "_spdx": "SPDX-License-Identifier: MPL-2.0 — the schema",\n}\n))
      put(dir, "g.agda", "{- SPDX-License-Identifier: MPL-2.0 -}\n")
      put(dir, "h.ex", "# SPDX-License-Identifier: (MPL-2.0 OR CC-BY-SA-4.0)\n")
      assert D.findings("7.1.3", dir) == []
    end

    test "a scrambled id or prose in the expression fails", %{dir: dir} do
      put(dir, "a.sh", "# SPDX-License-Identifier: CC-SA-BY-4.0\n")
      put(dir, "b.sh", "# SPDX-License-Identifier: GPL-3.0-or-later\n")
      put(dir, "c.sh", "# SPDX-License-Identifier: MPL-2.0 (code)\n")
      put(dir, "d.sh", "# SPDX-License-Identifier: MPL-2.0 AND\n")

      assert %{
               "a.sh" => "not an SPDX licence or exception id: CC-SA-BY-4.0",
               "b.sh" => "no LICENSES/ text for GPL-3.0-or-later",
               "c.sh" => "malformed SPDX expression \"MPL-2.0 (code)\": unexpected \"(\"",
               "d.sh" =>
                 "malformed SPDX expression \"MPL-2.0 AND\": an operator needs a licence after it"
             } = Map.new(D.findings("7.1.3", dir), fn {p, _, d} -> {p, d} end)

      assert paths("7.1.3", dir) == ["a.sh", "b.sh", "c.sh", "d.sh"]
    end

    test "WITH after a parenthesised compound is malformed", %{dir: dir} do
      put(dir, "LICENSES/LLVM-exception.txt", "text\n")

      put(
        dir,
        "a.sh",
        "# SPDX-License-Identifier: (MPL-2.0 OR CC-BY-SA-4.0) WITH LLVM-exception\n"
      )

      put(dir, "b.sh", "# SPDX-License-Identifier: MPL-2.0 WITH LLVM-exception\n")
      assert paths("7.1.3", dir) == ["a.sh"]
    end

    test "WITH takes an exception id, not a licence id", %{dir: dir} do
      put(dir, "LICENSES/MIT.txt", "text\n")
      put(dir, "LICENSES/Apache-2.0.txt", "text\n")
      put(dir, "LICENSES/LLVM-exception.txt", "text\n")
      put(dir, "a.sh", "# SPDX-License-Identifier: MIT WITH Apache-2.0\n")
      put(dir, "b.sh", "# SPDX-License-Identifier: LLVM-exception\n")
      put(dir, "c.sh", "# SPDX-License-Identifier: MPL-2.0 WITH LLVM-exception\n")
      assert paths("7.1.3", dir) == ["a.sh", "b.sh"]
    end

    test "a plus suffix keeps its own licence text", %{dir: dir} do
      put(dir, "LICENSES/GPL-3.0+.txt", "text\n")
      put(dir, "a.sh", "# SPDX-License-Identifier: GPL-3.0+\n")
      put(dir, "b.sh", "# SPDX-License-Identifier: MPL-2.0+\n")
      assert D.findings("7.1.3", dir) == []
    end

    test "a tracked symlink to an untracked licence text is not evidence", %{dir: dir} do
      put(dir, "a.sh", "# SPDX-License-Identifier: MPL-2.0\n")
      put(dir, "local-license.txt", "text\n")
      File.mkdir_p!(Path.join(dir, "LICENSES"))
      File.ln_s!("../local-license.txt", Path.join(dir, "LICENSES/MPL-2.0.txt"))
      {_, 0} = System.cmd("git", ["-C", dir, "init", "-q"])
      {_, 0} = System.cmd("git", ["-C", dir, "add", "a.sh", "LICENSES/MPL-2.0.txt"])
      assert paths("7.1.3", dir) == ["a.sh"]

      {_, 0} = System.cmd("git", ["-C", dir, "add", "local-license.txt"])
      assert D.findings("7.1.3", dir) == []
    end

    test "a directory wearing a licence name is not a licence text", %{dir: dir} do
      File.mkdir_p!(Path.join(dir, "LICENSES/Apache-2.0.txt"))
      put(dir, "a.sh", "# SPDX-License-Identifier: Apache-2.0\n")
      assert paths("7.1.3", dir) == ["a.sh"]
    end

    test "a tag quoted mid-line, and template placeholders, are not headers", %{dir: dir} do
      put(dir, "check.sh", ~s(grep -q "SPDX-License-Identifier:" "$f"\n))
      put(dir, "rows.jsonl", ~s({"note": "the header says SPDX-License-Identifier: CC-SA-"}\n))
      put(dir, "x.sh.tmpl", "# SPDX-License-Identifier: __LICENSE__\n")
      assert D.findings("7.1.3", dir) == []
    end
  end

  describe "8.1.2 pinned-deps" do
    test "a manifest with dependencies needs a lockfile here or above", %{dir: dir} do
      put(dir, "package.json", ~s({"dependencies": {"a": "1"}}))
      put(dir, "bun.lock", "{}")
      put(dir, "pkg/sub/package.json", ~s({"devDependencies": {"b": "2"}}))
      put(dir, "tool/Cargo.toml", "[package]\nname = \"t\"\n\n[dependencies]\nserde = \"1\"\n")
      put(dir, "empty/package.json", ~s({"name": "x"}))
      assert paths("8.1.2", dir) == ["tool/Cargo.toml"]
    end

    test "target-specific Cargo tables and Mix keyword deps declare dependencies",
         %{dir: dir} do
      put(dir, "a/Cargo.toml", "[target.x86_64-unknown-linux-gnu.dependencies]\nlibc = \"0.2\"\n")
      put(dir, "b/Cargo.toml", "[target.'cfg(unix)'.dependencies.libc]\nversion = \"0.2\"\n")

      put(
        dir,
        "c/mix.exs",
        "defmodule C.MixProject do\n  defp deps, do: [{:jason, \"~> 1.4\"}]\nend\n"
      )

      put(
        dir,
        "d/mix.exs",
        "defmodule D.MixProject do\n  defp deps do\n    [\n      # pinned below\n" <>
          "      {:jason, \"~> 1.4\"}\n    ]\n  end\nend\n"
      )

      put(dir, "e/mix.exs", "defmodule E.MixProject do\n  defp deps, do: []\nend\n")
      assert paths("8.1.2", dir) == ["a/Cargo.toml", "b/Cargo.toml", "c/mix.exs", "d/mix.exs"]
    end

    test "trailing TOML comments and JSONC comments do not hide dependencies", %{dir: dir} do
      put(dir, "a/Cargo.toml", "[dependencies] # Runtime dependencies\nserde = \"1\"\n")

      put(
        dir,
        "b/deno.jsonc",
        "{\"imports\": {\n  // dependencies\n  \"std/\": \"https://deno.land/std@0.200.0/\"\n}}\n"
      )

      assert paths("8.1.2", dir) == ["a/Cargo.toml", "b/deno.jsonc"]
    end

    test "a public Mix deps function declares dependencies", %{dir: dir} do
      put(
        dir,
        "mix.exs",
        "defmodule F.MixProject do\n  def deps, do: [{:jason, \"~> 1.4\"}]\nend\n"
      )

      assert paths("8.1.2", dir) == ["mix.exs"]
    end

    test "an unlocked Julia project is a finding, not a crash", %{dir: dir} do
      put(dir, "Project.toml", "[deps]\nJSON = \"00000000-0000-8000-8000-000000000000\"\n")
      assert [{"Project.toml", 1, detail}] = D.findings("8.1.2", dir)
      assert detail =~ "Manifest.toml / Manifest-v<version>.toml"
    end

    test "quoted Cargo keys and commented TOML headers declare dependencies", %{dir: dir} do
      put(dir, "a/Cargo.toml", "[dependencies]\n\"serde\" = \"1\"\n")
      put(dir, "b/Project.toml", "[deps] # external dependencies\nJSON = \"0\"\n")
      put(dir, "c/gleam.toml", "[dependencies] # runtime\ngleam_stdlib = \"0.34\"\n")
      assert paths("8.1.2", dir) == ["a/Cargo.toml", "b/Project.toml", "c/gleam.toml"]
    end

    test "inline Mix deps and an independent Cargo workspace declare dependencies",
         %{dir: dir} do
      put(
        dir,
        "mix.exs",
        "defmodule G.MixProject do\n  def project, do: [deps: [{:jason, \"~> 1.4\"}]]\nend\n"
      )

      put(dir, "Cargo.lock", "# root lockfile\n")

      put(
        dir,
        "tools/Cargo.toml",
        "[workspace]\n\n[package]\nname = \"t\"\n\n[dependencies]\nserde = \"1\"\n"
      )

      put(
        dir,
        "member/Cargo.toml",
        "[package]\nname = \"m\"\n\n[dependencies]\nserde = \"1\"\n"
      )

      assert paths("8.1.2", dir) == ["mix.exs", "tools/Cargo.toml"]
    end

    test "comment lines before the Mix dependency list do not hide it", %{dir: dir} do
      put(
        dir,
        "mix.exs",
        "defmodule H.MixProject do\n  defp deps do\n    # one\n    # two\n" <>
          "    # three\n    # four\n    [{:jason, \"~> 1.4\"}]\n  end\nend\n"
      )

      assert paths("8.1.2", dir) == ["mix.exs"]
    end

    test "an ancestor mix.lock governs only umbrella children", %{dir: dir} do
      put(dir, "mix.lock", "%{}\n")

      put(
        dir,
        "mix.exs",
        "defmodule Root.MixProject do\n  def project, do: [apps_path: \"apps\"]\nend\n"
      )

      put(
        dir,
        "apps/child/mix.exs",
        "defmodule Child.MixProject do\n  defp deps, do: [{:jason, \"~> 1.4\"}]\nend\n"
      )

      put(
        dir,
        "tools/mix.exs",
        "defmodule Tools.MixProject do\n  defp deps, do: [{:jason, \"~> 1.4\"}]\nend\n"
      )

      assert paths("8.1.2", dir) == ["tools/mix.exs"]
    end

    test "a deps example in a comment declares nothing in a parseable mix.exs", %{dir: dir} do
      put(
        dir,
        "mix.exs",
        "defmodule I.MixProject do\n  # Example: deps: [{:jason, \"~> 1.4\"}]\n" <>
          "  defp deps, do: []\nend\n"
      )

      assert paths("8.1.2", dir) == []
    end

    test "concatenated and path-only Mix dependencies", %{dir: dir} do
      put(
        dir,
        "a/mix.exs",
        "defmodule J.MixProject do\n  defp deps, do: [{:jason, \"~> 1.4\"}] ++ []\nend\n"
      )

      put(
        dir,
        "b/mix.exs",
        "defmodule K.MixProject do\n  defp deps, do: [{:local_child, path: \"local\"}]\nend\n"
      )

      assert paths("8.1.2", dir) == ["a/mix.exs"]
    end

    test "a configured Mix lockfile name is the lockfile", %{dir: dir} do
      put(
        dir,
        "mix.exs",
        "defmodule L.MixProject do\n" <>
          "  def project, do: [lockfile: \"deps.lock\", deps: [{:jason, \"~> 1.4\"}]]\nend\n"
      )

      put(dir, "mix.lock", "%{}\n")
      assert paths("8.1.2", dir) == ["mix.exs"]
      put(dir, "deps.lock", "%{}\n")
      assert paths("8.1.2", dir) == []
    end

    test "conditional Mix deps and a parent-relative lockfile", %{dir: dir} do
      put(
        dir,
        "a/mix.exs",
        "defmodule M.MixProject do\n" <>
          "  defp deps, do: if(Mix.env() == :dev, do: [{:jason, \"~> 1.4\"}], else: [])\nend\n"
      )

      put(dir, "deps.lock", "%{}\n")

      put(
        dir,
        "tools/mix.exs",
        "defmodule N.MixProject do\n" <>
          "  def project, do: [lockfile: \"../deps.lock\", deps: [{:jason, \"~> 1.4\"}]]\nend\n"
      )

      assert paths("8.1.2", dir) == ["a/mix.exs"]
    end

    test "umbrella membership follows the configured apps_path", %{dir: dir} do
      put(dir, "mix.lock", "%{}\n")

      put(
        dir,
        "mix.exs",
        "defmodule Root.MixProject do\n" <>
          "  def project, do: [apps_path: \"components\"]\nend\n"
      )

      put(
        dir,
        "components/child/mix.exs",
        "defmodule Child.MixProject do\n  defp deps, do: [{:jason, \"~> 1.4\"}]\nend\n"
      )

      put(
        dir,
        "apps/other/mix.exs",
        "defmodule Other.MixProject do\n  defp deps, do: [{:jason, \"~> 1.4\"}]\nend\n"
      )

      assert paths("8.1.2", dir) == ["apps/other/mix.exs"]
    end

    test "literal module attributes referenced by Mix deps resolve", %{dir: dir} do
      put(
        dir,
        "mix.exs",
        "defmodule O.MixProject do\n  @deps [{:jason, \"~> 1.4\"}]\n" <>
          "  def project, do: [deps: @deps]\nend\n"
      )

      assert paths("8.1.2", dir) == ["mix.exs"]
    end

    test "local bindings and Deno scoped mappings declare dependencies", %{dir: dir} do
      put(
        dir,
        "a/mix.exs",
        "defmodule P.MixProject do\n  defp deps do\n" <>
          "    base = [{:jason, \"~> 1.4\"}]\n    base\n  end\nend\n"
      )

      put(
        dir,
        "b/deno.json",
        ~s({"scopes": {"./": {"@std/assert": "jsr:@std/assert@^1.0.0"}}}\n)
      )

      put(dir, "c/deno.json", ~s({"scopes": {"./": {}}}\n))
      assert paths("8.1.2", dir) == ["a/mix.exs", "b/deno.json"]
    end

    test "attribute-based Mix requirements declare dependencies", %{dir: dir} do
      put(
        dir,
        "mix.exs",
        "defmodule P.MixProject do\n  @jason_version \"~> 1.4\"\n" <>
          "  defp deps, do: [{:jason, @jason_version}]\nend\n"
      )

      assert paths("8.1.2", dir) == ["mix.exs"]
    end

    test "Julia version-specific manifest counts as the lockfile", %{dir: dir} do
      put(dir, "Project.toml", "[deps]\nJSON = \"00000000-0000-8000-8000-000000000000\"\n")
      put(dir, "Manifest-v1.11.toml", "# machine-generated\n")
      assert paths("8.1.2", dir) == []
    end

    test "a justified allow directive on the declaration exempts the manifest", %{dir: dir} do
      put(dir, "Cargo.toml", """
      # hypatia: allow rsr/8.1.2 -- generated manifest; lockfile lives in the parent workspace
      [dependencies]
      serde = "1"
      """)

      assert D.findings("8.1.2", dir) == []
    end
  end

  describe "6.1.4 workflow-hardened" do
    test "a workflow with no permissions block fails; a hardened one passes", %{dir: dir} do
      put(dir, ".github/workflows/ok.yml", """
      #{@spdx}name: ok
      on: [push]
      permissions:
        contents: read
      jobs:
        a:
          runs-on: ubuntu-latest
          timeout-minutes: 5
          steps:
            - run: echo hi
      """)

      assert D.findings("6.1.4", dir) == []

      put(dir, ".github/workflows/bad.yml", """
      #{@spdx}name: bad
      on: [push]
      jobs:
        a:
          runs-on: ubuntu-latest
          steps:
            - run: echo hi
      """)

      assert [{".github/workflows/bad.yml", _, "WH002" <> _} | _] = D.findings("6.1.4", dir)
    end

    test "rsr/6.1.4 suppression and inline allow are honoured", %{dir: dir} do
      put(dir, ".github/workflows/bad.yml", """
      #{@spdx}name: bad
      on: [push]
      jobs:
        a:
          runs-on: ubuntu-latest
          steps:
            - run: echo hi
      """)

      assert D.findings("6.1.4", dir) != []
      put(dir, ".hypatia-ignore", "rsr/6.1.4:.github/workflows/bad.yml\n")
      assert D.findings("6.1.4", dir) == []
    end

    test "workflow templates in subdirectories are not workflows", %{dir: dir} do
      put(dir, ".github/workflows/templates/example.yml", """
      #{@spdx}name: example
      on: [push]
      permissions: write-all
      jobs:
        a:
          runs-on: ubuntu-latest
          steps:
            - run: echo hi
      """)

      assert D.findings("6.1.4", dir) == []
    end

    test "an inline allow above the permissions declaration is honoured", %{dir: dir} do
      put(dir, ".github/workflows/bad.yml", """
      #{@spdx}name: bad
      on: [push]
      # hypatia: allow rsr/6.1.4 -- write-all is required by the release job
      permissions: write-all
      jobs:
        a:
          runs-on: ubuntu-latest
          timeout-minutes: 5
          steps:
            - run: echo hi
      """)

      assert D.findings("6.1.4", dir) == []
    end
  end

  test "frozen history follows HYPATIA_SCOPE_EXCLUDES", %{dir: dir} do
    put(dir, "attic/old.sh", "echo\n")
    put(dir, "9-archive/old.sh", "echo\n")
    assert paths("4.1.1", dir) == ["attic/old.sh"]

    System.put_env("HYPATIA_SCOPE_EXCLUDES", "attic/")
    on_exit(fn -> System.delete_env("HYPATIA_SCOPE_EXCLUDES") end)
    assert paths("4.1.1", dir) == ["9-archive/old.sh"]
  end
end
