# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.Rules.StructuralDriftTest do
  use ExUnit.Case, async: true

  alias Hypatia.Rules.StructuralDrift

  @tmp_dir System.tmp_dir!()

  setup do
    repo = Path.join(@tmp_dir, "drift_test_#{System.unique_integer([:positive])}")
    File.mkdir_p!(repo)

    on_exit(fn -> File.rm_rf!(repo) end)

    {:ok, repo: repo}
  end

  describe "sd001_legacy_scm/1" do
    test "detects STATE.scm in repo root", %{repo: repo} do
      File.write!(Path.join(repo, "STATE.scm"), "(state)")

      findings = StructuralDrift.sd001_legacy_scm(repo)
      assert length(findings) >= 1
      assert Enum.all?(findings, &(&1.rule == "SD001"))
      assert Enum.all?(findings, &(&1.severity == :critical))
    end

    test "detects META.scm in .machine_readable/", %{repo: repo} do
      dir = Path.join([repo, ".machine_readable"])
      File.mkdir_p!(dir)
      File.write!(Path.join(dir, "META.scm"), "(meta)")

      findings = StructuralDrift.sd001_legacy_scm(repo)
      assert length(findings) >= 1
    end

    test "detects STATE.scm in retired 6a2/ and directs migration to descriptiles/", %{
      repo: repo
    } do
      legacy_dir = Path.join([repo, ".machine_readable", "6a2"])
      File.mkdir_p!(legacy_dir)
      File.write!(Path.join(legacy_dir, "STATE.scm"), "(state)")

      [finding] = StructuralDrift.sd001_legacy_scm(repo)
      assert finding.file == ".machine_readable/6a2/STATE.scm"
      assert finding.reason =~ ".machine_readable/descriptiles/STATE.deed"
    end

    test "returns empty when no .scm files exist", %{repo: repo} do
      findings = StructuralDrift.sd001_legacy_scm(repo)
      assert findings == []
    end

    test "detects multiple legacy SCM files", %{repo: repo} do
      File.write!(Path.join(repo, "STATE.scm"), "(state)")
      File.write!(Path.join(repo, "ECOSYSTEM.scm"), "(eco)")
      File.write!(Path.join(repo, "AGENTIC.scm"), "(agentic)")

      findings = StructuralDrift.sd001_legacy_scm(repo)
      assert length(findings) >= 3
    end

    test "flags trigger_intensive on all findings", %{repo: repo} do
      File.write!(Path.join(repo, "STATE.scm"), "(state)")

      findings = StructuralDrift.sd001_legacy_scm(repo)
      assert Enum.all?(findings, & &1.trigger_intensive)
    end
  end

  describe "sd002_trustfile_hs/1" do
    test "detects Trustfile.hs", %{repo: repo} do
      File.write!(Path.join(repo, "Trustfile.hs"), "module Trustfile where")

      findings = StructuralDrift.sd002_trustfile_hs(repo)
      assert length(findings) >= 1
      assert hd(findings).rule == "SD002"
      assert hd(findings).severity == :high
    end

    test "returns empty when no Trustfile.hs exists", %{repo: repo} do
      findings = StructuralDrift.sd002_trustfile_hs(repo)
      assert findings == []
    end
  end

  describe "sd003_ai_djot/1" do
    test "detects AI.djot", %{repo: repo} do
      File.write!(Path.join(repo, "AI.djot"), "# AI Manifest")

      findings = StructuralDrift.sd003_ai_djot(repo)
      assert length(findings) >= 1
      assert hd(findings).rule == "SD003"
    end

    test "returns empty when no AI.djot exists", %{repo: repo} do
      findings = StructuralDrift.sd003_ai_djot(repo)
      assert findings == []
    end
  end

  describe "sd004_misplaced_a2ml/1" do
    test "flags a descriptile directly under .machine_readable/", %{repo: repo} do
      machine_dir = Path.join(repo, ".machine_readable")
      File.mkdir_p!(machine_dir)
      File.write!(Path.join(machine_dir, "STATE.a2ml"), "[metadata]\n")

      [finding] = StructuralDrift.sd004_misplaced_a2ml(repo)
      assert finding.file == ".machine_readable/STATE.a2ml"
      assert finding.target == ".machine_readable/descriptiles/STATE.deed"
    end

    test "flags a descriptile in retired 6a2/ and targets the descriptile deed", %{repo: repo} do
      legacy_dir = Path.join([repo, ".machine_readable", "6a2"])
      File.mkdir_p!(legacy_dir)
      File.write!(Path.join(legacy_dir, "STATE.a2ml"), "[metadata]\n")

      [finding] = StructuralDrift.sd004_misplaced_a2ml(repo)
      assert finding.file == ".machine_readable/6a2/STATE.a2ml"
      assert finding.target == ".machine_readable/descriptiles/STATE.deed"
      assert finding.reason =~ "Retired A2ML descriptile"
      # Layout drift must not read as a blocking security finding.
      assert finding.severity == :medium
      assert finding.advisory == true
      assert finding.reason =~ "not a security issue"
      assert finding.reason =~ "deed"
    end

    test "flags a descriptile in descriptiles/ too — no location is canonical for .a2ml", %{
      repo: repo
    } do
      canonical_dir = Path.join([repo, ".machine_readable", "descriptiles"])
      File.mkdir_p!(canonical_dir)
      File.write!(Path.join(canonical_dir, "STATE.a2ml"), "[metadata]\n")

      [finding] = StructuralDrift.sd004_misplaced_a2ml(repo)
      assert finding.file == ".machine_readable/descriptiles/STATE.a2ml"
      assert finding.target == ".machine_readable/descriptiles/STATE.deed"
      assert finding.action == :convert_and_delete
    end

    test "accepts a descriptile deed in descriptiles/", %{repo: repo} do
      canonical_dir = Path.join([repo, ".machine_readable", "descriptiles"])
      File.mkdir_p!(canonical_dir)
      File.write!(Path.join(canonical_dir, "STATE.deed"), "(descriptile-deed)\n")

      assert StructuralDrift.sd004_misplaced_a2ml(repo) == []
    end
  end

  describe "sd007_stale_references/1" do
    test "flags retired 6a2/ references and provides the canonical path", %{repo: repo} do
      File.write!(
        Path.join(repo, "README.md"),
        "See .machine_readable/6a2/STATE.a2ml for current state."
      )

      findings = StructuralDrift.sd007_stale_references(repo)
      assert Enum.all?(findings, &(&1.file == "README.md"))
      assert Enum.any?(findings, &(&1.reason =~ "retired A2ML descriptile"))
      assert Enum.any?(findings, &(&1.reason =~ ".machine_readable/descriptiles/"))
    end

    # The two lines that turned the governance baseline gate red on main
    # after #1272, verbatim in shape.
    test "a provenance note naming the retired file is not a stale reference", %{repo: repo} do
      File.write!(
        Path.join(repo, "0-AI-MANIFEST.deed"),
        ";; SPDX-License-Identifier: MPL-2.0\n" <>
          ";; replaces 0-AI-MANIFEST.a2ml, retired 2026-11-14 (docs/history/A2ML-REMOVED.adoc).\n" <>
          "(front-doors :machine \"x_chora.deed\" :human \"README.adoc\")\n"
      )

      File.mkdir_p!(Path.join(repo, ".claude"))

      File.write!(
        Path.join([repo, ".claude", "CLAUDE.md"]),
        "| `x_chora.deed` | `(status)` (was `STATE.a2ml`), `(meta)` (was `META.a2ml`) |\n" <>
          "The old ANCHOR.a2ml (retired) and CLADE.a2ml, removed in #1.\n" <>
          "Formerly AGENTIC.a2ml; superseded PLAYBOOK.a2ml.\n"
      )

      assert StructuralDrift.sd007_stale_references(repo) == []
    end

    test "a live reference still fires, with the line it is on", %{repo: repo} do
      File.write!(
        Path.join(repo, "README.adoc"),
        "= Repo\n\nState was moved (see below).\nRead STATE.a2ml for the current state.\n"
      )

      assert [finding] = StructuralDrift.sd007_stale_references(repo)
      assert finding.file == "README.adoc"
      assert finding.line == 4
      assert finding.reason =~ "retired A2ML descriptile"
    end

    test "a provenance mention does not hide a live one on the same line", %{repo: repo} do
      File.write!(
        Path.join(repo, "README.md"),
        "STATE.deed (was STATE.a2ml); edit META.a2ml for the ADRs.\n"
      )

      assert [%{line: 1}] = StructuralDrift.sd007_stale_references(repo)
    end

    test "a live mention after a provenance-only line is reported at its own line", %{
      repo: repo
    } do
      File.write!(
        Path.join(repo, "README.md"),
        "Status (was STATE.a2ml).\nSee 0-AI-MANIFEST.a2ml first.\n"
      )

      assert [%{line: 2, reason: reason}] = StructuralDrift.sd007_stale_references(repo)
      assert reason =~ "0-AI-MANIFEST.a2ml"
    end

    test "an inline allow directive covers its own line and the next", %{repo: repo} do
      File.write!(
        Path.join(repo, "README.md"),
        "<!-- hypatia: allow structural_drift/SD007 -- quoting the old path -->\n" <>
          "Read STATE.a2ml for the current state.\n" <>
          "See .machine_readable/6a2/ for more. <!-- hypatia: allow SD007 -->\n"
      )

      assert StructuralDrift.sd007_stale_references(repo) == []
    end

    test "a directive for another rule does not cover SD007", %{repo: repo} do
      File.write!(
        Path.join(repo, "README.md"),
        "Read STATE.a2ml. <!-- hypatia: allow structural_drift/SD001 -->\n"
      )

      assert [%{line: 1}] = StructuralDrift.sd007_stale_references(repo)
    end
  end

  describe "sd005_orphan_gitlinks/1" do
    test "returns empty when no gitlinks exist", %{repo: repo} do
      System.cmd("git", ["init"], cd: repo)
      System.cmd("git", ["config", "user.email", "test@test.com"], cd: repo)
      System.cmd("git", ["config", "user.name", "Test"], cd: repo)
      File.write!(Path.join(repo, "README.md"), "# test")
      System.cmd("git", ["add", "."], cd: repo)
      System.cmd("git", ["commit", "-m", "init"], cd: repo)

      findings = StructuralDrift.sd005_orphan_gitlinks(repo)
      assert findings == []
    end

    test "emits summary finding when orphan count exceeds threshold", %{repo: repo} do
      System.cmd("git", ["init"], cd: repo)
      System.cmd("git", ["config", "user.email", "test@test.com"], cd: repo)
      System.cmd("git", ["config", "user.name", "Test"], cd: repo)
      File.write!(Path.join(repo, "README.md"), "# test")
      System.cmd("git", ["add", "."], cd: repo)
      System.cmd("git", ["commit", "-m", "init"], cd: repo)

      # Inject 6 orphan gitlinks directly via git update-index (no .gitmodules)
      fake_sha = "deadbeefdeadbeefdeadbeefdeadbeef00000001"

      for i <- 1..6 do
        path = "vendor/dep_#{i}"
        File.mkdir_p!(Path.join(repo, path))

        System.cmd("git", ["update-index", "--add", "--cacheinfo", "160000,#{fake_sha},#{path}"],
          cd: repo
        )
      end

      findings = StructuralDrift.sd005_orphan_gitlinks(repo)
      summary = Enum.find(findings, &(&1[:count] == 6))
      assert summary != nil, "Expected a summary finding with count=6"
      assert summary.severity == :high
      assert summary.rule == "SD005"
      assert String.contains?(summary.reason, "actions/checkout")
      assert String.contains?(summary.reason, "startup_failure")
      # Also should have 6 per-link critical findings
      per_link = Enum.filter(findings, &(&1.file != ".git (index)"))
      assert length(per_link) == 6
      assert Enum.all?(per_link, &(&1.severity == :critical))
    end

    test "does not emit summary when orphan count is at or below threshold", %{repo: repo} do
      System.cmd("git", ["init"], cd: repo)
      System.cmd("git", ["config", "user.email", "test@test.com"], cd: repo)
      System.cmd("git", ["config", "user.name", "Test"], cd: repo)
      File.write!(Path.join(repo, "README.md"), "# test")
      System.cmd("git", ["add", "."], cd: repo)
      System.cmd("git", ["commit", "-m", "init"], cd: repo)

      # Inject exactly 5 orphan gitlinks (at threshold — no summary)
      fake_sha = "deadbeefdeadbeefdeadbeefdeadbeef00000002"

      for i <- 1..5 do
        path = "vendor/sub_#{i}"
        File.mkdir_p!(Path.join(repo, path))

        System.cmd("git", ["update-index", "--add", "--cacheinfo", "160000,#{fake_sha},#{path}"],
          cd: repo
        )
      end

      findings = StructuralDrift.sd005_orphan_gitlinks(repo)
      summary = Enum.find(findings, &(&1[:count] != nil))
      assert summary == nil, "Expected no summary finding for count <= threshold"
      assert length(findings) == 5
    end
  end

  describe "sd010_tracked_node_modules/1" do
    test "returns empty when no node_modules directory exists", %{repo: repo} do
      # Initialise a git repo so the git commands work
      System.cmd("git", ["init"], cd: repo)
      System.cmd("git", ["config", "user.email", "test@test.com"], cd: repo)
      System.cmd("git", ["config", "user.name", "Test"], cd: repo)
      File.write!(Path.join(repo, "README.md"), "# test")
      System.cmd("git", ["add", "."], cd: repo)
      System.cmd("git", ["commit", "-m", "init"], cd: repo)

      findings = StructuralDrift.sd010_tracked_node_modules(repo)
      assert findings == []
    end

    test "detects tracked node_modules directory", %{repo: repo} do
      System.cmd("git", ["init"], cd: repo)
      System.cmd("git", ["config", "user.email", "test@test.com"], cd: repo)
      System.cmd("git", ["config", "user.name", "Test"], cd: repo)

      nm_dir = Path.join(repo, "node_modules")
      File.mkdir_p!(nm_dir)
      File.write!(Path.join(nm_dir, "package.json"), "{}")
      System.cmd("git", ["add", "."], cd: repo)
      System.cmd("git", ["commit", "-m", "add nm"], cd: repo)

      findings = StructuralDrift.sd010_tracked_node_modules(repo)
      assert length(findings) >= 1
      assert hd(findings).rule == "SD010"
      assert hd(findings).severity == :high
    end
  end

  describe "sd011_missing_gitignore/1" do
    test "returns empty when directory and gitignore entry both exist", %{repo: repo} do
      File.mkdir_p!(Path.join(repo, "target"))
      File.write!(Path.join(repo, ".gitignore"), "target/\n")

      findings = StructuralDrift.sd011_missing_gitignore(repo)
      target_findings = Enum.filter(findings, &String.contains?(&1.reason, "target"))
      assert target_findings == []
    end

    test "detects directory present but missing from gitignore", %{repo: repo} do
      File.mkdir_p!(Path.join(repo, "target"))
      File.write!(Path.join(repo, ".gitignore"), "# empty\n")

      findings = StructuralDrift.sd011_missing_gitignore(repo)
      target_findings = Enum.filter(findings, &String.contains?(&1.reason, "target"))
      assert length(target_findings) == 1
      assert hd(target_findings).rule == "SD011"
      assert hd(target_findings).severity == :medium
    end

    test "returns empty when directory does not exist", %{repo: repo} do
      File.write!(Path.join(repo, ".gitignore"), "# empty\n")

      findings = StructuralDrift.sd011_missing_gitignore(repo)
      assert findings == []
    end
  end

  describe "sd013_path_specific_gitignore/1" do
    test "detects path-specific .zig-cache pattern", %{repo: repo} do
      File.write!(Path.join(repo, ".gitignore"), "src/ffi/.zig-cache/\n")

      findings = StructuralDrift.sd013_path_specific_gitignore(repo)
      assert length(findings) == 1
      assert hd(findings).rule == "SD013"
      assert hd(findings).severity == :low
      assert hd(findings).detail.recommended == ".zig-cache/"
      assert String.contains?(hd(findings).reason, "src/ffi/.zig-cache/")
    end

    test "detects path-specific node_modules pattern", %{repo: repo} do
      File.write!(Path.join(repo, ".gitignore"), "packages/web/node_modules/\n")

      findings = StructuralDrift.sd013_path_specific_gitignore(repo)
      assert length(findings) == 1
      assert hd(findings).detail.recommended == "node_modules/"
    end

    test "detects multiple path-specific patterns", %{repo: repo} do
      content = """
      src/.zig-cache/
      lib/app/_build/
      packages/web/node_modules/
      """

      File.write!(Path.join(repo, ".gitignore"), content)

      findings = StructuralDrift.sd013_path_specific_gitignore(repo)
      assert length(findings) == 3
    end

    test "ignores global patterns (no path prefix)", %{repo: repo} do
      content = """
      .zig-cache/
      zig-out/
      node_modules/
      _build/
      target/
      """

      File.write!(Path.join(repo, ".gitignore"), content)

      findings = StructuralDrift.sd013_path_specific_gitignore(repo)
      assert findings == []
    end

    test "ignores comments", %{repo: repo} do
      File.write!(Path.join(repo, ".gitignore"), "# src/.zig-cache/\n")

      findings = StructuralDrift.sd013_path_specific_gitignore(repo)
      assert findings == []
    end

    test "returns empty when no .gitignore exists", %{repo: repo} do
      findings = StructuralDrift.sd013_path_specific_gitignore(repo)
      assert findings == []
    end
  end

  describe "scan/1" do
    test "returns structured result with all expected keys", %{repo: repo} do
      System.cmd("git", ["init"], cd: repo)
      System.cmd("git", ["config", "user.email", "test@test.com"], cd: repo)
      System.cmd("git", ["config", "user.name", "Test"], cd: repo)
      File.write!(Path.join(repo, "README.md"), "# test")
      System.cmd("git", ["add", "."], cd: repo)
      System.cmd("git", ["commit", "-m", "init"], cd: repo)

      result = StructuralDrift.scan(repo)
      assert Map.has_key?(result, :findings)
      assert Map.has_key?(result, :total)
      assert Map.has_key?(result, :trigger_intensive)
      assert Map.has_key?(result, :dispatch)
    end
  end

  describe "sd022_stale_path_after_rename/1" do
    test "flags docs referencing src/<dir>/ where dir no longer exists", %{repo: repo} do
      # Real layout: only src/paint_core/ exists
      File.mkdir_p!(Path.join([repo, "src", "paint_core"]))
      # Doc still references old src/ephapax/
      File.write!(Path.join(repo, "EXPLAINME.adoc"), "See src/ephapax/lib.rs for the tile API.")
      System.cmd("git", ["init"], cd: repo)
      System.cmd("git", ["add", "."], cd: repo)

      System.cmd("git", ["commit", "-m", "init", "--no-gpg-sign"],
        cd: repo,
        env: [
          {"GIT_AUTHOR_NAME", "T"},
          {"GIT_AUTHOR_EMAIL", "t@t"},
          {"GIT_COMMITTER_NAME", "T"},
          {"GIT_COMMITTER_EMAIL", "t@t"}
        ]
      )

      findings = StructuralDrift.sd022_stale_path_after_rename(repo)
      assert Enum.any?(findings, &(&1.rule == "SD022"))
      assert Enum.any?(findings, &(&1.stale_dir == "ephapax"))
      assert Enum.all?(findings, &(&1.severity == :medium))
      assert Enum.all?(findings, & &1.trigger_intensive)
    end

    test "ignores CHANGELOG.md (historical references are intentional)", %{repo: repo} do
      File.mkdir_p!(Path.join([repo, "src", "paint_core"]))
      File.write!(Path.join(repo, "CHANGELOG.md"), "Renamed src/ephapax to src/paint_core.")
      System.cmd("git", ["init"], cd: repo)
      System.cmd("git", ["add", "."], cd: repo)

      System.cmd("git", ["commit", "-m", "init", "--no-gpg-sign"],
        cd: repo,
        env: [
          {"GIT_AUTHOR_NAME", "T"},
          {"GIT_AUTHOR_EMAIL", "t@t"},
          {"GIT_COMMITTER_NAME", "T"},
          {"GIT_COMMITTER_EMAIL", "t@t"}
        ]
      )

      findings = StructuralDrift.sd022_stale_path_after_rename(repo)
      assert findings == []
    end

    test "ignores third_party/ subtree (vendored)", %{repo: repo} do
      File.mkdir_p!(Path.join([repo, "src", "paint_core"]))
      File.mkdir_p!(Path.join([repo, "third_party", "x"]))
      File.write!(Path.join([repo, "third_party", "x", "README.md"]), "uses src/ephapax/foo")
      System.cmd("git", ["init"], cd: repo)
      System.cmd("git", ["add", "."], cd: repo)

      System.cmd("git", ["commit", "-m", "init", "--no-gpg-sign"],
        cd: repo,
        env: [
          {"GIT_AUTHOR_NAME", "T"},
          {"GIT_AUTHOR_EMAIL", "t@t"},
          {"GIT_COMMITTER_NAME", "T"},
          {"GIT_COMMITTER_EMAIL", "t@t"}
        ]
      )

      findings = StructuralDrift.sd022_stale_path_after_rename(repo)
      assert findings == []
    end

    test "ignores vendor/ at the root only, and still checks this repo's own docs", %{repo: repo} do
      File.mkdir_p!(Path.join([repo, "src", "paint_core"]))
      File.write!(Path.join([repo, "src", "paint_core", "a.rs"]), "")
      File.mkdir_p!(Path.join([repo, "vendor", "testing-process"]))
      File.mkdir_p!(Path.join([repo, "docs", "vendor"]))
      text = "Echidna's `src/rust/main.rs` had three exhaustive matches."
      File.write!(Path.join([repo, "vendor", "testing-process", "TESTING-TAXONOMY.adoc"]), text)
      # The same text outside the vendored tree is still a claim about this repo.
      File.write!(Path.join(repo, "EXPLAINME.adoc"), text)
      File.write!(Path.join([repo, "docs", "vendor", "NOTES.adoc"]), text)
      File.write!(Path.join(repo, "vendor-notes.adoc"), text)
      System.cmd("git", ["init", "-q"], cd: repo)
      System.cmd("git", ["add", "."], cd: repo)

      findings = StructuralDrift.sd022_stale_path_after_rename(repo)

      assert findings |> Enum.map(& &1.file) |> Enum.sort() ==
               ["EXPLAINME.adoc", "docs/vendor/NOTES.adoc", "vendor-notes.adoc"]
    end

    test "a repo without a root src/ does not own root-relative src/ refs (standards#945)",
         %{repo: repo} do
      # Nested project has a src/, so the index is non-empty…
      File.mkdir_p!(Path.join([repo, "tools", "x", "src", "lib"]))
      File.write!(Path.join([repo, "tools", "x", "src", "lib", "a.rs"]), "")
      # …but a spec quoting ANOTHER project's layout is not drift here.
      File.mkdir_p!(Path.join(repo, "spec"))
      File.write!(Path.join([repo, "spec", "K9.adoc"]), "Do not replace src/tea/ runtime.")
      # A doc beside the nested src/ still has its references checked.
      File.write!(Path.join([repo, "tools", "x", "README.md"]), "See src/gone/ for it.")
      System.cmd("git", ["init"], cd: repo)
      System.cmd("git", ["add", "."], cd: repo)

      System.cmd("git", ["commit", "-m", "init", "--no-gpg-sign"],
        cd: repo,
        env: [
          {"GIT_AUTHOR_NAME", "T"},
          {"GIT_AUTHOR_EMAIL", "t@t"},
          {"GIT_COMMITTER_NAME", "T"},
          {"GIT_COMMITTER_EMAIL", "t@t"}
        ]
      )

      findings = StructuralDrift.sd022_stale_path_after_rename(repo)
      refute Enum.any?(findings, &(&1.stale_dir == "tea"))
      assert Enum.any?(findings, &(&1.stale_dir == "gone" and &1.file == "tools/x/README.md"))
    end

    test "a plan or roadmap names paths still to be created, not rename drift", %{repo: repo} do
      # Measured 2026-11-15 on bactrian#37: docs/status/BACTRIAN-ULTRAPLAN.adoc
      # lists `src/driver/`, `src/ppx/` and `src/frontend/` as files a work
      # package will create. They exist nowhere yet, so SD022 fired three times.
      File.mkdir_p!(Path.join([repo, "src", "core"]))
      File.mkdir_p!(Path.join([repo, "docs", "status"]))
      File.mkdir_p!(Path.join([repo, "docs", "plans"]))
      planned = "*Files:* `src/driver/main.ml`; `src/ppx/`, `src/frontend/`."
      File.write!(Path.join([repo, "docs", "status", "BACTRIAN-ULTRAPLAN.adoc"]), planned)
      File.write!(Path.join([repo, "docs", "status", "ROADMAP.adoc"]), planned)
      File.write!(Path.join([repo, "docs", "plans", "w2.md"]), planned)
      File.write!(Path.join([repo, "IMPLEMENTATION-PLAN.md"]), planned)
      # A current-state doc with the same text is still checked.
      File.write!(Path.join(repo, "EXPLAINME.adoc"), "See src/driver/main.ml.")
      File.write!(Path.join([repo, "src", "core", "a.ml"]), "")
      System.cmd("git", ["init", "-q"], cd: repo)
      System.cmd("git", ["add", "."], cd: repo)

      System.cmd("git", ["commit", "-q", "-m", "init", "--no-gpg-sign"],
        cd: repo,
        env: [
          {"GIT_AUTHOR_NAME", "T"},
          {"GIT_AUTHOR_EMAIL", "t@t"},
          {"GIT_COMMITTER_NAME", "T"},
          {"GIT_COMMITTER_EMAIL", "t@t"}
        ]
      )

      findings = StructuralDrift.sd022_stale_path_after_rename(repo)
      assert Enum.map(findings, & &1.file) |> Enum.uniq() == ["EXPLAINME.adoc"]
      assert Enum.map(findings, & &1.stale_dir) == ["driver"]
    end

    test "ignores repo-qualified src/ refs (owner/repo:src/<dir> names that repo's tree, ptb#78)",
         %{repo: repo} do
      # This repo's tree has only src/paint_core/; `aggregate` exists nowhere here.
      File.mkdir_p!(Path.join([repo, "src", "paint_core"]))

      File.write!(
        Path.join(repo, "ECOSYSTEM.a2ml"),
        "wired to panic-attack:src/aggregate/proven_tests.rs (its tree, not ours)"
      )

      File.write!(
        Path.join(repo, "INTEROP.adoc"),
        "See hyperpolymath/panic-attack:src/aggregate/ and panic-attack/src/aggregate/proven_tests.rs.\n" <>
          "But src/ephapax/ here IS stale, and link:src/ghost/[] is a LOCAL link that must still fire."
      )

      System.cmd("git", ["init", "-q"], cd: repo)
      System.cmd("git", ["add", "."], cd: repo)

      System.cmd("git", ["commit", "-q", "-m", "init", "--no-gpg-sign"],
        cd: repo,
        env: [
          {"GIT_AUTHOR_NAME", "T"},
          {"GIT_AUTHOR_EMAIL", "t@t"},
          {"GIT_COMMITTER_NAME", "T"},
          {"GIT_COMMITTER_EMAIL", "t@t"}
        ]
      )

      findings = StructuralDrift.sd022_stale_path_after_rename(repo)
      refute Enum.any?(findings, &(&1.stale_dir == "aggregate"))
      assert Enum.any?(findings, &(&1.stale_dir == "ephapax" and &1.file == "INTEROP.adoc"))
      # AsciiDoc macro links (link:src/…[]) reference THIS repo's tree and
      # must still be checked — the qualifier fix must not blind them.
      assert Enum.any?(findings, &(&1.stale_dir == "ghost" and &1.file == "INTEROP.adoc"))
    end

    test "returns empty when src/ has no subdirs", %{repo: repo} do
      File.write!(Path.join(repo, "README.md"), "test")
      findings = StructuralDrift.sd022_stale_path_after_rename(repo)
      assert findings == []
    end
  end

  describe "sd023_state_a2ml_divergence/1" do
    test "flags divergent last-updated between the two retired STATE.a2ml copies", %{
      repo: repo
    } do
      File.mkdir_p!(Path.join([repo, ".machine_readable", "6a2"]))
      File.mkdir_p!(Path.join([repo, ".machine_readable", "descriptiles"]))

      File.write!(
        Path.join([repo, ".machine_readable", "descriptiles", "STATE.a2ml"]),
        "[metadata]\nlast-updated = \"2026-06-02\"\n"
      )

      File.write!(
        Path.join([repo, ".machine_readable", "6a2", "STATE.a2ml"]),
        "[metadata]\nlast-updated = \"2026-05-11\"\n"
      )

      findings = StructuralDrift.sd023_state_a2ml_divergence(repo)
      assert length(findings) == 1
      assert hd(findings).rule == "SD023"
      assert hd(findings).canonical_last_updated == "2026-06-02"
      assert hd(findings).legacy_last_updated == "2026-05-11"
      assert hd(findings).action == :retire_legacy_state
    end

    test "no finding when dates match", %{repo: repo} do
      File.mkdir_p!(Path.join([repo, ".machine_readable", "6a2"]))
      File.mkdir_p!(Path.join([repo, ".machine_readable", "descriptiles"]))

      File.write!(
        Path.join([repo, ".machine_readable", "descriptiles", "STATE.a2ml"]),
        "last-updated = \"2026-06-02\""
      )

      File.write!(
        Path.join([repo, ".machine_readable", "6a2", "STATE.a2ml"]),
        "last-updated = \"2026-06-02\""
      )

      assert StructuralDrift.sd023_state_a2ml_divergence(repo) == []
    end

    test "no divergence finding when only the canonical file exists", %{repo: repo} do
      File.mkdir_p!(Path.join([repo, ".machine_readable", "descriptiles"]))

      File.write!(
        Path.join([repo, ".machine_readable", "descriptiles", "STATE.a2ml"]),
        "last-updated = \"2026-06-02\""
      )

      assert StructuralDrift.sd023_state_a2ml_divergence(repo) == []
    end

    test "matches Scheme-style (last-updated \"...\") variant", %{repo: repo} do
      File.mkdir_p!(Path.join([repo, ".machine_readable", "6a2"]))
      File.mkdir_p!(Path.join([repo, ".machine_readable", "descriptiles"]))

      File.write!(
        Path.join([repo, ".machine_readable", "descriptiles", "STATE.a2ml"]),
        "(state (metadata (last-updated \"2026-06-02\")))"
      )

      File.write!(
        Path.join([repo, ".machine_readable", "6a2", "STATE.a2ml"]),
        "last-updated = \"2026-05-11\""
      )

      findings = StructuralDrift.sd023_state_a2ml_divergence(repo)
      assert length(findings) == 1
    end
  end
end
