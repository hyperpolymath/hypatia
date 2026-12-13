# SPDX-License-Identifier: MPL-2.0

defmodule Hypatia.Rules.RootHygieneTest do
  use ExUnit.Case, async: true
  alias Hypatia.Rules.RootHygiene

  describe "scan_banned/1" do
    test "flags Dockerfile" do
      findings = RootHygiene.scan_banned(["Dockerfile", "README.adoc"])
      assert length(findings) == 1
      assert hd(findings).file == "Dockerfile"
      assert hd(findings).action == :rename
    end

    test "flags SCM files in root" do
      findings = RootHygiene.scan_banned(["STATE.scm", "META.scm"])
      assert length(findings) == 2
      assert Enum.all?(findings, &(&1.severity == :critical))
      assert Enum.all?(findings, &(&1.action == :move))
    end

    test "flags AI.djot" do
      findings = RootHygiene.scan_banned(["AI.djot"])
      assert length(findings) == 1
      assert hd(findings).action == :delete
    end

    test "flags banned package managers" do
      findings = RootHygiene.scan_banned(["package-lock.json", "yarn.lock", ".npmrc"])
      assert length(findings) == 3
      refute Enum.any?(findings, &(&1.reason =~ "Deno"))
    end

    # Bun is the tier-1 JS runtime (standards docs/JS-RUNTIME-POLICY.adoc):
    # its lockfiles must never be flagged, let alone deleted.
    test "Bun lockfiles are not flagged" do
      assert RootHygiene.scan_banned(["bun.lock", "bun.lockb"]) == []
    end

    test "a pnpm lockfile is a low-severity flag, never a delete" do
      assert [%{severity: :low, action: :flag}] = RootHygiene.scan_banned(["pnpm-lock.yaml"])
    end

    test "ignores allowed files" do
      findings = RootHygiene.scan_banned(["README.adoc", "LICENSE", "Justfile"])
      assert findings == []
    end
  end

  describe "scan_stale/1" do
    test "flags plan documents in root" do
      findings = RootHygiene.scan_stale(["PLAN-migration-v2.md"])
      assert length(findings) == 1
      assert hd(findings).action == :move
    end

    test "flags status reports in root" do
      findings = RootHygiene.scan_stale(["PANLL-STATUS-REPORT-2026-03-14.md"])
      assert length(findings) == 1
    end

    test "flags backup files" do
      findings = RootHygiene.scan_stale(["config.bak", "old.tmp"])
      assert length(findings) == 2
    end

    test "flags SONNET-TASKS.md in root" do
      findings = RootHygiene.scan_stale(["SONNET-TASKS.md"])
      assert length(findings) == 1
      assert hd(findings).action == :delete
      assert hd(findings).severity == :high
    end

    test "flags GEMINI.md without repository context" do
      findings = RootHygiene.scan_stale(["GEMINI.md"])
      assert length(findings) == 1
      assert hd(findings).action == :delete
    end

    test "accepts GEMINI.md that points to a maintained AGENTS.md" do
      repo_path = temporary_repo()
      File.write!(Path.join(repo_path, "AGENTS.md"), "# Repository instructions\n")
      File.write!(Path.join(repo_path, "GEMINI.md"), "Read [AGENTS.md](./AGENTS.md).\n")

      result = RootHygiene.scan(["GEMINI.md", "AGENTS.md"], repo_path)
      refute Enum.any?(result.findings, &(&1.file == "GEMINI.md" and &1.type == :stale))
    end

    test "accepts GEMINI.md that points to CLAUDE.md until AGENTS.md exists" do
      repo_path = temporary_repo()
      File.write!(Path.join(repo_path, "CLAUDE.md"), "# Repository instructions\n")
      File.write!(Path.join(repo_path, "GEMINI.md"), "Read [CLAUDE.md](./CLAUDE.md).\n")

      assert RootHygiene.scan_stale(["GEMINI.md"], repo_path) == []
    end

    test "flags a CLAUDE.md pointer after AGENTS.md exists" do
      repo_path = temporary_repo()
      File.write!(Path.join(repo_path, "AGENTS.md"), "# Canonical instructions\n")
      File.write!(Path.join(repo_path, "CLAUDE.md"), "# Legacy instructions\n")
      File.write!(Path.join(repo_path, "GEMINI.md"), "Read [CLAUDE.md](./CLAUDE.md).\n")

      assert [finding] = RootHygiene.scan_stale(["GEMINI.md"], repo_path)
      assert finding.action == :delete
    end

    test "accepts arbitrary labels and optional Markdown titles for permitted targets" do
      for target <- ["AGENTS.md", "CLAUDE.md"],
          title <- ["", " \"instructions\"", " 'instructions'", " (instructions)"] do
        repo_path = temporary_repo()
        File.write!(Path.join(repo_path, target), "# Repository instructions\n")

        File.write!(
          Path.join(repo_path, "GEMINI.md"),
          "Read [Repository instructions](./#{target}#{title}).\n"
        )

        assert RootHygiene.scan_stale(["GEMINI.md"], repo_path) == []
      end
    end

    test "rejects circular destinations even with arbitrary labels and titles" do
      for title <- ["", " \"return\"", " 'return'", " (return)"] do
        repo_path = temporary_repo()
        File.write!(Path.join(repo_path, "AGENTS.md"), "Read [Return](./GEMINI.md#{title}).\n")
        File.write!(Path.join(repo_path, "GEMINI.md"), "Read [Instructions](./AGENTS.md).\n")

        assert [%{file: "GEMINI.md", type: :stale}] =
                 RootHygiene.scan_stale(["GEMINI.md"], repo_path)
      end
    end

    test "does not trust the label of a link to a different destination" do
      repo_path = temporary_repo()
      File.write!(Path.join(repo_path, "AGENTS.md"), "# Repository instructions\n")
      File.write!(Path.join(repo_path, "GEMINI.md"), "Read [AGENTS.md](./other/AGENTS.md).\n")

      assert [%{file: "GEMINI.md", type: :stale}] =
               RootHygiene.scan_stale(["GEMINI.md"], repo_path)
    end

    test "flags a GEMINI.md pointer with a missing target" do
      repo_path = temporary_repo()
      File.write!(Path.join(repo_path, "GEMINI.md"), "Read [AGENTS.md](./AGENTS.md).\n")

      assert [finding] = RootHygiene.scan_stale(["GEMINI.md"], repo_path)
      assert finding.action == :delete
    end

    test "flags a GEMINI.md pointer when its target points back to GEMINI.md" do
      repo_path = temporary_repo()
      File.write!(Path.join(repo_path, "AGENTS.md"), "Read [GEMINI.md](./GEMINI.md).\n")
      File.write!(Path.join(repo_path, "GEMINI.md"), "Read [AGENTS.md](./AGENTS.md).\n")

      assert [finding] = RootHygiene.scan_stale(["GEMINI.md"], repo_path)
      assert finding.action == :delete
    end

    test "flags a stale GEMINI.md session file" do
      repo_path = temporary_repo()
      File.write!(Path.join(repo_path, "GEMINI.md"), "# Session notes\nfinished task\n")

      assert [finding] = RootHygiene.scan_stale(["GEMINI.md"], repo_path)
      assert finding.action == :delete
    end

    test "flags CLAUDE-WORK files in root" do
      findings = RootHygiene.scan_stale(["CLAUDE-WORK-2026-03-14.md"])
      assert length(findings) == 1
      assert hd(findings).action == :delete
    end

    test "ignores normal files" do
      findings = RootHygiene.scan_stale(["README.adoc", "LICENSE"])
      assert findings == []
    end
  end

  describe "scan_required_missing/1" do
    test "flags missing LICENSE" do
      findings = RootHygiene.scan_required_missing(["README.adoc"])
      license_finding = Enum.find(findings, &(&1.file == "LICENSE"))
      assert license_finding != nil
      assert license_finding.severity == :critical
    end

    test "accepts LICENSE.txt as alternative" do
      findings =
        RootHygiene.scan_required_missing([
          "LICENSE.txt",
          "SECURITY.md",
          ".editorconfig",
          "0-AI-MANIFEST.deed"
        ])

      assert findings == []
    end

    test "accepts LICENSE.adoc and LICENSE.md as the licence" do
      for licence <- ["LICENSE.adoc", "LICENSE.md"] do
        findings =
          RootHygiene.scan_required_missing([licence, ".editorconfig", "repo_chora.deed"])

        assert findings == [], "#{licence} should satisfy the licence requirement"
      end
    end

    test "a licence-like name that is not a licence file does not count" do
      findings =
        RootHygiene.scan_required_missing([
          "LICENSE.adoc.orig",
          ".editorconfig",
          "repo_chora.deed"
        ])

      assert [%{file: "LICENSE", severity: :critical}] = findings
    end

    test "scan/2 accepts a non-empty REUSE LICENSES/ directory instead of a root LICENSE" do
      dir = Path.join(System.tmp_dir!(), "reuse-#{System.unique_integer([:positive])}")
      repo = Path.join(dir, "demo")
      File.mkdir_p!(Path.join(repo, "LICENSES"))

      try do
        # An empty LICENSES/ declares nothing.
        empty = RootHygiene.scan([".editorconfig", "demo_chora.deed"], repo)
        assert [%{file: "LICENSE", severity: :critical}] = empty.findings

        File.write!(Path.join([repo, "LICENSES", "MPL-2.0.txt"]), "licence text")
        filled = RootHygiene.scan([".editorconfig", "demo_chora.deed"], repo)
        assert filled.findings == []
      after
        File.rm_rf!(dir)
      end
    end

    test "scan/2 does not count non-licence files in LICENSES/" do
      dir = Path.join(System.tmp_dir!(), "reuse-#{System.unique_integer([:positive])}")
      repo = Path.join(dir, "demo")
      licenses = Path.join(repo, "LICENSES")
      File.mkdir_p!(licenses)

      try do
        # None of these is a REUSE licence text.
        File.write!(Path.join(licenses, ".gitkeep"), "")
        File.write!(Path.join(licenses, "README.md"), "see the licence texts")
        File.write!(Path.join(licenses, "MPL-2.0.txt"), "")
        File.write!(Path.join(licenses, "NOTES"), "no extension")
        # Named like a licence file, but `notes` is no SPDX identifier.
        File.write!(Path.join(licenses, "notes.txt"), "build notes")

        result = RootHygiene.scan([".editorconfig", "demo_chora.deed"], repo)
        assert [%{file: "LICENSE", severity: :critical}] = result.findings
      after
        File.rm_rf!(dir)
      end
    end

    test "does not flag SECURITY.md — owned by CicdRules.check_repo_requirements/1" do
      # SECURITY.md is a community-health file GitHub recognises in root,
      # .github/, or docs/; requiring it here double-reported and
      # false-positived on .github/SECURITY.md (#645 item 3).
      findings = RootHygiene.scan_required_missing(["LICENSE"])
      refute Enum.any?(findings, &(&1.file == "SECURITY.md"))
    end

    test "accepts 0-AI-MANIFEST.deed as the manifest" do
      findings =
        RootHygiene.scan_required_missing(["LICENSE", ".editorconfig", "0-AI-MANIFEST.deed"])

      assert findings == []
    end

    test "accepts the repo deed `<repo>_chora.deed` as the manifest" do
      findings =
        RootHygiene.scan_required_missing([
          "LICENSE",
          ".editorconfig",
          "rsr-template-repo_chora.deed"
        ])

      assert findings == []
    end

    test "the retired 0-AI-MANIFEST.a2ml no longer satisfies the manifest" do
      findings =
        RootHygiene.scan_required_missing(["LICENSE", ".editorconfig", "0-AI-MANIFEST.a2ml"])

      assert [%{file: "repo_chora.deed", type: :missing}] = findings
    end

    test "the retired .a2ml manifests are banned root files" do
      findings = RootHygiene.scan_banned(["0-AI-MANIFEST.a2ml", "AI.a2ml"])
      assert Enum.map(findings, & &1.file) == ["0-AI-MANIFEST.a2ml", "AI.a2ml"]
      assert Enum.all?(findings, &(&1.action == :delete))
      refute "0-AI-MANIFEST.a2ml" in RootHygiene.allowed_root_files()
      assert "0-AI-MANIFEST.deed" in RootHygiene.allowed_root_files()
    end

    test "a non-deed `*_chora.*` file is not the manifest" do
      findings =
        RootHygiene.scan_required_missing(["LICENSE", ".editorconfig", "x_chora.deed.bak"])

      assert [%{type: :missing}] = findings
    end

    test "flags a repo with no manifest, naming the deed it now needs" do
      findings = RootHygiene.scan_required_missing(["LICENSE", ".editorconfig"])
      assert [%{file: "repo_chora.deed", type: :missing, severity: :high}] = findings
    end

    test "scan/2 names the missing deed after the repository directory" do
      dir = Path.join(System.tmp_dir!(), "echo-types-#{System.unique_integer([:positive])}")
      repo = Path.join(dir, "echo-types")
      File.mkdir_p!(repo)

      try do
        result = RootHygiene.scan(["LICENSE", ".editorconfig"], repo)
        assert [%{file: "echo-types_chora.deed", type: :missing}] = result.findings
      after
        File.rm_rf!(dir)
      end
    end
  end

  describe "scan/1" do
    test "returns aggregate results" do
      result = RootHygiene.scan(["Dockerfile", "STATE.scm", "PLAN-old.md"])
      assert result.banned_count == 2
      assert result.stale_count == 1
      assert result.missing_count > 0
      assert result.total == result.banned_count + result.stale_count + result.missing_count
    end
  end

  describe "dispatch_recommendations/1" do
    test "maps findings to bots" do
      findings = [
        %{file: "Dockerfile", action: :rename, severity: :high, reason: "test"},
        %{file: "STATE.scm", action: :move, severity: :critical, reason: "test"}
      ]

      recs = RootHygiene.dispatch_recommendations(findings)
      assert length(recs) == 2
      assert Enum.find(recs, &(&1.file == "Dockerfile")).bot == :rhodibot
      assert Enum.find(recs, &(&1.file == "STATE.scm")).bot == :finishbot
    end
  end

  defp temporary_repo do
    path =
      Path.join(System.tmp_dir!(), "hypatia-root-hygiene-#{System.unique_integer([:positive])}")

    File.mkdir_p!(path)
    on_exit(fn -> File.rm_rf(path) end)
    path
  end
end
