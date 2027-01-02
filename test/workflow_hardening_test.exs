# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.Rules.WorkflowHardeningTest do
  use ExUnit.Case, async: true

  alias Hypatia.Rules.WorkflowHardening

  @tmp_dir System.tmp_dir!()

  defp create_repo_with_workflow(yaml_content, filename \\ "test.yml") do
    repo = Path.join(@tmp_dir, "wh_test_#{System.pid()}_#{System.unique_integer([:positive])}")
    # The OS pid keeps two concurrent VMs apart; unique_integer restarts with
    # each VM, so a reused pid can meet what an earlier run left. Clear it:
    # a workflow from a crashed run would otherwise be scanned with this one.
    File.rm_rf!(repo)
    wf = Path.join([repo, ".github", "workflows"])
    File.mkdir_p!(wf)
    File.write!(Path.join(wf, filename), yaml_content)
    repo
  end

  defp write_actions_lock(
         repo,
         workflow_path,
         commit \\ "3d3c42e5aac5ba805825da76410c181273ba90b1"
       ) do
    content = """
    version: 'v0.0.2'
    workflows:
        '#{workflow_path}':
            - 'actions/checkout@v7.0.1'
    dependencies:
        'actions/checkout@v7.0.1':
            ref: 'v7.0.1'
            commit: 'sha1-#{commit}'
            owner_id: 44036562
            repo_id: 197814629
    """

    File.write!(Path.join([repo, ".github", "workflows", "actions.lock"]), content)
  end

  setup context do
    on_exit(fn ->
      if context[:repo] do
        File.rm_rf!(context[:repo])
      end
    end)

    :ok
  end

  # ─── WH001 ──────────────────────────────────────────────────────────

  describe "wh001_template_injection/1" do
    test "flags github.event.pull_request.title in run:" do
      repo =
        create_repo_with_workflow("""
        name: Bad
        on: [pull_request]
        jobs:
          x:
            runs-on: ubuntu-latest
            steps:
              - run: echo "Title is ${{ github.event.pull_request.title }}"
        """)

      findings = WorkflowHardening.wh001_template_injection(repo)
      assert length(findings) == 1
      f = hd(findings)
      assert f.rule == "WH001"
      assert f.severity == :critical
      File.rm_rf!(repo)
    end

    test "ignores safe ${{ secrets.X }} references in run:" do
      repo =
        create_repo_with_workflow("""
        jobs:
          x:
            steps:
              - run: deploy --token=${{ secrets.DEPLOY_KEY }}
        """)

      assert WorkflowHardening.wh001_template_injection(repo) == []
      File.rm_rf!(repo)
    end

    # ── Boundary + membership regression (2026-09-15) ────────────────
    #
    # `@untrusted_contexts` entries are joined into one alternation with
    # `Regex.escape` and matched as PREFIXES. Before the fix the pattern
    # had no trailing boundary, so every entry also matched any LONGER
    # identifier sharing its text — and bare `github.ref` (which was also
    # wrongly a member) therefore matched `github.ref_name`.
    #
    # Measured on 523 local checkouts: 450 WH001 criticals, of which 449
    # were this alias and exactly 1 was real. Each test below pins one
    # alternative class; the first is the mutant-kill for the boundary.

    # The boundary invariant, asserted over the REAL list rather than a copy.
    # Every entry is joined into one alternation with `Regex.escape` and
    # matched as a PREFIX, so without a trailing boundary each member also
    # matches any longer identifier sharing its text. That is exactly how
    # `github.ref` came to match `github.ref_name`. This test keeps holding
    # as the list changes, which a fixture naming one pair cannot do.
    test "no untrusted context matches a LONGER identifier (boundary invariant)" do
      for ctx <- WorkflowHardening.untrusted_contexts() do
        repo =
          create_repo_with_workflow("""
          jobs:
            x:
              steps:
                - run: echo "${{ #{ctx}_name }}"
          """)

        assert WorkflowHardening.wh001_template_injection(repo) == [],
               "#{ctx} matched the longer identifier #{ctx}_name — " <>
                 "the alternation has lost its trailing boundary"

        File.rm_rf!(repo)
      end
    end

    test "does NOT flag github.ref_name — the boundary mutant-kill" do
      repo =
        create_repo_with_workflow("""
        jobs:
          x:
            steps:
              - run: jq --arg b "${{ github.ref_name }}" -n '$ARGS.named'
        """)

      assert WorkflowHardening.wh001_template_injection(repo) == []
      File.rm_rf!(repo)
    end

    test "does NOT flag bare github.ref — not attacker-controlled" do
      repo =
        create_repo_with_workflow("""
        jobs:
          x:
            steps:
              - run: echo "ref=${{ github.ref }} sha=${{ github.sha }}"
        """)

      assert WorkflowHardening.wh001_template_injection(repo) == []
      File.rm_rf!(repo)
    end

    test "still flags github.head_ref after the boundary is added" do
      repo =
        create_repo_with_workflow("""
        jobs:
          x:
            steps:
              - run: echo "branch ${{ github.head_ref }}"
        """)

      assert [%{rule: "WH001", severity: :critical}] =
               WorkflowHardening.wh001_template_injection(repo)

      File.rm_rf!(repo)
    end

    test "still flags a SUBPATH of a prefix entry (github.event.commits)" do
      repo =
        create_repo_with_workflow("""
        jobs:
          x:
            steps:
              - run: echo "${{ github.event.commits[0].message }}"
        """)

      assert [%{rule: "WH001", severity: :critical}] =
               WorkflowHardening.wh001_template_injection(repo)

      File.rm_rf!(repo)
    end

    test "flags the real estate hit: pull_request_target + head.ref in run:" do
      repo =
        create_repo_with_workflow(
          """
          on:
            pull_request_target:
              types: [opened]
          jobs:
            x:
              steps:
                - run: |
                    PR_BRANCH="${{ github.event.pull_request.head.ref }}"
                    git fetch pr-fork "$PR_BRANCH"
          """,
          "security-gate-pr-target.yml"
        )

      assert [%{rule: "WH001", severity: :critical}] =
               WorkflowHardening.wh001_template_injection(repo)

      File.rm_rf!(repo)
    end
  end

  # ─── WH002 ──────────────────────────────────────────────────────────

  describe "wh002_excessive_permissions/1" do
    test "flags workflows without a permissions block" do
      repo =
        create_repo_with_workflow("""
        name: NoPerm
        on: [push]
        jobs:
          x:
            runs-on: ubuntu-latest
            steps:
              - run: echo hi
        """)

      findings = WorkflowHardening.wh002_excessive_permissions(repo)
      assert length(findings) == 1
      assert hd(findings).severity == :warn
      File.rm_rf!(repo)
    end

    test "flags permissions: write-all as high" do
      repo =
        create_repo_with_workflow("""
        permissions: write-all
        jobs:
          x:
            runs-on: ubuntu-latest
            steps:
              - run: echo hi
        """)

      findings = WorkflowHardening.wh002_excessive_permissions(repo)
      assert length(findings) == 1
      assert hd(findings).severity == :high
      File.rm_rf!(repo)
    end

    test "passes when permissions block exists" do
      repo =
        create_repo_with_workflow("""
        permissions:
          contents: read
        jobs:
          x:
            steps:
              - run: echo hi
        """)

      assert WorkflowHardening.wh002_excessive_permissions(repo) == []
      File.rm_rf!(repo)
    end
  end

  # ─── WH004 ──────────────────────────────────────────────────────────

  describe "wh004_unpinned_uses/1" do
    test "flags @v4 tag-pinned action" do
      repo =
        create_repo_with_workflow("""
        jobs:
          x:
            steps:
              - uses: actions/checkout@v4
              - uses: foo/bar@main
        """)

      findings = WorkflowHardening.wh004_unpinned_uses(repo)
      assert length(findings) == 2
      File.rm_rf!(repo)
    end

    test "accepts only a valid lock entry associated with the current workflow" do
      repo =
        create_repo_with_workflow("""
        jobs:
          x:
            steps:
              - uses: actions/checkout@v7.0.1
        """)

      write_actions_lock(repo, ".github/workflows/test.yml")
      assert WorkflowHardening.wh004_unpinned_uses(repo) == []

      write_actions_lock(repo, ".github/workflows/other.yml")
      assert [%{rule: "WH004"}] = WorkflowHardening.wh004_unpinned_uses(repo)
      File.rm_rf!(repo)
    end

    test "malformed lock commit fails closed" do
      repo =
        create_repo_with_workflow("""
        jobs:
          x:
            steps:
              - uses: actions/checkout@v7.0.1
        """)

      write_actions_lock(repo, ".github/workflows/test.yml", "short")

      assert [
               %{
                 rule: "invalid_actions_lock",
                 file: ".github/workflows/actions.lock",
                 severity: :high,
                 action: :regenerate
               }
             ] = WorkflowHardening.wh004_unpinned_uses(repo)

      File.rm_rf!(repo)
    end

    test "invalid lock is reported even when no workflow has a symbolic action" do
      repo = create_repo_with_workflow("jobs: {}\n")
      write_actions_lock(repo, ".github/workflows/test.yml", "short")

      assert [%{rule: "invalid_actions_lock", severity: :high}] =
               WorkflowHardening.wh004_unpinned_uses(repo)

      File.rm_rf!(repo)
    end

    test "a generated v0.0.3 lock is valid, and a GHE.com tenant hostname fails closed" do
      repo =
        create_repo_with_workflow("""
        jobs:
          x:
            steps:
              - uses: actions/checkout@v7.0.1
        """)

      lock = Path.join([repo, ".github", "workflows", "actions.lock"])
      File.cp!("test/fixtures/actions_lock/standards-b3ce78e-v0.0.3.lock", lock)

      # The fixture's self-SHA record is a reusable edge only if a workflow
      # calls it at job level.
      File.write!(Path.join([repo, ".github", "workflows", "gov.yml"]), """
      jobs:
        gov:
          uses: hyperpolymath/standards/.github/workflows/gov.yml@427eb35c40552d912d8c757518e8326f0d20f597
      """)

      refute Enum.any?(
               WorkflowHardening.wh004_unpinned_uses(repo),
               &(&1.rule == "invalid_actions_lock")
             )

      write_actions_lock(repo, ".github/workflows/test.yml")

      v003 =
        lock
        |> File.read!()
        |> String.replace("v0.0.2", "v0.0.3")
        |> String.replace("ref: 'v7.0.1'", "hostname: 'github.com'\n        ref: 'v7.0.1'")

      File.write!(lock, v003)
      assert WorkflowHardening.wh004_unpinned_uses(repo) == []

      File.write!(lock, String.replace(v003, "'github.com'", "'octocorp.ghe.com'"))

      assert [%{rule: "invalid_actions_lock", severity: :high}] =
               WorkflowHardening.wh004_unpinned_uses(repo)

      File.rm_rf!(repo)
    end

    test "accepts 40-char SHA-pinned actions" do
      repo =
        create_repo_with_workflow("""
        jobs:
          x:
            steps:
              - uses: actions/checkout@ea165f8d65b6e75b540449e92b4886f43607fa02
        """)

      assert WorkflowHardening.wh004_unpinned_uses(repo) == []
      File.rm_rf!(repo)
    end

    test "ignores local actions and docker refs" do
      repo =
        create_repo_with_workflow("""
        jobs:
          x:
            steps:
              - uses: ./local-action
              - uses: docker://alpine:3.21
        """)

      assert WorkflowHardening.wh004_unpinned_uses(repo) == []
      File.rm_rf!(repo)
    end

    test "multi-byte chars before the match do not shift the slug slice" do
      # Regression: `Regex.scan(…, return: :index)` yields BYTE offsets,
      # but the slug was extracted with String.slice/3 (grapheme-counted).
      # An em-dash in an earlier comment shifted every later slice,
      # mangling slugs ("tions/checkout@…") and — worse — breaking the
      # 40-hex pinned exemption so SHA-pinned actions were reported as
      # unpinned (observed on verisimdb#123 / hypatia#458 scan comments).
      content = """
      # security — hardening notes ✓
      jobs:
        x:
          steps:
            - uses: actions/checkout@ea165f8d65b6e75b540449e92b4886f43607fa02
            - uses: erlef/setup-beam@v1
      """

      findings = WorkflowHardening.wh004_scan_content("ci.yml", content)

      assert [finding] = findings
      assert finding.detail.uses == "erlef/setup-beam@v1"
      assert finding.detail.line == 6
    end
  end

  # ─── WH005 ──────────────────────────────────────────────────────────

  describe "wh005_hardcoded_credentials/1" do
    test "flags literal password" do
      repo =
        create_repo_with_workflow("""
        jobs:
          x:
            services:
              postgres:
                image: postgres:14
                credentials:
                  username: admin
                  password: super-secret-literal
        """)

      findings = WorkflowHardening.wh005_hardcoded_credentials(repo)
      assert length(findings) == 1
      assert hd(findings).severity == :critical
      File.rm_rf!(repo)
    end

    test "accepts secrets.* references" do
      repo =
        create_repo_with_workflow("""
        jobs:
          x:
            services:
              postgres:
                credentials:
                  password: ${{ secrets.PG_PASSWORD }}
        """)

      assert WorkflowHardening.wh005_hardcoded_credentials(repo) == []
      File.rm_rf!(repo)
    end
  end

  # ─── WH009 ──────────────────────────────────────────────────────────

  describe "wh009_overprovisioned_secrets/1" do
    test "flags toJSON(secrets) usage" do
      repo =
        create_repo_with_workflow("""
        jobs:
          x:
            steps:
              - run: echo "${{ toJSON(secrets) }}" >> /tmp/dump
        """)

      findings = WorkflowHardening.wh009_overprovisioned_secrets(repo)
      assert length(findings) == 1
      assert hd(findings).severity == :critical
      File.rm_rf!(repo)
    end
  end

  # ─── WH010 ──────────────────────────────────────────────────────────

  describe "wh010_deprecated_workflow_commands/1" do
    test "flags ::set-output::" do
      repo =
        create_repo_with_workflow("""
        jobs:
          x:
            steps:
              - run: echo "::set-output name=foo::bar"
        """)

      findings = WorkflowHardening.wh010_deprecated_workflow_commands(repo)
      assert length(findings) == 1
      File.rm_rf!(repo)
    end
  end

  # ─── WH011 ──────────────────────────────────────────────────────────

  describe "wh011_curl_pipe_shell/1" do
    test "flags curl | sh pattern" do
      repo =
        create_repo_with_workflow("""
        jobs:
          x:
            steps:
              - run: curl -fsSL https://example.com/install | sh
        """)

      findings = WorkflowHardening.wh011_curl_pipe_shell(repo)
      assert length(findings) == 1
      assert hd(findings).severity == :high
      File.rm_rf!(repo)
    end

    test "ignores curl without pipe-to-shell" do
      repo =
        create_repo_with_workflow("""
        jobs:
          x:
            steps:
              - run: curl -fsSL -o /tmp/file https://example.com/file
        """)

      assert WorkflowHardening.wh011_curl_pipe_shell(repo) == []
      File.rm_rf!(repo)
    end
  end

  # ─── scan/1 facade ──────────────────────────────────────────────────

  describe "scan/1" do
    test "returns the standard shape on a clean workflow" do
      repo =
        create_repo_with_workflow("""
        permissions:
          contents: read

        concurrency:
          group: ${{ github.workflow }}-${{ github.ref }}
          cancel-in-progress: true

        on: [pull_request]
        jobs:
          x:
            runs-on: ubuntu-latest
            timeout-minutes: 5
            steps:
              - uses: actions/checkout@ea165f8d65b6e75b540449e92b4886f43607fa02
        """)

      result = WorkflowHardening.scan(repo)
      assert is_map(result)
      assert Map.has_key?(result, :findings)
      assert Map.has_key?(result, :total)
      assert Map.has_key?(result, :by_severity)
      assert Map.has_key?(result, :dispatch)
      # Clean workflow: zero findings.
      assert result.total == 0
      File.rm_rf!(repo)
    end

    test "returns [] on a repo without .github/workflows/" do
      repo = Path.join(@tmp_dir, "wh_empty_#{System.pid()}_#{System.unique_integer([:positive])}")
      File.rm_rf!(repo)
      File.mkdir_p!(repo)
      assert WorkflowHardening.scan(repo).total == 0
      File.rm_rf!(repo)
    end
  end

  # ── WH002 / WH013: the contents:write pair ────────────────────────────────
  #
  # These two rules are inverses and must be tested together. WH002 asks "is
  # this grant wider than the workflow needs?"; WH013 asks "is this workflow
  # starved of a grant it uses?". The failure that put 25 repos into a broken
  # state was WH002 answering the first question WITHOUT the second, so its
  # remediation removed a capability the workflow depended on.

  describe "wh002_excessive_permissions/1 — writes one call away (absolute-zero wiki-sync)" do
    defp wiki_sync_repo(script_body, run_line) do
      repo =
        create_repo_with_workflow("""
        name: Wiki Sync
        permissions:
          contents: write
        jobs:
          sync:
            runs-on: ubuntu-latest
            steps:
              - run: #{run_line}
        """)

      File.mkdir_p!(Path.join(repo, "scripts"))
      File.write!(Path.join(repo, "scripts/wiki-sync.sh"), script_body)
      repo
    end

    test "a git push inside a called repo script counts as a write" do
      repo = wiki_sync_repo("git push origin master\n", "bash scripts/wiki-sync.sh")
      [f] = WorkflowHardening.wh002_excessive_permissions(repo)
      assert f.severity == :warn
      refute f.reason =~ "safe to narrow"
      File.rm_rf!(repo)
    end

    test "a called script that does not write keeps the :high narrowing advice" do
      repo = wiki_sync_repo("echo hello\n", "./scripts/wiki-sync.sh")
      [f] = WorkflowHardening.wh002_excessive_permissions(repo)
      assert f.severity == :high
      File.rm_rf!(repo)
    end

    test "a script path escaping the repo is not followed" do
      repo = wiki_sync_repo("echo hello\n", "bash ../../etc/evil.sh")
      [f] = WorkflowHardening.wh002_excessive_permissions(repo)
      assert f.severity == :high
      File.rm_rf!(repo)
    end

    # CodeRabbit on #883: relative commands run in the effective
    # working directory, not the repo root.
    defp scripts_dir_repo(steps_yaml, defaults_yaml \\ "") do
      repo =
        create_repo_with_workflow("""
        name: Wiki Sync
        permissions:
          contents: write
        #{defaults_yaml}
        jobs:
          sync:
            runs-on: ubuntu-latest
        #{steps_yaml}
        """)

      File.mkdir_p!(Path.join(repo, "scripts"))
      File.write!(Path.join(repo, "scripts/wiki-sync.sh"), "git push origin HEAD\n")
      repo
    end

    test "a step-level working-directory is honoured" do
      repo =
        scripts_dir_repo("""
            steps:
              - working-directory: scripts
                run: bash wiki-sync.sh
        """)

      [f] = WorkflowHardening.wh002_excessive_permissions(repo)
      refute f.reason =~ "safe to narrow"
      assert f.severity == :warn
      File.rm_rf!(repo)
    end

    test "an inherited defaults.run.working-directory is honoured" do
      repo =
        scripts_dir_repo(
          """
              steps:
                - run: ./wiki-sync.sh
          """,
          """
          defaults:
            run:
              working-directory: ./scripts
          """
        )

      [f] = WorkflowHardening.wh002_excessive_permissions(repo)
      refute f.reason =~ "safe to narrow"
      File.rm_rf!(repo)
    end

    test "an in-repo script that cannot be found is never called safe to narrow" do
      repo = wiki_sync_repo("echo hello\n", "bash ci/release.sh")
      [f] = WorkflowHardening.wh002_excessive_permissions(repo)
      assert f.severity == :warn
      assert f.reason =~ "ci/release.sh"
      refute f.reason =~ "safe to narrow"
      File.rm_rf!(repo)
    end

    # CodeRabbit on #883 (CWE-22): File.regular?/1 follows links, so a linked
    # script or parent directory would read outside the repository.
    test "a symbolic-linked script is not read" do
      outside = Path.join(@tmp_dir, "wh_outside_#{System.unique_integer([:positive])}.sh")
      File.write!(outside, "git push origin HEAD\n")
      repo = wiki_sync_repo("echo hello\n", "bash scripts/linked.sh")
      File.ln_s!(outside, Path.join(repo, "scripts/linked.sh"))

      assert WorkflowHardening.with_local_scripts("bash scripts/linked.sh", repo) ==
               "bash scripts/linked.sh"

      [f] = WorkflowHardening.wh002_excessive_permissions(repo)
      assert f.reason =~ "symbolic link"
      File.rm_rf!(repo)
      File.rm!(outside)
    end

    test "a script under a symbolic-linked parent directory is not read" do
      outside = Path.join(@tmp_dir, "wh_outside_dir_#{System.unique_integer([:positive])}")
      File.mkdir_p!(outside)
      File.write!(Path.join(outside, "evil.sh"), "git push origin HEAD\n")
      repo = wiki_sync_repo("echo hello\n", "bash linked/evil.sh")
      File.ln_s!(outside, Path.join(repo, "linked"))

      assert WorkflowHardening.with_local_scripts("bash linked/evil.sh", repo) ==
               "bash linked/evil.sh"

      File.rm_rf!(repo)
      File.rm_rf!(outside)
    end
  end

  describe "wh002_excessive_permissions/1 — three probes, not one" do
    test "no write performed: narrowing is real hardening, stays :high" do
      repo =
        create_repo_with_workflow("""
        name: CI
        permissions:
          contents: write
        jobs:
          test:
            runs-on: ubuntu-latest
            steps:
              - run: mix test
        """)

      [f] = WorkflowHardening.wh002_excessive_permissions(repo)
      assert f.rule == "WH002"
      assert f.severity == :high
      File.rm_rf!(repo)
    end

    test "writes and NO job-level block: downgraded to :warn with a two-step recipe" do
      repo =
        create_repo_with_workflow("""
        name: Release
        permissions:
          contents: write
        jobs:
          publish:
            runs-on: ubuntu-latest
            steps:
              - run: git push origin HEAD
        """)

      [f] = WorkflowHardening.wh002_excessive_permissions(repo)
      assert f.severity == :warn
      assert f.fix_recipe == "add-job-level-contents-write-then-narrow-workflow-level"
      File.rm_rf!(repo)
    end

    test "writes WITH a job-level block: :warn, verify the writing job first" do
      repo =
        create_repo_with_workflow("""
        name: Release
        permissions:
          contents: write
        jobs:
          publish:
            runs-on: ubuntu-latest
            permissions:
              contents: write
            steps:
              - run: git push origin HEAD
        """)

      [f] = WorkflowHardening.wh002_excessive_permissions(repo)
      assert f.severity == :warn
      # This branch intentionally carries no fix_recipe: the safe action is a
      # human check of WHICH job writes, not a mechanical rewrite.
      refute Map.has_key?(f, :fix_recipe)
      assert f.reason =~ "verify the WRITING job"
      File.rm_rf!(repo)
    end

    test "performs_contents_write?/1 sees the action forms, not just git push" do
      assert WorkflowHardening.performs_contents_write?(
               "      - uses: softprops/action-gh-release@v2"
             )

      assert WorkflowHardening.performs_contents_write?("        run: gh release create v1")
      assert WorkflowHardening.performs_contents_write?("        run: gh pr merge --auto")
      refute WorkflowHardening.performs_contents_write?("        run: gh pr view 12")
    end

    test "job_level_permissions?/1 distinguishes indented from column-0" do
      refute WorkflowHardening.job_level_permissions?("permissions:\n  contents: read\n")
      assert WorkflowHardening.job_level_permissions?("jobs:\n  a:\n    permissions:\n")
    end
  end

  describe "wh013_permission_starved_write/1 — four arms" do
    test "arm 1: a correct workflow (write + grant) is silent" do
      repo =
        create_repo_with_workflow("""
        name: Release
        permissions:
          contents: read
        jobs:
          publish:
            runs-on: ubuntu-latest
            permissions:
              contents: write
            steps:
              - run: git push origin HEAD
        """)

      assert [] = WorkflowHardening.wh013_permission_starved_write(repo)
      File.rm_rf!(repo)
    end

    test "arm 2: starved AND masked — green forever, so :high" do
      repo =
        create_repo_with_workflow("""
        name: Steward
        permissions:
          contents: read
        jobs:
          record:
            runs-on: ubuntu-latest
            steps:
              - run: git push origin HEAD 2>/dev/null || echo "::warning::could not push"
        """)

      [f] = WorkflowHardening.wh013_permission_starved_write(repo)
      assert f.rule == "WH013"
      assert f.severity == :high
      assert f.fix_recipe == "grant-contents-write-to-writing-job-and-unmask"
      File.rm_rf!(repo)
    end

    test "arm 3: restoring the grant clears the finding" do
      repo =
        create_repo_with_workflow("""
        name: Steward
        permissions:
          contents: read
        jobs:
          record:
            runs-on: ubuntu-latest
            permissions:
              contents: write
            steps:
              - run: git push origin HEAD 2>/dev/null || echo "::warning::could not push"
        """)

      assert [] = WorkflowHardening.wh013_permission_starved_write(repo)
      File.rm_rf!(repo)
    end

    test "arm 4: starved but UNMASKED still fires — the job will simply fail" do
      repo =
        create_repo_with_workflow("""
        name: Steward
        permissions:
          contents: read
        jobs:
          record:
            runs-on: ubuntu-latest
            steps:
              - run: git push origin HEAD
        """)

      [f] = WorkflowHardening.wh013_permission_starved_write(repo)
      assert f.severity == :high
      assert f.fix_recipe == "grant-contents-write-to-writing-job"
      File.rm_rf!(repo)
    end

    test "a workflow that performs no write is never starved" do
      repo =
        create_repo_with_workflow("""
        name: CI
        permissions:
          contents: read
        jobs:
          test:
            runs-on: ubuntu-latest
            steps:
              - run: mix test
        """)

      assert [] = WorkflowHardening.wh013_permission_starved_write(repo)
      File.rm_rf!(repo)
    end

    test "write-all counts as a grant" do
      repo =
        create_repo_with_workflow("""
        name: Release
        permissions: write-all
        jobs:
          publish:
            steps:
              - run: git push origin HEAD
        """)

      assert [] = WorkflowHardening.wh013_permission_starved_write(repo)
      File.rm_rf!(repo)
    end

    test "masked_write?/1 recognises the three masks and nothing else" do
      assert WorkflowHardening.masked_write?("  run: git push origin HEAD 2>/dev/null\n")
      assert WorkflowHardening.masked_write?("  run: git commit -m x || true\n")
      assert WorkflowHardening.masked_write?("  run: gh pr create -t x || echo none\n")
      refute WorkflowHardening.masked_write?("  run: git push origin HEAD\n")
    end
  end

  describe "wh013_permission_starved_write/1 — writes with their own credential" do
    test "a PAT clone of another repo with an unmasked push is not starved (estate-rescan)" do
      repo =
        create_repo_with_workflow("""
        name: Rescan
        permissions:
          contents: read
        jobs:
          rescan:
            runs-on: ubuntu-latest
            steps:
              - name: Publish
                env:
                  GH_TOKEN: ${{ secrets.HYPATIA_DISPATCH_PAT }}
                run: |
                  git clone "https://x-access-token:${GH_TOKEN}@github.com/o/data.git" d
                  cd d && git commit -m scan && git push origin HEAD:refs/heads/b
                  gh pr create --repo o/data --head b --title scan --body x
        """)

      assert [] = WorkflowHardening.wh013_permission_starved_write(repo)
      File.rm_rf!(repo)
    end

    test "a PAT checkout with a masked push reports the mask at :warn, not starvation" do
      repo =
        create_repo_with_workflow("""
        name: Steward
        permissions:
          contents: read
        jobs:
          record:
            runs-on: ubuntu-latest
            steps:
              - uses: actions/checkout@v7.0.1
                with:
                  token: ${{ secrets.FARM_PAT }}
              - run: git push origin HEAD 2>/dev/null || echo "::warning::could not push"
        """)

      [f] = WorkflowHardening.wh013_permission_starved_write(repo)
      assert f.severity == :warn
      assert f.fix_recipe == "unmask-credentialed-write"
      File.rm_rf!(repo)
    end

    test "secrets.GITHUB_TOKEN is not an own credential — still starved" do
      repo =
        create_repo_with_workflow("""
        name: Steward
        permissions:
          contents: read
        jobs:
          record:
            runs-on: ubuntu-latest
            steps:
              - uses: actions/checkout@v7.0.1
                with:
                  token: ${{ secrets.GITHUB_TOKEN }}
              - run: git push origin HEAD
        """)

      [f] = WorkflowHardening.wh013_permission_starved_write(repo)
      assert f.severity == :high
      assert f.fix_recipe == "grant-contents-write-to-writing-job"
      File.rm_rf!(repo)
    end

    test "a PAT in one job does not excuse a GITHUB_TOKEN push in another" do
      repo =
        create_repo_with_workflow("""
        name: Mixed
        permissions:
          contents: read
        jobs:
          dispatch:
            runs-on: ubuntu-latest
            steps:
              - env:
                  GH_TOKEN: ${{ secrets.FARM_PAT }}
                run: gh pr create --repo o/farm --title x --body y
          record:
            runs-on: ubuntu-latest
            steps:
              - run: git push origin HEAD 2>/dev/null || true
        """)

      [f] = WorkflowHardening.wh013_permission_starved_write(repo)
      assert f.severity == :high
      assert f.fix_recipe == "grant-contents-write-to-writing-job-and-unmask"
      File.rm_rf!(repo)
    end

    test "own_credential_job?/1 accepts PATs and app tokens, nothing else" do
      assert WorkflowHardening.own_credential_job?("          token: ${{ secrets.FARM_PAT }}")
      assert WorkflowHardening.own_credential_job?(~s(  GH_TOKEN: "${{ secrets.X_PAT }}"))

      assert WorkflowHardening.own_credential_job?(
               "  GITHUB_TOKEN: ${{ steps.app.outputs.token }}"
             )

      refute WorkflowHardening.own_credential_job?("          token: ${{ secrets.GITHUB_TOKEN }}")
      refute WorkflowHardening.own_credential_job?("  GH_TOKEN: ${{ github.token }}")
      refute WorkflowHardening.own_credential_job?("  # token: ${{ secrets.FARM_PAT }}")
      assert WorkflowHardening.own_credential_job?("  GH_TOKEN: ${{ secrets['RELEASE_PAT'] }}")
      refute WorkflowHardening.own_credential_job?(~s(  GH_TOKEN: ${{ secrets["GITHUB_TOKEN"] }}))
    end

    test "a commented `jobs:` header still splits jobs, so one PAT cannot excuse another job" do
      repo =
        create_repo_with_workflow("""
        name: Mixed
        permissions:
          contents: read
        jobs: # dispatch and record
          dispatch:
            runs-on: ubuntu-latest
            steps:
              - env:
                  GH_TOKEN: ${{ secrets.FARM_PAT }}
                run: gh pr create --repo o/farm --title x --body y
          record:
            runs-on: ubuntu-latest
            steps:
              - run: git push origin HEAD
        """)

      assert [%{severity: :high}] = WorkflowHardening.wh013_permission_starved_write(repo)
      File.rm_rf!(repo)
    end

    test "a workflow-level env credential covers every job" do
      repo =
        create_repo_with_workflow("""
        name: Release
        permissions:
          contents: read
        env:
          GH_TOKEN: ${{ secrets.RELEASE_PAT }}
        jobs:
          publish:
            runs-on: ubuntu-latest
            steps:
              - run: gh release create v1 dist/*
        """)

      assert [] = WorkflowHardening.wh013_permission_starved_write(repo)
      File.rm_rf!(repo)
    end

    test "a comment between jobs does not hide the later jobs" do
      repo =
        create_repo_with_workflow("""
        name: CI
        permissions:
          contents: read
        jobs:
          test:
            runs-on: ubuntu-latest
            steps:
              - run: mix test
          # Publish
          publish:
            runs-on: ubuntu-latest
            steps:
              - run: git push origin HEAD
        """)

      assert [%{severity: :high}] = WorkflowHardening.wh013_permission_starved_write(repo)
      File.rm_rf!(repo)
    end

    test "continue-on-error on a credentialed write counts as masked" do
      repo =
        create_repo_with_workflow("""
        name: Release
        permissions:
          contents: read
        jobs:
          publish:
            runs-on: ubuntu-latest
            steps:
              - continue-on-error: true
                env:
                  GH_TOKEN: ${{ secrets.RELEASE_PAT }}
                run: gh release create v1 dist/*
        """)

      assert [%{fix_recipe: "unmask-credentialed-write"}] =
               WorkflowHardening.wh013_permission_starved_write(repo)

      File.rm_rf!(repo)
    end

    test "continue-on-error under a commented `steps:` key is found, and named in the reason" do
      repo =
        create_repo_with_workflow("""
        name: Release
        permissions:
          contents: read
        jobs:
          publish:
            runs-on: ubuntu-latest
            steps: # publication steps
              - continue-on-error: true
                env:
                  GH_TOKEN: ${{ secrets.RELEASE_PAT }}
                run: gh release create v1 dist/*
        """)

      assert [%{fix_recipe: "unmask-credentialed-write", reason: reason, detail: %{fix: fix}}] =
               WorkflowHardening.wh013_permission_starved_write(repo)

      assert reason =~ "continue-on-error"
      assert fix =~ "continue-on-error"
      File.rm_rf!(repo)
    end

    test "continue-on-error on a sibling step does not mask another step's write" do
      repo =
        create_repo_with_workflow("""
        name: Release
        permissions:
          contents: read
        jobs:
          publish:
            runs-on: ubuntu-latest
            steps:
              - name: optional lint
                continue-on-error: true
                run: make lint
              - env:
                  GH_TOKEN: ${{ secrets.RELEASE_PAT }}
                run: gh release create v1 dist/*
        """)

      assert [] = WorkflowHardening.wh013_permission_starved_write(repo)
      File.rm_rf!(repo)
    end

    test "a comment between jobs is not read as part of the job above it" do
      repo =
        create_repo_with_workflow("""
        name: CI
        permissions:
          contents: read
        jobs:
          test:
            runs-on: ubuntu-latest
            steps:
              - run: mix test
          # The publisher used to git push origin main; it now lives in release.yml.
        """)

      assert [] = WorkflowHardening.wh013_permission_starved_write(repo)
      File.rm_rf!(repo)
    end

    test "an indented comment after the last job is not read as part of it" do
      repo =
        create_repo_with_workflow("""
        name: CI
        permissions:
          contents: read
        jobs:
          test:
            runs-on: ubuntu-latest
            steps:
              - run: mix test
              # The publisher used to git push origin main; it now lives in release.yml.
        """)

      assert [] = WorkflowHardening.wh013_permission_starved_write(repo)
      File.rm_rf!(repo)
    end

    test "continue-on-error inside a step's run script is not the step's flag" do
      repo =
        create_repo_with_workflow("""
        name: Release
        permissions:
          contents: read
        jobs:
          publish:
            runs-on: ubuntu-latest
            steps:
              - env:
                  GH_TOKEN: ${{ secrets.RELEASE_PAT }}
                run: |
                  cat > generated.yml <<'YML'
                  continue-on-error: true
                  YML
                  gh release create v1 generated.yml
        """)

      assert [] = WorkflowHardening.wh013_permission_starved_write(repo)
      File.rm_rf!(repo)
    end

    test "continue-on-error on a step opened by a bare `-` counts as masked" do
      repo =
        create_repo_with_workflow("""
        name: Release
        permissions:
          contents: read
        jobs:
          publish:
            runs-on: ubuntu-latest
            steps:
              -
                continue-on-error: true
                env:
                  GH_TOKEN: ${{ secrets.RELEASE_PAT }}
                run: gh release create v1 dist/*
        """)

      assert [%{fix_recipe: "unmask-credentialed-write"}] =
               WorkflowHardening.wh013_permission_starved_write(repo)

      File.rm_rf!(repo)
    end

    test "an anchor on the `jobs` key does not hide a step's continue-on-error" do
      repo =
        create_repo_with_workflow("""
        name: Release
        permissions:
          contents: read
        jobs: &all_jobs
          publish:
            runs-on: ubuntu-latest
            steps:
              - continue-on-error: true
                run: git push origin HEAD
        """)

      assert [%{fix_recipe: "grant-contents-write-to-writing-job-and-unmask"}] =
               WorkflowHardening.wh013_permission_starved_write(repo)

      File.rm_rf!(repo)
    end

    test "a quoted top-level `jobs` key still bounds the workflow preamble" do
      # One job's PAT must not make the other job's GITHUB_TOKEN push look
      # credentialed just because the `jobs` key is quoted.
      for key <- [~s("jobs"), "'jobs'"] do
        repo =
          create_repo_with_workflow("""
          name: Release
          permissions:
            contents: read
          #{key}:
            notes:
              runs-on: ubuntu-latest
              steps:
                - env:
                    GH_TOKEN: ${{ secrets.RELEASE_PAT }}
                  run: gh release create v1 dist/*
            publish:
              runs-on: ubuntu-latest
              steps:
                - run: git push origin HEAD
          """)

        assert [%{severity: :high, fix_recipe: "grant-contents-write-to-writing-job"}] =
                 WorkflowHardening.wh013_permission_starved_write(repo)

        File.rm_rf!(repo)
      end
    end

    # The three step shapes Codex reported on #950 (YAML allows all three).

    test "a `steps:` line inside an earlier step's run script does not hide the real steps" do
      repo =
        create_repo_with_workflow("""
        name: Release
        permissions:
          contents: read
        jobs:
          publish:
            runs-on: ubuntu-latest
            steps:
              - run: |
                  cat > generated.yml <<'YML'
                  jobs:
                    x:
                      steps:
                        - run: echo hi
                  YML
              - continue-on-error: true
                env:
                  GH_TOKEN: ${{ secrets.RELEASE_PAT }}
                run: gh release create v1 generated.yml
        """)

      assert [%{fix_recipe: "unmask-credentialed-write"}] =
               WorkflowHardening.wh013_permission_starved_write(repo)

      File.rm_rf!(repo)
    end

    test "continue-on-error on an indentless steps: item counts as masked" do
      repo =
        create_repo_with_workflow("""
        name: Release
        permissions:
          contents: read
        jobs:
          publish:
            runs-on: ubuntu-latest
            steps:
            - continue-on-error: true
              env:
                GH_TOKEN: ${{ secrets.RELEASE_PAT }}
              run: gh release create v1 dist/*
        """)

      assert [%{fix_recipe: "unmask-credentialed-write"}] =
               WorkflowHardening.wh013_permission_starved_write(repo)

      File.rm_rf!(repo)
    end

    test "in an indentless steps: sequence, a sibling's continue-on-error still does not mask" do
      repo =
        create_repo_with_workflow("""
        name: Release
        permissions:
          contents: read
        jobs:
          publish:
            runs-on: ubuntu-latest
            steps:
            - name: optional lint
              continue-on-error: true
              run: make lint
            - env:
                GH_TOKEN: ${{ secrets.RELEASE_PAT }}
              run: gh release create v1 dist/*
        """)

      assert [] = WorkflowHardening.wh013_permission_starved_write(repo)
      File.rm_rf!(repo)
    end

    test "continue-on-error on a step opened by `-` and a comment counts as masked" do
      repo =
        create_repo_with_workflow("""
        name: Release
        permissions:
          contents: read
        jobs:
          publish:
            runs-on: ubuntu-latest
            steps:
              -     # publication step
                continue-on-error: true
                env:
                  GH_TOKEN: ${{ secrets.RELEASE_PAT }}
                run: gh release create v1 dist/*
        """)

      assert [%{fix_recipe: "unmask-credentialed-write"}] =
               WorkflowHardening.wh013_permission_starved_write(repo)

      File.rm_rf!(repo)
    end

    test "a job-level continue-on-error is a deliberate setting, not a mask" do
      repo =
        create_repo_with_workflow("""
        name: Backup
        permissions:
          contents: read
        jobs:
          mirror:
            runs-on: ubuntu-latest
            continue-on-error: true
            steps:
              - env:
                  GH_TOKEN: ${{ secrets.BACKUP_PAT }}
                run: git push backup HEAD:refs/heads/main && gh pr create --repo o/b --title x --body y
        """)

      assert [] = WorkflowHardening.wh013_permission_starved_write(repo)
      File.rm_rf!(repo)
    end

    test "a masked credentialed gh release is reported" do
      repo =
        create_repo_with_workflow("""
        name: Release
        permissions:
          contents: read
        jobs:
          publish:
            runs-on: ubuntu-latest
            steps:
              - env:
                  GH_TOKEN: ${{ secrets.RELEASE_PAT }}
                run: gh release create v1 dist/* || true
        """)

      assert [%{fix_recipe: "unmask-credentialed-write"}] =
               WorkflowHardening.wh013_permission_starved_write(repo)

      File.rm_rf!(repo)
    end
  end

  # ─── WH014 ──────────────────────────────────────────────────────────
  #
  # Regression floor for the alert-DELETION shape measured 2026-09-14 on
  # hyperpolymath/academic-workflow-suite: a masked scanner plus an
  # unconditional SARIF upload auto-closed 84 real code-scanning alerts
  # while every run reported success. Positive fixtures below expose the
  # report conversion path; they do not infer an external script's I/O.

  describe "standards#943 precision — mirror pushes and reusable callers" do
    test "WH013 is silent when every push targets a foreign-forge remote" do
      repo =
        create_repo_with_workflow("""
        name: Mirror
        permissions:
          contents: read
        jobs:
          gitlab:
            runs-on: ubuntu-latest
            timeout-minutes: 10
            steps:
              - run: |
                  git remote add gitlab "git@gitlab.com:hyperpolymath/x.git"
                  git push --force gitlab main
                  git push -u backup --tags
        """)

      assert [] = WorkflowHardening.wh013_permission_starved_write(repo)
      File.rm_rf!(repo)
    end

    test "WH013 still fires when an origin push rides alongside a mirror push" do
      repo =
        create_repo_with_workflow("""
        name: Mixed
        permissions:
          contents: read
        jobs:
          sync:
            runs-on: ubuntu-latest
            steps:
              - run: git push gitlab main && git push origin main
        """)

      assert [%{rule: "WH013"}] = WorkflowHardening.wh013_permission_starved_write(repo)
      File.rm_rf!(repo)
    end

    test "strip_foreign_pushes/1 keeps bare, origin and variable-remote pushes" do
      assert WorkflowHardening.performs_contents_write?("run: git push")
      assert WorkflowHardening.performs_contents_write?("run: git push --force origin HEAD")
      assert WorkflowHardening.performs_contents_write?(~s(run: git push "$REMOTE" main))
      refute WorkflowHardening.performs_contents_write?("run: git push --mirror codeberg")
    end

    test "WH006 skips a job-level reusable-workflow caller, not a job with step uses" do
      repo =
        create_repo_with_workflow("""
        name: CodeQL
        jobs:
          analyze-js:
            uses: ./.github/workflows/codeql-reusable.yml
            with:
              language: javascript
          build:
            runs-on: ubuntu-latest
            steps:
              - name: checkout
                uses: actions/checkout@v4
        """)

      assert [%{rule: "WH006", detail: %{job: "build"}}] =
               WorkflowHardening.wh006_missing_job_timeout(repo)

      File.rm_rf!(repo)
    end
  end

  defp wh014_repo(script) do
    body = script |> String.split("\n") |> Enum.map_join("\n", &("          " <> &1))

    create_repo_with_workflow(
      "jobs:\n  scan:\n    runs-on: ubuntu-latest\n    steps:\n      - run: |\n" <>
        body <>
        "\n      - uses: github/codeql-action/upload-sarif@v4\n" <>
        "        with:\n          sarif_file: out.sarif\n"
    )
  end

  describe "wh014_masked_scanner_upload/1" do
    test "a diagnostic count in another job cannot qualify a SARIF mask" do
      repo =
        create_repo_with_workflow("""
        jobs:
          diagnostics:
            runs-on: ubuntu-latest
            steps:
              - run: |
                  COUNT=$(git rev-list --count HEAD 2>/dev/null || echo 0)
                  test "$COUNT" -gt 0
          security:
            runs-on: ubuntu-latest
            steps:
              - run: trivy fs --format sarif --output results.sarif .
              - uses: github/codeql-action/upload-sarif@v4
                with:
                  sarif_file: results.sarif
        """)

      on_exit(fn -> File.rm_rf!(repo) end)
      assert [] = WorkflowHardening.wh014_masked_scanner_upload(repo)
    end

    test "a same-job diagnostic git count is not a masked JSON findings count" do
      repo =
        create_repo_with_workflow("""
        jobs:
          security:
            runs-on: ubuntu-latest
            steps:
              - run: |
                  COUNT=$(git rev-list --count HEAD 2>/dev/null || echo 0)
                  test "$COUNT" -gt 0
                  trivy fs --format sarif --output results.sarif .
              - uses: github/codeql-action/upload-sarif@v4
                with:
                  sarif_file: results.sarif
        """)

      on_exit(fn -> File.rm_rf!(repo) end)
      assert [] = WorkflowHardening.wh014_masked_scanner_upload(repo)
    end

    test "an unrelated masked JSON job does not acquire another job's SARIF upload" do
      repo =
        create_repo_with_workflow("""
        jobs:
          diagnostics:
            runs-on: ubuntu-latest
            steps:
              - run: |
                  COUNT=$(jq '. | length' statistics.json || echo 0)
          security:
            runs-on: ubuntu-latest
            steps:
              - run: trivy fs --format sarif --output results.sarif .
              - uses: github/codeql-action/upload-sarif@v4
        """)

      on_exit(fn -> File.rm_rf!(repo) end)
      assert [] = WorkflowHardening.wh014_masked_scanner_upload(repo)
    end

    test "fires on mask plus a visible conversion and upload with no findings assertion" do
      repo =
        create_repo_with_workflow("""
        name: Scan
        on: [push]
        jobs:
          scan:
            runs-on: ubuntu-latest
            steps:
              - run: |
                  hypatia scan . --exit-zero > hypatia-findings.json || true
                  COUNT=$(jq '. | length' hypatia-findings.json 2>/dev/null || echo 0)
                  jq '{version: "2.1.0", runs: [{tool: {driver: {name: "fixture"}}, results: .}]}' hypatia-findings.json > hypatia.sarif
              - uses: github/codeql-action/upload-sarif@v4.32.6
                with:
                  sarif_file: hypatia.sarif
                  category: hypatia
        """)

      assert [finding] = WorkflowHardening.wh014_masked_scanner_upload(repo)
      assert finding.rule == "WH014"
      assert finding.severity == :high
      assert finding.fix_recipe == "assert-findings-before-sarif-upload"
      File.rm_rf!(repo)
    end

    test "a non-empty findings assertion cannot certify a masked scan completed" do
      repo =
        create_repo_with_workflow("""
        name: Scan
        on: [push]
        jobs:
          scan:
            runs-on: ubuntu-latest
            steps:
              - run: |
                  hypatia scan . --exit-zero > hypatia-findings.json || true
                  jq -e 'type == "array" and length > 0' hypatia-findings.json
                  jq '{version: "2.1.0", runs: [{tool: {driver: {name: "fixture"}}, results: .}]}' hypatia-findings.json > hypatia.sarif
              - uses: github/codeql-action/upload-sarif@v4.32.6
                with:
                  sarif_file: hypatia.sarif
        """)

      on_exit(fn -> File.rm_rf!(repo) end)
      assert [%{rule: "WH014"}] = WorkflowHardening.wh014_masked_scanner_upload(repo)
    end

    test "an unrelated jq assertion cannot hide malformed findings becoming zero" do
      repo =
        create_repo_with_workflow("""
        name: Scan
        jobs:
          scan:
            runs-on: ubuntu-latest
            steps:
              - run: |
                  printf 'not-json' > findings.json
                  COUNT=$(jq '. | length' findings.json 2>/dev/null || echo 0)
                  jq -e '.enabled' unrelated-settings.json
                  jq '{version: "2.1.0", runs: [{tool: {driver: {name: "fixture"}}, results: .}]}' findings.json > out.sarif
              - uses: github/codeql-action/upload-sarif@v4.32.6
                with:
                  sarif_file: out.sarif
        """)

      on_exit(fn -> File.rm_rf!(repo) end)
      assert [%{rule: "WH014"}] = WorkflowHardening.wh014_masked_scanner_upload(repo)
    end

    test "an empty array from a failed scan stays unsafe even when its shape validates" do
      repo =
        create_repo_with_workflow("""
        name: Scan
        jobs:
          scan:
            runs-on: ubuntu-latest
            steps:
              - run: |
                  (printf '[]'; exit 2) > findings.json || true
                  jq -e 'type == "array"' findings.json
                  jq '{version: "2.1.0", runs: [{tool: {driver: {name: "fixture"}}, results: .}]}' findings.json > out.sarif
              - uses: github/codeql-action/upload-sarif@v4.32.6
                with:
                  sarif_file: out.sarif
        """)

      on_exit(fn -> File.rm_rf!(repo) end)
      assert [%{rule: "WH014"}] = WorkflowHardening.wh014_masked_scanner_upload(repo)
    end

    test "unmasked empty and non-empty inputs do not require a minimum finding count" do
      for report <- ["[]", ~s([{"rule_id":"real-finding-fixture"}])] do
        repo =
          create_repo_with_workflow("""
          name: Scan
          jobs:
            scan:
              runs-on: ubuntu-latest
              steps:
                - run: |
                    set -euo pipefail
                    printf '%s' '#{report}' > findings.json
                    jq -e 'type == "array"' findings.json
                    jq '{version: "2.1.0", runs: [{tool: {driver: {name: "fixture"}}, results: .}]}' findings.json > out.sarif
                - uses: github/codeql-action/upload-sarif@v4.32.6
                  with:
                    sarif_file: out.sarif
          """)

        on_exit(fn -> File.rm_rf!(repo) end)
        assert [] = WorkflowHardening.wh014_masked_scanner_upload(repo)
      end
    end

    test "explicit findings exit handling preserves results while rejecting scan errors" do
      repo =
        create_repo_with_workflow("""
        name: Scan
        jobs:
          scan:
            runs-on: ubuntu-latest
            steps:
              - run: |
                  set -euo pipefail
                  scan_status=0
                  hypatia scan . > findings.json || scan_status=$?
                  case "$scan_status" in
                    0|1) ;;
                    *) exit "$scan_status" ;;
                  esac
                  jq -e 'type == "array"' findings.json
                  jq '{version: "2.1.0", runs: [{tool: {driver: {name: "fixture"}}, results: .}]}' findings.json > out.sarif
              - uses: github/codeql-action/upload-sarif@v4.32.6
                with:
                  sarif_file: out.sarif
        """)

      on_exit(fn -> File.rm_rf!(repo) end)
      assert [] = WorkflowHardening.wh014_masked_scanner_upload(repo)
    end

    test "does not fire once the mask is removed" do
      repo =
        create_repo_with_workflow("""
        name: Scan
        on: [push]
        jobs:
          scan:
            runs-on: ubuntu-latest
            steps:
              - run: |
                  set -euo pipefail
                  hypatia scan . --exit-zero > hypatia-findings.json
                  jq '{version: "2.1.0", runs: [{tool: {driver: {name: "fixture"}}, results: .}]}' hypatia-findings.json > hypatia.sarif
              - uses: github/codeql-action/upload-sarif@v4.32.6
                with:
                  sarif_file: hypatia.sarif
        """)

      assert [] = WorkflowHardening.wh014_masked_scanner_upload(repo)
      File.rm_rf!(repo)
    end

    test "does not fire on a masked scanner that never uploads SARIF" do
      # Masking without an upload cannot delete an alert: GitHub only
      # reconciles against an analysis that was actually submitted.
      repo =
        create_repo_with_workflow("""
        name: Advisory
        on: [push]
        jobs:
          scan:
            runs-on: ubuntu-latest
            steps:
              - run: hypatia scan . --exit-zero > hypatia-findings.json || true
        """)

      assert [] = WorkflowHardening.wh014_masked_scanner_upload(repo)
      File.rm_rf!(repo)
    end

    test "fires on the `|| echo 0` count mask alone" do
      repo =
        create_repo_with_workflow("""
        name: Scan
        on: [push]
        jobs:
          scan:
            runs-on: ubuntu-latest
            steps:
              - run: |
                  COUNT=$(jq '. | length' findings.json 2>/dev/null || echo 0)
                  jq '{version: "2.1.0", runs: [{tool: {driver: {name: "fixture"}}, results: .}]}' findings.json > out.sarif
              - uses: github/codeql-action/upload-sarif@v4.32.6
                with:
                  sarif_file: out.sarif
        """)

      assert [%{rule: "WH014"}] = WorkflowHardening.wh014_masked_scanner_upload(repo)
      File.rm_rf!(repo)
    end

    test "unrelated same-job JSON masks do not qualify another report's upload" do
      for mask <- [
            "COUNT=$(jq 'length' optional-metadata.json || echo 0)",
            "optional-tool > optional-metadata.json || true"
          ] do
        repo =
          wh014_repo(
            mask <>
              "\njq '.' optional-metadata.json > optional-normalized.json" <>
              "\ncp optional-normalized.json optional-copy.json" <>
              "\nhypatia scan . > findings.json" <>
              "\njq '.' findings.json > normalized.json" <>
              "\njq '{runs: [{results: .}]}' normalized.json > out.sarif"
          )

        on_exit(fn -> File.rm_rf!(repo) end)
        assert [] = WorkflowHardening.wh014_masked_scanner_upload(repo)
      end
    end

    test "continued jq commands and substitutions retain their zero fallback" do
      for script <- [
            ~S"""
            hypatia scan . > findings.json
            COUNT=$(jq \
              'length' findings.json 2>/dev/null ||
              echo 0)
            jq '{runs: [{results: .}]}' findings.json > out.sarif
            """,
            ~S"""
            hypatia scan . > findings.json
            COUNT="$(jq 'length' \
              findings.json || echo 0)"
            jq '{runs: [{results: .}]}' findings.json > out.sarif
            """,
            ~S"""
            hypatia scan . > findings.json
            COUNT=$(cat findings.json | jq 'length' || echo 0)
            jq '{runs: [{results: .}]}' findings.json > out.sarif
            """,
            ~S"""
            hypatia scan . > findings.json
            COUNT=$(jq 'length' < findings.json || echo 0)
            jq '{runs: [{results: .}]}' findings.json > out.sarif
            """
          ] do
        repo = wh014_repo(script)
        on_exit(fn -> File.rm_rf!(repo) end)

        assert [%{rule: "WH014", action: :report, detail: %{jobs: ["scan"]}}] =
                 WorkflowHardening.wh014_masked_scanner_upload(repo)
      end
    end

    test "quoted and commented mask examples are data, including quoted jq arguments" do
      repo =
        wh014_repo(~S"""
        hypatia scan . > findings.json
        echo "jq 'length' findings.json || echo 0"
        printf '%s\n' "$$(jq 'length' findings.json || echo 0)"
        printf '%s\n' 'hypatia scan . > findings.json || true'
        # COUNT=$(jq 'length' findings.json || echo 0)
        jq -e 'type == "array"' findings.json # || echo 0
        jq --arg note '|| echo 0' '.' findings.json > normalized.json
        jq '{runs: [{results: .}]}' normalized.json > out.sarif
        """)

      on_exit(fn -> File.rm_rf!(repo) end)
      assert [] = WorkflowHardening.wh014_masked_scanner_upload(repo)
    end

    test "independent commands do not acquire an earlier jq command's fallback" do
      for separator <- ["\n", "; ", " & "] do
        repo =
          wh014_repo(
            "hypatia scan . > findings.json\njq 'length' findings.json" <>
              separator <>
              "false || echo 0\njq '{runs: [{results: .}]}' findings.json > out.sarif"
          )

        on_exit(fn -> File.rm_rf!(repo) end)
        assert [] = WorkflowHardening.wh014_masked_scanner_upload(repo)
      end
    end

    test "literal report flow crosses conversions, pipes, copies and later steps" do
      repo =
        create_repo_with_workflow(~S"""
        jobs:
          scan:
            runs-on: ubuntu-latest
            steps:
              - run: |
                  hypatia scan . > ./findings.json || true
                  jq '.' findings.json > normalized.json
              - run: |
                  cat normalized.json | jq '{runs: [{results: .}]}' > generated.sarif
                  cp generated.sarif copied.sarif
                  mv copied.sarif out.sarif
              - uses: github/codeql-action/upload-sarif@v4
                with:
                  sarif_file: "./out.sarif"
        """)

      on_exit(fn -> File.rm_rf!(repo) end)
      assert [%{rule: "WH014"}] = WorkflowHardening.wh014_masked_scanner_upload(repo)
    end

    test "a slurpfile conversion exposes its literal report input" do
      repo =
        wh014_repo(~S"""
        COUNT=$(jq 'length' findings.json || echo 0)
        jq -n --slurpfile data findings.json '{runs: [{results: $data[0]}]}' > out.sarif
        """)

      on_exit(fn -> File.rm_rf!(repo) end)
      assert [%{rule: "WH014"}] = WorkflowHardening.wh014_masked_scanner_upload(repo)
    end

    test "a known overwrite replaces the earlier report relationship" do
      repo =
        wh014_repo(~S"""
        hypatia scan . > findings.json || true
        jq '{runs: [{results: .}]}' findings.json > out.sarif
        other-scanner > fresh.json
        jq '{runs: [{results: .}]}' fresh.json > out.sarif
        """)

      on_exit(fn -> File.rm_rf!(repo) end)
      assert [] = WorkflowHardening.wh014_masked_scanner_upload(repo)
    end

    test "a mask after the upload cannot qualify an earlier upload" do
      repo =
        create_repo_with_workflow(~S"""
        jobs:
          scan:
            runs-on: ubuntu-latest
            steps:
              - uses: github/codeql-action/upload-sarif@v4
                with:
                  sarif_file: out.sarif
              - run: |
                  hypatia scan . > findings.json || true
                  jq '{runs: [{results: .}]}' findings.json > out.sarif
        """)

      on_exit(fn -> File.rm_rf!(repo) end)
      assert [] = WorkflowHardening.wh014_masked_scanner_upload(repo)
    end

    test "a quoted `steps` key bounds the job preamble, as an unquoted one does" do
      # A step-level working-directory must not be read as the job default
      # just because the job's `steps` key is quoted.
      for key <- ["steps", ~s("steps"), "'steps'"] do
        repo =
          create_repo_with_workflow("""
          jobs:
            scan:
              runs-on: ubuntu-latest
              #{key}:
                - name: prepare
                  working-directory: docs
                  run: echo prepare
                - run: |
                    hypatia scan . > findings.json || true
                    jq '{runs: [{results: .}]}' findings.json > out.sarif
                - uses: github/codeql-action/upload-sarif@v4
                  with:
                    sarif_file: out.sarif
          """)

        on_exit(fn -> File.rm_rf!(repo) end)
        assert [%{rule: "WH014"}] = WorkflowHardening.wh014_masked_scanner_upload(repo), key
      end
    end

    test "literal working directories distinguish same-named report files" do
      # The jq program goes in a block scalar: as a plain scalar, its `: `
      # makes the line invalid YAML, which GitHub (and the reader) refuse.
      for {input, expected?} <- [{"findings.json", false}, {"../scanner/findings.json", true}] do
        repo =
          create_repo_with_workflow("""
          jobs:
            scan:
              runs-on: ubuntu-latest
              steps:
                - working-directory: scanner
                  run: hypatia scan . > findings.json || true
                - working-directory: render
                  run: |
                    jq '{runs: [{results: .}]}' #{input} > ../out.sarif
                - uses: github/codeql-action/upload-sarif@v4
                  with:
                    sarif_file: out.sarif
          """)

        on_exit(fn -> File.rm_rf!(repo) end)
        findings = WorkflowHardening.wh014_masked_scanner_upload(repo)
        assert Enum.all?(findings, &(&1.severity == :high))
        assert findings != [] == expected?
      end
    end

    test "an implicit external converter is unanalysed, not completion evidence" do
      repo =
        wh014_repo(~S"""
        hypatia scan . > findings.json || true
        COUNT=$(jq 'length' findings.json || echo 0)
        node write-sarif.cjs
        """)

      on_exit(fn -> File.rm_rf!(repo) end)
      assert [] = WorkflowHardening.wh014_masked_scanner_upload(repo)
    end

    test "a printed upload action is not an upload step" do
      repo =
        create_repo_with_workflow(~S"""
        jobs:
          scan:
            runs-on: ubuntu-latest
            steps:
              - run: |
                  hypatia scan . > findings.json || true
                  jq '{runs: [{results: .}]}' findings.json > out.sarif
                  echo 'uses: github/codeql-action/upload-sarif@v4'
                  echo 'sarif_file: out.sarif'
        """)

      on_exit(fn -> File.rm_rf!(repo) end)
      assert [] = WorkflowHardening.wh014_masked_scanner_upload(repo)
    end

    test "fd duplication preserves scanner and count fallback association" do
      for redirect <- ["2>&1", ">&2", "<&0"],
          mask <- [:scanner, :count] do
        command =
          case mask do
            :scanner ->
              "hypatia scan . > findings.json #{redirect} || true"

            :count ->
              "hypatia scan . > findings.json\n" <>
                "COUNT=$(jq 'length' findings.json #{redirect} || echo 0)"
          end

        repo = wh014_repo(command <> "\njq '{runs: [{results: .}]}' findings.json > out.sarif")

        on_exit(fn -> File.rm_rf!(repo) end)
        assert [%{rule: "WH014"}] = WorkflowHardening.wh014_masked_scanner_upload(repo)
      end
    end

    test "fd duplication does not absorb a real background or separate command" do
      for command <- [
            "hypatia scan . > findings.json 2>&1 & false || true",
            "hypatia scan . > findings.json 2>&1; false || true",
            "hypatia scan . > findings.json\n" <>
              "jq 'length' findings.json 2>&1 & false || echo 0",
            "hypatia scan . > findings.json\n" <>
              "jq 'length' findings.json <&0\nfalse || echo 0"
          ] do
        repo = wh014_repo(command <> "\njq '{runs: [{results: .}]}' findings.json > out.sarif")

        on_exit(fn -> File.rm_rf!(repo) end)
        assert [] = WorkflowHardening.wh014_masked_scanner_upload(repo)
      end
    end

    test "bare-dash upload steps use the body's key column" do
      for marker <- ["-", "-   ", "- # literal upload"],
          named? <- [false, true],
          report <- ["out.sarif", "unrelated.sarif"] do
        name = if named?, do: "        name: Upload report\n", else: ""

        workflow =
          "jobs:\n  scan:\n    runs-on: ubuntu-latest\n    steps:\n" <>
            "      - run: |\n" <>
            "          scanner > findings.json || true\n" <>
            "          jq '.' findings.json > out.sarif\n" <>
            "      #{marker}\n" <>
            "        # The first real mapping entry establishes indentation.\n" <>
            name <>
            "        uses: github/codeql-action/upload-sarif@v4\n" <>
            "        with:\n          sarif_file: #{report}\n"

        repo = create_repo_with_workflow(workflow)
        on_exit(fn -> File.rm_rf!(repo) end)
        findings = WorkflowHardening.wh014_masked_scanner_upload(repo)
        assert findings != [] == (report == "out.sarif")
      end
    end

    test "bare-dash scalar content cannot masquerade as upload mapping keys" do
      repo =
        create_repo_with_workflow(~S"""
        jobs:
          scan:
            runs-on: ubuntu-latest
            steps:
              -
                run: |
                  scanner > findings.json || true
                  jq '.' findings.json > out.sarif
                  uses: github/codeql-action/upload-sarif@v4
                  with:
                    sarif_file: out.sarif
        """)

      on_exit(fn -> File.rm_rf!(repo) end)
      assert [] = WorkflowHardening.wh014_masked_scanner_upload(repo)
    end

    test "masked direct SARIF output reaches its literal upload" do
      for script <- [
            "scanner --format sarif > out.sarif || true",
            "scanner --format sarif > out.sarif 2>&1 || true"
          ] do
        repo = wh014_repo(script)
        on_exit(fn -> File.rm_rf!(repo) end)
        assert [%{rule: "WH014"}] = WorkflowHardening.wh014_masked_scanner_upload(repo)
      end
    end

    test "direct SARIF masks retain unrelated-output and overwrite boundaries" do
      for script <- [
            "metadata > unrelated.sarif || true\nscanner > out.sarif",
            "scanner > out.sarif || true\nscanner > out.sarif",
            "scanner > out.sarif\nfalse || true"
          ] do
        repo = wh014_repo(script)
        on_exit(fn -> File.rm_rf!(repo) end)
        assert [] = WorkflowHardening.wh014_masked_scanner_upload(repo)
      end
    end
  end

  # ─── WH013 and WH014 read the parsed model (#971) ───────────────────
  #
  # Each test below, except the refused workflow that names no write, fails
  # on the line reader the two rules used before (deleted with this change;
  # see CHANGELOG.adoc); each pins a place where it read the workflow
  # differently from YAML.

  describe "WH013 reads the parsed workflow model (#971)" do
    test "the grant check still takes workflow text, and text the reader refuses grants nothing" do
      assert WorkflowHardening.grants_contents_write_anywhere?(
               "on: push\njobs:\n  a:\n    permissions: {contents: write}\n    runs-on: x\n"
             )

      refute WorkflowHardening.grants_contents_write_anywhere?(
               "on: push\njobs:\n  a:\n    runs-on: x\n    steps:\n      - run: echo 'contents: write' > p.yml\n"
             )

      refute WorkflowHardening.grants_contents_write_anywhere?("jobs: [unclosed\n")
    end

    test "ResearchExtensions.read_workflow/1 stays callable from outside the module" do
      path =
        Path.join(
          System.tmp_dir!(),
          "wh013-read-workflow-#{System.unique_integer([:positive])}.yml"
        )

      File.write!(path, "on: push\n")
      assert Hypatia.Rules.ResearchExtensions.read_workflow(path) == "on: push\n"
      File.rm!(path)
    end

    test "a flow-style grant is a grant" do
      repo =
        create_repo_with_workflow("""
        name: Release
        permissions:
          contents: read
        jobs:
          publish:
            runs-on: ubuntu-latest
            permissions: { contents: write }
            steps:
              - run: git push origin HEAD
        """)

      on_exit(fn -> File.rm_rf!(repo) end)
      assert [] = WorkflowHardening.wh013_permission_starved_write(repo)
    end

    test "text that only looks like a grant is not one" do
      for grant <- ["contents: write", "write-all: true"] do
        repo =
          create_repo_with_workflow("""
          name: Release
          permissions:
            contents: read
          jobs:
            publish:
              runs-on: ubuntu-latest
              steps:
                - run: |
                    cat > generated.yml <<'YML'
                    permissions:
                      #{grant}
                    YML
                    git commit -am generated && git push origin HEAD
          """)

        on_exit(fn -> File.rm_rf!(repo) end)

        assert [%{severity: :high, fix_recipe: "grant-contents-write-to-writing-job"}] =
                 WorkflowHardening.wh013_permission_starved_write(repo),
               grant
      end
    end

    test "a YAML comment that names a write is not a write" do
      repo =
        create_repo_with_workflow("""
        name: CI
        permissions:
          contents: read
        jobs:
          test:
            runs-on: ubuntu-latest
            steps:
              - run: mix test # the release job used to git push origin main
        """)

      on_exit(fn -> File.rm_rf!(repo) end)
      assert [] = WorkflowHardening.wh013_permission_starved_write(repo)
    end

    test "a credential a script writes into a file is not the job's credential" do
      repo =
        create_repo_with_workflow("""
        name: Release
        permissions:
          contents: read
        jobs:
          publish:
            runs-on: ubuntu-latest
            steps:
              - run: |
                  cat > deploy.yml <<'YML'
                  GH_TOKEN: ${{ secrets.DEPLOY_PAT }}
                  YML
                  git push origin HEAD
        """)

      on_exit(fn -> File.rm_rf!(repo) end)

      assert [%{severity: :high, fix_recipe: "grant-contents-write-to-writing-job"}] =
               WorkflowHardening.wh013_permission_starved_write(repo)
    end

    test "flow-style jobs are judged per job, with their credentials and step flags" do
      # One job releases with its own PAT; the other pushes with GITHUB_TOKEN
      # from a step marked continue-on-error. Written in flow style, the line
      # reader judged the file as one body: never credentialed, never masked.
      repo =
        create_repo_with_workflow("""
        name: Release
        permissions: { contents: read }
        jobs: {
          notes: { runs-on: ubuntu-latest, steps: [
            { env: { GH_TOKEN: "${{ secrets.RELEASE_PAT }}" }, run: "gh release create v1" } ] },
          record: { runs-on: ubuntu-latest, steps: [
            { continue-on-error: true, run: "git push origin HEAD" } ] }
        }
        """)

      on_exit(fn -> File.rm_rf!(repo) end)

      assert [%{severity: :high, fix_recipe: "grant-contents-write-to-writing-job-and-unmask"}] =
               WorkflowHardening.wh013_permission_starved_write(repo)
    end

    test "a workflow-level env written after `jobs:` still covers every job" do
      repo =
        create_repo_with_workflow("""
        name: Release
        permissions:
          contents: read
        jobs:
          publish:
            runs-on: ubuntu-latest
            steps:
              - run: gh release create v1 dist/*
        env:
          GH_TOKEN: ${{ secrets.RELEASE_PAT }}
        """)

      on_exit(fn -> File.rm_rf!(repo) end)
      assert [] = WorkflowHardening.wh013_permission_starved_write(repo)
    end

    test "a writing workflow the reader refuses is reported at the error, not guessed at" do
      repo =
        create_repo_with_workflow("""
        name: Release
        x-defaults: &defaults
          runs-on: ubuntu-latest
        jobs:
          publish:
            <<: *defaults
            permissions:
              contents: write
            steps:
              - run: git push origin HEAD
        """)

      on_exit(fn -> File.rm_rf!(repo) end)

      assert [%{rule: "WH013", severity: :warn, line: 6, reason: reason}] =
               WorkflowHardening.wh013_permission_starved_write(repo)

      assert reason =~ "could not be read"
    end

    test "a refused workflow that names no write is not reported" do
      repo =
        create_repo_with_workflow("""
        x-defaults: &defaults
          runs-on: ubuntu-latest
        jobs:
          test:
            <<: *defaults
            steps:
              - run: mix test
        """)

      on_exit(fn -> File.rm_rf!(repo) end)
      assert [] = WorkflowHardening.wh013_permission_starved_write(repo)
    end
  end

  describe "WH014 reads the parsed workflow model (#971)" do
    test "a KYAML workflow is read, with its flow-style `with:`" do
      repo =
        create_repo_with_workflow("""
        {
          jobs: {
            scan: {
              "runs-on": "ubuntu-latest",
              steps: [
                {
                  run: "hypatia scan . > findings.json || true",
                },
                {
                  run: "jq '{runs: [{results: .}]}' findings.json > out.sarif",
                },
                {
                  uses: "github/codeql-action/upload-sarif@v4",
                  with: {sarif_file: "out.sarif"},
                },
              ],
            },
          },
        }
        """)

      on_exit(fn -> File.rm_rf!(repo) end)

      assert [%{rule: "WH014", severity: :high, detail: %{jobs: ["scan"]}}] =
               WorkflowHardening.wh014_masked_scanner_upload(repo)
    end

    test "a folded or quoted run script is read as its YAML value" do
      for run <- [
            ">-\n          hypatia scan . > findings.json\n          || true",
            ~s("hypatia scan . > findings.json || true"),
            "'hypatia scan . > findings.json || true'"
          ] do
        repo =
          create_repo_with_workflow("""
          jobs:
            scan:
              runs-on: ubuntu-latest
              steps:
                - run: #{run}
                - run: |
                    jq '{runs: [{results: .}]}' findings.json > out.sarif
                - uses: github/codeql-action/upload-sarif@v4
                  with:
                    sarif_file: out.sarif
          """)

        on_exit(fn -> File.rm_rf!(repo) end)

        assert [%{rule: "WH014", severity: :high}] =
                 WorkflowHardening.wh014_masked_scanner_upload(repo),
               run
      end
    end

    test "a job's defaults.run.working-directory counts wherever the key is written" do
      for {sarif_file, expected?} <- [{"out.sarif", false}, {"scanner/out.sarif", true}] do
        repo =
          create_repo_with_workflow("""
          jobs:
            scan:
              runs-on: ubuntu-latest
              steps:
                - run: hypatia scan . > findings.json || true
                - run: |
                    jq '{runs: [{results: .}]}' findings.json > out.sarif
                - uses: github/codeql-action/upload-sarif@v4
                  with:
                    sarif_file: #{sarif_file}
              defaults:
                run:
                  working-directory: scanner
          """)

        on_exit(fn -> File.rm_rf!(repo) end)
        findings = WorkflowHardening.wh014_masked_scanner_upload(repo)
        assert findings != [] == expected?, sarif_file
      end
    end

    test "a reusable workflow's `working-directory` input is not a default directory" do
      repo =
        create_repo_with_workflow("""
        on:
          workflow_call:
            inputs:
              working-directory:
                type: string
                default: .
        jobs:
          scan:
            runs-on: ubuntu-latest
            steps:
              - run: hypatia scan . > findings.json || true
              - run: |
                  jq '{runs: [{results: .}]}' findings.json > out.sarif
              - uses: github/codeql-action/upload-sarif@v4
                with:
                  sarif_file: out.sarif
        """)

      on_exit(fn -> File.rm_rf!(repo) end)
      assert [%{rule: "WH014"}] = WorkflowHardening.wh014_masked_scanner_upload(repo)
    end

    test "a step whose working directory is an expression is not followed" do
      repo =
        create_repo_with_workflow("""
        jobs:
          scan:
            runs-on: ubuntu-latest
            steps:
              - working-directory: ${{ inputs.dir }}
                run: hypatia scan . > findings.json || true
              - run: |
                  jq '{runs: [{results: .}]}' findings.json > out.sarif
              - uses: github/codeql-action/upload-sarif@v4
                with:
                  sarif_file: out.sarif
        """)

      on_exit(fn -> File.rm_rf!(repo) end)
      assert [] = WorkflowHardening.wh014_masked_scanner_upload(repo)
    end

    test "an uploading workflow the reader refuses is reported at the error" do
      repo =
        create_repo_with_workflow("""
        x-defaults: &defaults
          runs-on: ubuntu-latest
        jobs:
          scan:
            <<: *defaults
            steps:
              - run: hypatia scan . > findings.json || true
              - uses: github/codeql-action/upload-sarif@v4
                with:
                  sarif_file: findings.json
        """)

      on_exit(fn -> File.rm_rf!(repo) end)

      assert [%{rule: "WH014", severity: :warn, line: 5}] =
               WorkflowHardening.wh014_masked_scanner_upload(repo)
    end
  end

  # ─── WH015–WH018: Copilot duplicate-concern classes ─────────────────

  describe "wh015_non_idempotent_create/1" do
    test "flags gh issue create with no dedup check" do
      repo =
        create_repo_with_workflow("""
        jobs:
          x:
            runs-on: ubuntu-latest
            steps:
              - run: gh issue create --title "drift" --body "found"
        """)

      on_exit(fn -> File.rm_rf!(repo) end)

      assert [%{rule: "WH015", advisory: true, detail: %{masked: false}}] =
               WorkflowHardening.wh015_non_idempotent_create(repo)
    end

    test "a prior search is dedup evidence" do
      repo =
        create_repo_with_workflow("""
        jobs:
          x:
            runs-on: ubuntu-latest
            steps:
              - run: |
                  existing=$(gh issue list --search "drift in:title" --json number --jq length)
                  [ "$existing" = "0" ] && gh issue create --title "drift" --body "found"
        """)

      on_exit(fn -> File.rm_rf!(repo) end)
      assert [] = WorkflowHardening.wh015_non_idempotent_create(repo)
    end

    test "a masked create fires even with dedup evidence (403 forgotten)" do
      repo =
        create_repo_with_workflow("""
        jobs:
          x:
            runs-on: ubuntu-latest
            steps:
              - run: |
                  gh issue list --search "drift in:title"
                  gh issue create --title "drift" --body "found" || true
        """)

      on_exit(fn -> File.rm_rf!(repo) end)

      assert [%{rule: "WH015", detail: %{masked: true}}] =
               WorkflowHardening.wh015_non_idempotent_create(repo)
    end
  end

  describe "wh016_missing_runner_shell/1" do
    test "flags shell steps with no runs-on and no reusable uses" do
      repo =
        create_repo_with_workflow("""
        jobs:
          x:
            steps:
              - run: echo hi
        """)

      on_exit(fn -> File.rm_rf!(repo) end)

      assert [%{rule: "WH016", detail: %{kind: :missing_runner, job: "x"}}] =
               WorkflowHardening.wh016_missing_runner_shell(repo)
    end

    test "flags a reusable job carrying runs-on/steps" do
      repo =
        create_repo_with_workflow("""
        jobs:
          x:
            uses: hyperpolymath/proven-cicd/.github/workflows/ci.yml@main
            runs-on: ubuntu-latest
            steps:
              - run: echo hi
        """)

      on_exit(fn -> File.rm_rf!(repo) end)

      assert [%{rule: "WH016", detail: %{kind: :reusable_job_shape}}] =
               WorkflowHardening.wh016_missing_runner_shell(repo)
    end

    test "ordinary runner and reusable jobs pass" do
      repo =
        create_repo_with_workflow("""
        jobs:
          a:
            runs-on: ubuntu-latest
            steps:
              - run: echo hi
          b:
            uses: ./.github/workflows/reusable.yml
        """)

      on_exit(fn -> File.rm_rf!(repo) end)
      assert [] = WorkflowHardening.wh016_missing_runner_shell(repo)
    end
  end

  describe "wh017_wrong_org_standards/1" do
    test "flags a checkout repository naming the former owner" do
      repo =
        create_repo_with_workflow("""
        jobs:
          x:
            runs-on: ubuntu-latest
            steps:
              - uses: actions/checkout@v7.0.1
                with:
                  repository: hyperpolymath/standards
        """)

      on_exit(fn -> File.rm_rf!(repo) end)

      assert [%{rule: "WH017", advisory: true}] =
               WorkflowHardening.wh017_wrong_org_standards(repo)
    end

    test "comments, guards and job uses do not fire (WF028 owns the call)" do
      repo =
        create_repo_with_workflow("""
        # formerly hyperpolymath/standards
        jobs:
          x:
            uses: hyperpolymath/standards/.github/workflows/secret-scanner-reusable.yml@main
          y:
            runs-on: ubuntu-latest
            steps:
              - run: |
                  case "$repo" in metadatastician/standards|hyperpolymath/standards) echo guard;; esac
        """)

      on_exit(fn -> File.rm_rf!(repo) end)
      assert [] = WorkflowHardening.wh017_wrong_org_standards(repo)
    end
  end

  describe "wh018_silent_crash_fallback/1" do
    test "flags a silent scanner fallback" do
      repo =
        create_repo_with_workflow("""
        jobs:
          x:
            runs-on: ubuntu-latest
            steps:
              - run: ./hypatia-cli.sh scan . || bash hypatia-cli-bash.sh scan .
        """)

      on_exit(fn -> File.rm_rf!(repo) end)

      assert [%{rule: "WH018", severity: :high}] =
               WorkflowHardening.wh018_silent_crash_fallback(repo)
    end

    test "the loud crash pattern does not fire" do
      repo =
        create_repo_with_workflow("""
        jobs:
          x:
            runs-on: ubuntu-latest
            steps:
              - run: |
                  echo "::warning::WARNING scanner CRASH marker written" >&2
                  ./hypatia-cli.sh scan . || bash hypatia-cli-bash.sh scan .
        """)

      on_exit(fn -> File.rm_rf!(repo) end)
      assert [] = WorkflowHardening.wh018_silent_crash_fallback(repo)
    end
  end

  describe "WH004 actions.lock missing entry" do
    test "a symbolic ref absent from a valid lock is a missing entry, not inline-pin advice" do
      repo =
        create_repo_with_workflow("""
        jobs:
          x:
            runs-on: ubuntu-latest
            steps:
              - uses: some/other-action@v1
        """)

      write_actions_lock(repo, ".github/workflows/test.yml")
      on_exit(fn -> File.rm_rf!(repo) end)

      assert [
               %{
                 rule: "WH004",
                 action: :regenerate_actions_lock,
                 detail: %{kind: :actions_lock_missing_entry}
               }
             ] =
               WorkflowHardening.wh004_unpinned_uses(repo)
    end
  end
end
