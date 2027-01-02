# SPDX-License-Identifier: MPL-2.0

defmodule Hypatia.Rules.WorkflowAuditTest do
  use ExUnit.Case, async: true
  alias Hypatia.Rules.WorkflowAudit

  describe "check_missing_workflows/1" do
    test "flags all missing when empty" do
      # Derived, not hardcoded (#645): the frozen literal (17) went stale when
      # the governance.yml consolidation retired 11 workflows from the list.
      findings = WorkflowAudit.check_missing_workflows([])
      assert length(findings) == length(WorkflowAudit.standard_workflows())
      assert length(findings) > 0
    end

    test "no findings when all present" do
      findings = WorkflowAudit.check_missing_workflows(WorkflowAudit.standard_workflows())
      assert findings == []
    end

    test "flags specific missing workflow" do
      present = WorkflowAudit.standard_workflows() -- ["hypatia-scan.yml"]
      findings = WorkflowAudit.check_missing_workflows(present)
      assert length(findings) == 1
      assert hd(findings).file == "hypatia-scan.yml"
      assert hd(findings).severity == :critical
    end
  end

  describe "mirror.yml severity" do
    test "a missing mirror.yml is reported but does not gate" do
      present = WorkflowAudit.standard_workflows() -- ["mirror.yml"]

      assert [%{file: "mirror.yml", severity: :medium}] =
               WorkflowAudit.check_missing_workflows(present)
    end
  end

  describe "check_d_burn_double_trigger/1" do
    test "flags flow-form on: [push, pull_request]" do
      content = """
      name: CI
      on: [push, pull_request]
      jobs:
        build:
          runs-on: ubuntu-latest
      """

      findings = WorkflowAudit.check_d_burn_double_trigger(%{"ci.yml" => content})

      assert [%{rule: "ERR-WF-014", type: :d_burn_double_trigger, file: "ci.yml"}] =
               findings

      assert hd(findings).severity == :medium
    end

    test "flags flow form in the other order with extra members" do
      content = """
      on: [ pull_request, workflow_dispatch, push ]
      """

      assert [_] = WorkflowAudit.check_d_burn_double_trigger(%{"ci.yml" => content})
    end

    test "flags block form with a bare push: next to pull_request:" do
      content = """
      name: CI
      on:
        push:
        pull_request:
      jobs:
        build:
          runs-on: ubuntu-latest
      """

      assert [%{rule: "ERR-WF-014"}] =
               WorkflowAudit.check_d_burn_double_trigger(%{"ci.yml" => content})
    end

    test "does not flag a branch-scoped push (the remediated shape)" do
      content = """
      name: CI
      on:
        push:
          branches: [main, master]
        pull_request:
      jobs:
        build:
          runs-on: ubuntu-latest
      """

      assert WorkflowAudit.check_d_burn_double_trigger(%{"ci.yml" => content}) == []
    end

    test "does not flag pull_request-only or push-only workflows" do
      pr_only = """
      on:
        pull_request:
      """

      push_only = """
      on: [push]
      """

      assert WorkflowAudit.check_d_burn_double_trigger(%{
               "a.yml" => pr_only,
               "b.yml" => push_only
             }) == []
    end
  end

  describe "check_unpinned_actions/1" do
    test "flags tag references" do
      content = """
      jobs:
        build:
          steps:
            - uses: actions/checkout@v4
            - uses: actions/configure-pages@v5
      """

      findings = WorkflowAudit.check_unpinned_actions(%{"ci.yml" => content})
      assert length(findings) == 2
      assert Enum.all?(findings, &(&1.type == :unpinned_action))
    end

    test "ignores SHA-pinned actions" do
      content = """
      steps:
        - uses: actions/checkout@34e114876b0b11c390a56381ad16ebd13914f8d5
      """

      findings = WorkflowAudit.check_unpinned_actions(%{"ci.yml" => content})
      assert findings == []
    end

    test "ignores a full-SHA pin with a trailing version comment (setup-java FP guard)" do
      content = """
      jobs:
        verify:
          runs-on: ubuntu-latest
          steps:
            - name: Set up Temurin JRE 21
              uses: actions/setup-java@be666c2fcd27ec809703dec50e508c2fdc7f6654 # v5.2.0
      """

      findings = WorkflowAudit.check_unpinned_actions(%{"verify-proofs.yml" => content})
      assert findings == []
    end

    test "provides known SHA when available" do
      content = "    - uses: actions/checkout@v4\n"
      [finding] = WorkflowAudit.check_unpinned_actions(%{"ci.yml" => content})
      assert finding.known_sha == "34e114876b0b11c390a56381ad16ebd13914f8d5"
    end
  end

  describe "check_missing_timeout_minutes/1" do
    test "flags a runner job with no timeout-minutes" do
      content = """
      jobs:
        build:
          runs-on: ubuntu-latest
          steps:
            - run: echo hi
      """

      findings = WorkflowAudit.check_missing_timeout_minutes(%{"ci.yml" => content})
      assert [%{rule: "missing_timeout_minutes", job: "build"}] = findings
    end

    test "does not flag a job that declares timeout-minutes" do
      content = """
      jobs:
        build:
          runs-on: ubuntu-latest
          timeout-minutes: 10
          steps:
            - run: echo hi
      """

      assert WorkflowAudit.check_missing_timeout_minutes(%{"ci.yml" => content}) == []
    end

    test "does not flag a reusable-workflow caller job (uses:) — it cannot hold a job-level timeout" do
      content = """
      jobs:
        governance:
          uses: hyperpolymath/standards/.github/workflows/governance-reusable.yml@5eb28d7d8790d5389b7b6a5233fe6265a775e3d0
      """

      assert WorkflowAudit.check_missing_timeout_minutes(%{"governance.yml" => content}) == []
    end

    # KYAML is the estate's YAML subset: flow-style and quoted-key jobs
    # are values, not lines, and must be read as such.
    test "flow-style job with timeout-minutes is not flagged; without, it is" do
      with_timeout = "jobs: {build: {runs-on: ubuntu-latest, timeout-minutes: 5}}\n"
      assert WorkflowAudit.check_missing_timeout_minutes(%{"ci.yml" => with_timeout}) == []

      without = "jobs: {build: {runs-on: ubuntu-latest}}\n"
      findings = WorkflowAudit.check_missing_timeout_minutes(%{"ci.yml" => without})
      assert [%{rule: "missing_timeout_minutes", job: "build"}] = findings
    end

    test "a step-level timeout-minutes does not satisfy the job" do
      content = """
      jobs:
        build:
          runs-on: ubuntu-latest
          steps:
            - run: echo hi
              timeout-minutes: 5
      """

      findings = WorkflowAudit.check_missing_timeout_minutes(%{"ci.yml" => content})
      assert [%{job: "build"}] = findings
    end

    test "still flags a runner job alongside a reusable caller job" do
      content = """
      jobs:
        call:
          uses: hyperpolymath/standards/.github/workflows/x-reusable.yml@5eb28d7d8790d5389b7b6a5233fe6265a775e3d0
        build:
          runs-on: ubuntu-latest
          steps:
            - run: echo hi
      """

      findings = WorkflowAudit.check_missing_timeout_minutes(%{"mixed.yml" => content})
      assert [%{job: "build"}] = findings
    end
  end

  describe "check_permissions/1" do
    test "reads actual job grants but ignores permission text in action inputs" do
      docs = %{
        "granted.yml" => "x: &all write-all\njobs: {build: {'permissions': *all}}\n",
        "data.yml" =>
          "jobs:\n  a:\n    steps:\n      - with:\n          permissions: write-all\n",
        "unreadable.yml" => "jobs: {}\njobs: {}\n"
      }

      findings = WorkflowAudit.check_permissions(docs)

      assert Enum.any?(findings, &(&1.file == "granted.yml" and &1.type == :broad_permissions))
      assert Enum.any?(findings, &(&1.file == "data.yml" and &1.type == :missing_permissions))
      refute Enum.any?(findings, &(&1.file == "data.yml" and &1.type == :broad_permissions))

      assert [%{type: :incomplete_permission_analysis, line: 2, action: :report}] =
               Enum.filter(findings, &(&1.file == "unreadable.yml" and &1.type != :missing_spdx))
    end

    test "flags write-all" do
      content = "permissions: write-all\njobs:\n  build:"
      findings = WorkflowAudit.check_permissions(%{"ci.yml" => content})
      assert Enum.any?(findings, &(&1.type == :broad_permissions))
    end

    test "flags missing permissions" do
      content = "name: CI\njobs:\n  build:\n    runs-on: ubuntu-latest"
      findings = WorkflowAudit.check_permissions(%{"ci.yml" => content})
      assert Enum.any?(findings, &(&1.type == :missing_permissions))
    end

    test "accepts read-all" do
      content = "permissions: read-all\n# SPDX-License-Identifier: MPL-2.0\njobs:"
      findings = WorkflowAudit.check_permissions(%{"ci.yml" => content})
      refute Enum.any?(findings, &(&1.type == :broad_permissions))
      refute Enum.any?(findings, &(&1.type == :missing_permissions))
    end

    test "flags missing SPDX header" do
      content = "permissions: read-all\njobs:\n  build:"
      findings = WorkflowAudit.check_permissions(%{"ci.yml" => content})
      assert Enum.any?(findings, &(&1.type == :missing_spdx))
    end
  end

  describe "check_duplicates/2" do
    test "detects duplicate content" do
      contents = %{
        "ci.yml" => "same content here",
        "build.yml" => "same content here"
      }

      findings = WorkflowAudit.check_duplicates(Map.keys(contents), contents)
      assert length(findings) == 1
      assert hd(findings).type == :duplicate_workflow
    end

    test "no duplicates when content differs" do
      contents = %{
        "ci.yml" => "content A",
        "build.yml" => "content B"
      }

      findings = WorkflowAudit.check_duplicates(Map.keys(contents), contents)
      assert findings == []
    end
  end

  describe "check_npermissions_typo/1" do
    test "detects npermissions typo" do
      content = """
      name: CI
      npermissions:
        contents: read
      jobs:
        build:
          runs-on: ubuntu-latest
      """

      findings = WorkflowAudit.check_npermissions_typo(%{"ci.yml" => content})
      assert length(findings) == 1
      assert hd(findings).rule == "WF013"
      assert hd(findings).type == :npermissions_typo
      assert hd(findings).severity == :high
      assert String.contains?(hd(findings).reason, "npermissions")
    end

    test "returns empty when permissions is correct" do
      content = """
      name: CI
      permissions:
        contents: read
      jobs:
        build:
          runs-on: ubuntu-latest
      """

      findings = WorkflowAudit.check_npermissions_typo(%{"ci.yml" => content})
      assert findings == []
    end

    test "returns empty when no permissions key at all" do
      content = """
      name: CI
      jobs:
        build:
          runs-on: ubuntu-latest
      """

      findings = WorkflowAudit.check_npermissions_typo(%{"ci.yml" => content})
      assert findings == []
    end

    test "detects npermissions across multiple files" do
      contents = %{
        "ci.yml" => "npermissions:\n  contents: read\n",
        "deploy.yml" => "npermissions:\n  contents: write\n"
      }

      findings = WorkflowAudit.check_npermissions_typo(contents)
      assert length(findings) == 2
    end
  end

  describe "audit/2" do
    test "returns comprehensive report" do
      present = ["hypatia-scan.yml", "codeql.yml"]
      standard_count = length(WorkflowAudit.standard_workflows())

      report = WorkflowAudit.audit(present, %{})
      assert is_map(report)
      assert report.workflow_count == 2
      assert report.missing_count == standard_count - length(present)
      assert report.standard_coverage == round(2 / standard_count * 100)
    end
  end

  describe "check_codeql_language_matrix_mismatch/2" do
    @codeql_js_ts """
    name: CodeQL Security Analysis
    on: [push, pull_request]
    jobs:
      analyze:
        runs-on: ubuntu-latest
        strategy:
          matrix:
            include:
              - language: javascript-typescript
                build-mode: none
        steps:
          - uses: github/codeql-action/init@SHA
            with:
              languages: ${{ matrix.language }}
    """

    @codeql_actions """
    name: CodeQL Security Analysis
    on: [push, pull_request]
    jobs:
      analyze:
        runs-on: ubuntu-latest
        strategy:
          matrix:
            include:
              - language: actions
                build-mode: none
    """

    test "flags javascript-typescript matrix on a repo with no JS/TS source" do
      contents = %{".github/workflows/codeql.yml" => @codeql_js_ts}

      findings =
        WorkflowAudit.check_codeql_language_matrix_mismatch(contents,
          has_codeql_supported_language: false
        )

      assert length(findings) == 1
      f = hd(findings)
      assert f.type == :codeql_language_matrix_mismatch
      assert f.severity == :high
      assert f.action == :switch_codeql_matrix_to_actions
      assert String.contains?(f.detail, "javascript-typescript")
    end

    test "does NOT flag when matrix is `actions` (workflow-only scan)" do
      contents = %{".github/workflows/codeql.yml" => @codeql_actions}

      findings =
        WorkflowAudit.check_codeql_language_matrix_mismatch(contents,
          has_codeql_supported_language: false
        )

      assert findings == []
    end

    test "does NOT flag when repo has CodeQL-supported source files (caller's repo-detection said true)" do
      # Even if codeql.yml lists javascript-typescript, if the repo actually
      # has JS/TS files the analyze job will scan them — no mismatch.
      contents = %{".github/workflows/codeql.yml" => @codeql_js_ts}

      findings =
        WorkflowAudit.check_codeql_language_matrix_mismatch(contents,
          has_codeql_supported_language: true
        )

      assert findings == []
    end

    test "ignores non-codeql workflow files even on a no-source-langs repo" do
      contents = %{
        ".github/workflows/ci.yml" => "language: javascript-typescript",
        ".github/workflows/hypatia-scan.yml" => "language: javascript-typescript"
      }

      findings =
        WorkflowAudit.check_codeql_language_matrix_mismatch(contents,
          has_codeql_supported_language: false
        )

      assert findings == []
    end

    test "flags each scanning-language listed in the matrix" do
      multi = """
      jobs:
        analyze:
          strategy:
            matrix:
              include:
                - language: python
                - language: go
                - language: actions
      """

      contents = %{".github/workflows/codeql.yml" => multi}

      findings =
        WorkflowAudit.check_codeql_language_matrix_mismatch(contents,
          has_codeql_supported_language: false
        )

      types = Enum.map(findings, & &1.type) |> Enum.uniq()
      assert types == [:codeql_language_matrix_mismatch]
      assert length(findings) == 2
      detail_text = findings |> Enum.map(& &1.detail) |> Enum.join("\n")
      assert String.contains?(detail_text, "python")
      assert String.contains?(detail_text, "go")
      refute String.contains?(detail_text, "actions ")
    end
  end

  describe "check_unpinned_actions/1 — SLSA pin-exemption (hypatia#262)" do
    test "SLSA generator emits accept-with-rationale, never :pin_sha" do
      wf = """
      jobs:
        provenance:
          uses: slsa-framework/slsa-github-generator/.github/workflows/generator_generic_slsa3.yml@v2.1.0
      """

      [f] = WorkflowAudit.check_unpinned_actions(%{"x.yml" => wf})

      assert f.type == :pin_exempt_accepted
      assert f.action == :accept_with_rationale
      assert f.severity == :info
      assert f.rationale =~ "provenance"
      refute Map.get(f, :action) == :pin_sha
    end

    test "ordinary unpinned action still flagged for :pin_sha" do
      wf = "jobs:\n  b:\n    steps:\n      - uses: actions/checkout@v4\n"
      [f] = WorkflowAudit.check_unpinned_actions(%{"x.yml" => wf})
      assert f.type == :unpinned_action
      assert f.action == :pin_sha
    end
  end

  describe "check_workflow_sha_as_foreign_ref/1" do
    test "flags actions/checkout of a foreign repo at github.workflow_sha" do
      wf = """
      jobs:
        check:
          steps:
            - uses: actions/checkout@de0fac2e4500dabe0009e67214ff5f5447ce83dd
              with:
                repository: hyperpolymath/standards
                ref: ${{ github.workflow_sha }}
                path: .standards-checkout
      """

      findings =
        WorkflowAudit.check_workflow_sha_as_foreign_ref(%{"governance-reusable.yml" => wf})

      assert length(findings) == 1
      [f] = findings
      assert f.type == :workflow_sha_as_foreign_ref
      assert f.severity == :critical
      assert f.action == :pin_external_checkout_ref
      assert String.contains?(f.detail, "hyperpolymath/standards")
    end

    test "ignores checkout of the caller's own repo at github.workflow_sha" do
      wf = """
      jobs:
        check:
          steps:
            - uses: actions/checkout@de0fac2e4500dabe0009e67214ff5f5447ce83dd
              with:
                repository: ${{ github.repository }}
                ref: ${{ github.workflow_sha }}
      """

      assert [] = WorkflowAudit.check_workflow_sha_as_foreign_ref(%{"ci.yml" => wf})
    end

    test "ignores checkout of a foreign repo with a pinned literal ref" do
      wf = """
      jobs:
        check:
          steps:
            - uses: actions/checkout@de0fac2e4500dabe0009e67214ff5f5447ce83dd
              with:
                repository: hyperpolymath/standards
                ref: main
      """

      assert [] = WorkflowAudit.check_workflow_sha_as_foreign_ref(%{"ci.yml" => wf})
    end

    test "ignores checkout without an explicit ref" do
      wf = """
      jobs:
        check:
          steps:
            - uses: actions/checkout@de0fac2e4500dabe0009e67214ff5f5447ce83dd
              with:
                repository: hyperpolymath/standards
      """

      assert [] = WorkflowAudit.check_workflow_sha_as_foreign_ref(%{"ci.yml" => wf})
    end
  end

  describe "check_reusable_caller_context_self_checkout/1" do
    test "flags reusable workflow self-checkout at caller-context github.ref" do
      wf = """
      on:
        workflow_call:
          inputs:
            runs-on:
              type: string
              default: ubuntu-latest

      jobs:
        check:
          steps:
            - uses: actions/checkout@de0fac2e4500dabe0009e67214ff5f5447ce83dd
              with:
                repository: hyperpolymath/standards
                ref: ${{ github.ref }}
      """

      [f] =
        WorkflowAudit.check_reusable_caller_context_self_checkout(%{
          "governance-reusable.yml" => wf
        })

      assert f.type == :reusable_caller_context_self_checkout
      assert f.severity == :critical
    end

    test "flags reusable self-checkout with workflow_sha too" do
      wf = """
      on:
        workflow_call:

      jobs:
        check:
          steps:
            - uses: actions/checkout@de0fac2e4500dabe0009e67214ff5f5447ce83dd
              with:
                repository: hyperpolymath/standards
                ref: ${{ github.workflow_sha }}
      """

      [f] =
        WorkflowAudit.check_reusable_caller_context_self_checkout(%{
          "governance-reusable.yml" => wf
        })

      assert f.type == :reusable_caller_context_self_checkout
    end

    test "does not fire on non-reusable workflows" do
      wf = """
      on:
        push:
          branches: [main]

      jobs:
        check:
          steps:
            - uses: actions/checkout@de0fac2e4500dabe0009e67214ff5f5447ce83dd
              with:
                repository: hyperpolymath/standards
                ref: ${{ github.ref }}
      """

      assert [] = WorkflowAudit.check_reusable_caller_context_self_checkout(%{"ci.yml" => wf})
    end

    test "does not fire on caller-context ref for caller's own repo" do
      wf = """
      on:
        workflow_call:

      jobs:
        check:
          steps:
            - uses: actions/checkout@de0fac2e4500dabe0009e67214ff5f5447ce83dd
              with:
                repository: ${{ github.repository }}
                ref: ${{ github.ref }}
      """

      assert [] =
               WorkflowAudit.check_reusable_caller_context_self_checkout(%{"reusable.yml" => wf})
    end

    test "does not fire when ref is a literal pin" do
      wf = """
      on:
        workflow_call:

      jobs:
        check:
          steps:
            - uses: actions/checkout@de0fac2e4500dabe0009e67214ff5f5447ce83dd
              with:
                repository: hyperpolymath/standards
                ref: main
      """

      assert [] =
               WorkflowAudit.check_reusable_caller_context_self_checkout(%{"reusable.yml" => wf})
    end
  end

  describe "check_concurrency_missing_readonly/1 (WF021)" do
    test "flags a read-only PR/push check workflow with no concurrency" do
      wf = """
      name: CI
      on:
        pull_request:
      permissions: read-all
      jobs:
        test:
          runs-on: ubuntu-latest
          steps:
            - run: echo hi
      """

      [f] = WorkflowAudit.check_concurrency_missing_readonly(%{"ci.yml" => wf})
      assert f.rule == "WF021"
      assert f.severity == :low
      assert f.file == "ci.yml"
    end

    test "silent when a top-level concurrency block is present" do
      wf = """
      name: CI
      on:
        pull_request:
      permissions: read-all
      concurrency:
        group: g-${{ github.ref }}
        cancel-in-progress: true
      jobs: {}
      """

      assert [] = WorkflowAudit.check_concurrency_missing_readonly(%{"ci.yml" => wf})
    end

    test "silent for a publisher workflow (cancelling a release is unsafe)" do
      wf = """
      name: Release
      on:
        push:
      permissions: read-all
      jobs:
        publish:
          steps:
            - run: npm publish
      """

      assert [] = WorkflowAudit.check_concurrency_missing_readonly(%{"release.yml" => wf})
    end

    test "silent when the workflow has a write permission scope" do
      wf = """
      name: Label
      on:
        pull_request:
      permissions:
        pull-requests: write
      jobs: {}
      """

      assert [] = WorkflowAudit.check_concurrency_missing_readonly(%{"labeler.yml" => wf})
    end
  end

  describe "check_unanchored_heading_regex/1 (WF022)" do
    test "flags an unanchored heading regex inside inline python" do
      wf = """
      jobs:
        gate:
          steps:
            - run: |
                python3 << 'PYEOF'
                if re.search(r'TypeScript [Ee]xemptions', line):
                    pass
                PYEOF
      """

      [f] = WorkflowAudit.check_unanchored_heading_regex(%{"gov.yml" => wf})
      assert f.rule == "WF022"
      assert f.severity == :high
    end

    test "silent when the heading regex is anchored to ^#" do
      wf = """
      jobs:
        gate:
          steps:
            - run: |
                python3 << 'PYEOF'
                if re.search(r'^# TypeScript Exemptions', line):
                    pass
                PYEOF
      """

      assert [] = WorkflowAudit.check_unanchored_heading_regex(%{"gov.yml" => wf})
    end

    test "silent for a non-heading regex (single capitalised word)" do
      wf = """
      jobs:
        gate:
          steps:
            - run: |
                python3 << 'PYEOF'
                m = re.search(r'Error: (.+)', line)
                PYEOF
      """

      assert [] = WorkflowAudit.check_unanchored_heading_regex(%{"gov.yml" => wf})
    end

    test "silent when the workflow has no inline python" do
      wf = "jobs:\n  build:\n    steps:\n      - run: echo hi\n"
      assert [] = WorkflowAudit.check_unanchored_heading_regex(%{"ci.yml" => wf})
    end
  end

  describe "check_ungated_secret_action/1 — env gate forms" do
    # ⚠ The `secrets` context is NOT available in `if:`. A workflow using it
    # there is REJECTED BEFORE ANY JOB IS CREATED — a startup_failure with no
    # log and no check run, which silently killed CI in 51 estate repositories.
    # Mapping the secret to `env` and comparing there is therefore the ONLY
    # valid way to gate on a secret's presence, and the rule must recognise it;
    # flagging it pushes authors toward the one construction that cannot work.

    test "raw env mapping with the comparison in the if: is a valid gate" do
      wf = """
      jobs:
        dispatch:
          env:
            FARM_DISPATCH_TOKEN: ${{ secrets.FARM_DISPATCH_TOKEN }}
          steps:
            - name: Trigger
              if: env.FARM_DISPATCH_TOKEN != ''
              uses: peter-evans/repository-dispatch@abc
              with:
                token: ${{ secrets.FARM_DISPATCH_TOKEN }}
      """

      assert WorkflowAudit.check_ungated_secret_action(%{"instant-sync.yml" => wf}) == []
    end

    test "boolean env mapping is still a valid gate" do
      wf = """
      jobs:
        dispatch:
          env:
            HAS_TOKEN: ${{ secrets.FARM_DISPATCH_TOKEN != '' }}
          steps:
            - name: Trigger
              if: env.HAS_TOKEN == 'true'
              uses: peter-evans/repository-dispatch@abc
              with:
                token: ${{ secrets.FARM_DISPATCH_TOKEN }}
      """

      assert WorkflowAudit.check_ungated_secret_action(%{"instant-sync.yml" => wf}) == []
    end

    test "no gate at all is still reported" do
      wf = """
      jobs:
        dispatch:
          steps:
            - name: Trigger
              uses: peter-evans/repository-dispatch@abc
              with:
                token: ${{ secrets.FARM_DISPATCH_TOKEN }}
      """

      findings = WorkflowAudit.check_ungated_secret_action(%{"instant-sync.yml" => wf})
      assert length(findings) == 1
      assert hd(findings).type == :secret_action_without_presence_gate
    end

    test "reports incomplete analysis separately from missing gates and empty documents" do
      source = """
      name: "dispatch
        workflow"
      jobs:
        send:
          steps:
            - uses: peter-evans/repository-dispatch@abc
              with: {token: "${{ secrets.FARM_DISPATCH_TOKEN }}"}
      """

      docs = %{"unsupported.yml" => source, "empty.yml" => ""}
      report = WorkflowAudit.audit(Map.keys(docs), docs, partial: true)
      assert report.ungated_secret_action_count == 0
      assert report.incomplete_secret_action_count == 1

      assert [
               %{
                 type: :incomplete_workflow_analysis,
                 file: "unsupported.yml",
                 line: 1,
                 detail: %{
                   analysis_status: :unreadable,
                   parse_error: "UNTERMINATED_QUOTE",
                   column: column
                 }
               }
             ] = Enum.filter(report.findings, &(Map.get(&1, :rule) == "WF017"))

      assert column > 0
    end

    test "reads quoted keys, flow steps and aliases at their source lines" do
      wf = """
      jobs:
        dispatch:
          steps:
            - &send {'uses': 'peter-evans/repository-dispatch@abc', with: {token: "${{ secrets.FARM_DISPATCH_TOKEN }}"}}
            - *send
      """

      report =
        WorkflowAudit.audit(["instant-sync.yml"], %{"instant-sync.yml" => wf}, partial: true)

      findings = Enum.filter(report.findings, &(Map.get(&1, :rule) == "WF017"))

      assert [
               %{line: 4, secret: "FARM_DISPATCH_TOKEN"},
               %{line: 5, secret: "FARM_DISPATCH_TOKEN"}
             ] =
               findings
    end

    test "uses the consuming step's effective environment" do
      wf = """
      env: {TOKEN: "${{ secrets.FARM_DISPATCH_TOKEN }}"}
      jobs:
        dispatch:
          steps:
            - uses: peter-evans/repository-dispatch@abc
              if: env.TOKEN != ''
              with: {token: "${{ secrets.FARM_DISPATCH_TOKEN }}"}
            - uses: peter-evans/repository-dispatch@abc
              env: {TOKEN: placeholder}
              if: env.TOKEN != ''
              with: {token: "${{ secrets.FARM_DISPATCH_TOKEN }}"}
      """

      assert [%{line: 8}] = WorkflowAudit.check_ungated_secret_action(%{"instant-sync.yml" => wf})

      missing_only = String.replace(wf, "env.TOKEN != ''", "env.TOKEN == ''")

      assert [%{line: 5}, %{line: 8}] =
               WorkflowAudit.check_ungated_secret_action(%{"instant-sync.yml" => missing_only})
    end

    test "recognizes a presence output from the preceding step in the same job" do
      wf = """
      jobs:
        dispatch:
          steps:
            - id: present
              env: {TOKEN: "${{ secrets.FARM_DISPATCH_TOKEN }}"}
              run: |
                if [ -n "$TOKEN" ]; then
                  echo "has-token=true" >> "$GITHUB_OUTPUT"
                fi
            - uses: peter-evans/repository-dispatch@abc
              if: steps.present.outputs.has-token == 'true'
              with: {token: "${{ secrets.FARM_DISPATCH_TOKEN }}"}
      """

      assert WorkflowAudit.check_ungated_secret_action(%{"instant-sync.yml" => wf}) == []

      for variant <- [
            String.replace(wf, "id: present", "id: unrelated"),
            String.replace(wf, "has-token=true", "different-key=true"),
            String.replace(wf, ~s(echo "has-token=true"), ~s(: # echo "has-token=true"))
          ] do
        assert [%{line: 10}] =
                 WorkflowAudit.check_ungated_secret_action(%{"instant-sync.yml" => variant})
      end
    end
  end

  describe "lockfile-pinned actions" do
    @lock """
    # This file is machine-generated by `gh actions-lock`.
    version: 'v0.0.2'
    workflows:
        '.github/workflows/ci.yml':
            - 'actions/checkout@v7.0.1'
        '.github/workflows/c.yml':
            - 'actions/checkout@v7.0.1'
            - 'github/codeql-action@v4.37.3'
    dependencies:
        'actions/checkout@v7.0.1':
            ref: 'v7.0.1'
            commit: 'sha1-3d3c42e5aac5ba805825da76410c181273ba90b1'
            owner_id: 44036562
            repo_id: 197814629
        'github/codeql-action@v4.37.3':
            ref: 'v4.37.3'
            commit: 'sha1-0000000000000000000000000000000000000000'
            owner_id: 9919
            repo_id: 148644467
    """

    @wf %{"ci.yml" => "jobs:\n  a:\n    steps:\n      - uses: actions/checkout@v7.0.1\n"}

    test "a ref covered by the lockfile is accepted, not reported unpinned" do
      assert WorkflowAudit.check_unpinned_actions(@wf, actions_lock: @lock) == []
    end

    test "the SAME ref without a lockfile is still reported unpinned" do
      # Guards the carve-out in the other direction: it must depend on the
      # lockfile existing, not silently accept every symbolic ref.
      [f] = WorkflowAudit.check_unpinned_actions(@wf)
      assert f.type == :unpinned_action
    end

    test "a ref ABSENT from the lockfile is still reported unpinned" do
      wf = %{"ci.yml" => "      - uses: some/other-action@v1\n"}
      [f] = WorkflowAudit.check_unpinned_actions(wf, actions_lock: @lock)
      assert f.type == :unpinned_action
      assert f.action_ref == "some/other-action@v1"
    end

    test "subpath actions match their root-repository lockfile entry" do
      # `gh actions-lock` records github/codeql-action/init@vN under
      # github/codeql-action@vN; matching the raw slug would miss it.
      wf = %{"c.yml" => "      - uses: github/codeql-action/init@v4.37.3\n"}
      assert WorkflowAudit.check_unpinned_actions(wf, actions_lock: @lock) == []
    end

    test "lockfile matching is case-insensitive on owner/repository identity" do
      wf = %{"c.yml" => "      - uses: Actions/Checkout@v7.0.1\n"}
      assert WorkflowAudit.check_unpinned_actions(wf, actions_lock: @lock) == []
    end

    # A ref the lock does not hold is never accepted. When the lock holds the
    # SAME action for this workflow at another ref, the workflow moved past its
    # lock (a bump), so the finding is a stale lock to regenerate, not an
    # inline SHA pin (which would drop the action from the lock).
    test "lockfile matching preserves case-sensitive refs" do
      wf = %{"c.yml" => "      - uses: actions/checkout@V7.0.1\n"}
      [f] = WorkflowAudit.check_unpinned_actions(wf, actions_lock: @lock)
      assert f.type == :actions_lock_stale
      assert f.action == :regenerate_actions_lock
    end

    test "Rules.scan_workflow/2 surfaces a stale lock instead of dropping it" do
      found =
        Hypatia.Rules.scan_workflow("      - uses: actions/checkout@v6.0.0\n",
          filename: "c.yml",
          actions_lock: @lock
        )

      assert Enum.any?(found, &(&1.rule == "actions_lock_stale"))
    end

    test "the CLI keeps WF029's advertised A5 rule id" do
      dir = Path.join(System.tmp_dir!(), "wf029-#{System.unique_integer([:positive])}")
      File.mkdir_p!(Path.join(dir, ".github/workflows"))
      on_exit(fn -> File.rm_rf!(dir) end)

      File.write!(Path.join(dir, ".github/workflows/gate.yml"), """
      on: pull_request
      permissions:
        contents: read
      jobs:
        scan:
          runs-on: ubuntu-latest
          steps:
            - uses: actions/upload-artifact@v7.0.0
              with:
                name: findings
        deposit:
          runs-on: ubuntu-latest
          needs: [scan]
          if: always()
          steps:
            - uses: actions/download-artifact@v8.0.2
              with:
                name: findings
      """)

      [f] =
        dir
        |> Hypatia.CLI.collect_findings([:workflow_audit])
        |> Enum.filter(&(&1[:type] == "always_after_cancel"))

      assert f.rule_module == "ci_failure_triage"
    end

    test "the combined CLI scan reports a stale lock once, not also as WH004" do
      dir = Path.join(System.tmp_dir!(), "stale-lock-#{System.unique_integer([:positive])}")
      wf_dir = Path.join(dir, ".github/workflows")
      File.mkdir_p!(wf_dir)
      on_exit(fn -> File.rm_rf!(dir) end)

      File.write!(Path.join(wf_dir, "c.yml"), """
      on: push
      permissions:
        contents: read
      jobs:
        a:
          runs-on: ubuntu-latest
          steps:
            - uses: actions/checkout@v6.0.0
      """)

      File.write!(Path.join(wf_dir, "actions.lock"), @lock)

      findings = Hypatia.CLI.collect_findings(dir, [:workflow_audit, :workflow_hardening])

      stale =
        Enum.filter(findings, fn f ->
          String.contains?(to_string(f[:reason]), "actions/checkout@v6.0.0")
        end)

      assert length(stale) == 1
    end

    test "the combined CLI scan reports an unpinned action once (no WH004 duplicate)" do
      dir = Path.join(System.tmp_dir!(), "dup-#{System.unique_integer([:positive])}")
      File.mkdir_p!(Path.join(dir, ".github/workflows"))
      on_exit(fn -> File.rm_rf!(dir) end)

      File.write!(Path.join(dir, ".github/workflows/ci.yml"), """
      on: push
      permissions:
        contents: read
      jobs:
        a:
          runs-on: ubuntu-latest
          steps:
            - uses: some/action@v1
      """)

      hits =
        dir
        |> Hypatia.CLI.collect_findings([:workflow_audit, :workflow_hardening])
        |> Enum.filter(&String.contains?(to_string(&1[:reason]), "some/action@v1"))

      assert length(hits) == 1
    end

    test "a different ref of a locked action is NOT accepted" do
      wf = %{"c.yml" => "      - uses: actions/checkout@v6.0.0\n"}
      [f] = WorkflowAudit.check_unpinned_actions(wf, actions_lock: @lock)
      assert f.type == :actions_lock_stale
      assert f.locked_ref == "actions/checkout@v7.0.1"
      # Medium, as the unpinned_action finding it replaces was: the estate
      # gate's blocking set does not change.
      assert f.severity == :medium
    end

    test "a dependency listed only for another workflow does not authorize this one" do
      wf = %{"other.yml" => "      - uses: actions/checkout@v7.0.1\n"}
      [f] = WorkflowAudit.check_unpinned_actions(wf, actions_lock: @lock)
      assert f.type == :unpinned_action
    end

    test "a malformed lock is explicit and authorizes no refs" do
      malformed = String.replace(@lock, ~r/sha1-[0-9a-f]{40}/, "sha1-short", global: false)
      findings = WorkflowAudit.check_unpinned_actions(@wf, actions_lock: malformed)

      assert [%{type: :invalid_actions_lock, action: :regenerate}] = findings
      refute Enum.any?(findings, &(&1.type == :unpinned_action))
    end

    test "an invalid lock is visible even when a workflow has no symbolic actions" do
      malformed = String.replace(@lock, "version: 'v0.0.2'", "version: 'v9'")

      findings =
        WorkflowAudit.check_unpinned_actions(%{"empty.yml" => "jobs: {}\n"},
          actions_lock: malformed
        )

      assert [%{type: :invalid_actions_lock, action: :regenerate}] = findings
    end

    test "a generated v0.0.3 lock with hostname fields is valid and keeps association" do
      standards = File.read!("test/fixtures/actions_lock/standards-b3ce78e-v0.0.3.lock")

      # The fixture's self-SHA `hyperpolymath/standards` record is a reusable
      # edge only if a workflow calls it at job level.
      wf_with_call =
        Map.put(@wf, "gov.yml", """
        jobs:
          gov:
            uses: hyperpolymath/standards/.github/workflows/gov.yml@427eb35c40552d912d8c757518e8326f0d20f597
        """)

      refute Enum.any?(
               WorkflowAudit.check_unpinned_actions(wf_with_call, actions_lock: standards),
               &(&1.type == :invalid_actions_lock)
             )

      v003 =
        @lock
        |> String.replace("version: 'v0.0.2'", "version: 'v0.0.3'")
        |> String.replace("        ref: '", "        hostname: 'github.com'\n        ref: '")

      assert WorkflowAudit.check_unpinned_actions(@wf, actions_lock: v003) == []

      tenant = String.replace(v003, "'github.com'", "'octocorp.ghe.com'", global: false)

      assert [%{type: :invalid_actions_lock, action: :regenerate}] =
               WorkflowAudit.check_unpinned_actions(@wf, actions_lock: tenant)
    end
  end

  # ── The job-level blind spot ──────────────────────────────────────────────
  #
  # A job-level `permissions:` block REPLACES the workflow-level one; it does
  # not merge with it. So a workflow that scopes every job and omits the
  # top-level block is correctly hardened. Anchored at column 0, this rule
  # could not see that, reported `missing_permissions`, and the remediation
  # built on it rewrote the workflow level only — narrowing `contents: write`
  # on workflows whose jobs relied on it. Measured blast radius: 25 repos.
  describe "check_permissions/1 — job-level declarations (regression)" do
    @job_level_only """
    # SPDX-License-Identifier: MPL-2.0
    name: Release
    on:
      push:
    jobs:
      build:
        runs-on: ubuntu-latest
        permissions:
          contents: read
        steps:
          - run: mix compile
      publish:
        runs-on: ubuntu-latest
        permissions:
          contents: write
        steps:
          - run: gh release create v1
    """

    test "a workflow scoping every job is NOT missing permissions" do
      findings = WorkflowAudit.check_permissions(%{"release.yml" => @job_level_only})
      refute Enum.any?(findings, &(&1.type == :missing_permissions))
    end

    # The red half of the red-then-green proof. The pre-fix regex is inlined
    # here deliberately: it documents the exact defect and fails loudly if
    # anyone re-anchors the rule at column 0.
    test "the pre-fix column-0 regex DID miss this workflow" do
      refute Regex.match?(~r/^permissions:/m, @job_level_only)
      assert Regex.match?(~r/^[ \t]*permissions:/m, @job_level_only)
    end

    test "a workflow with permissions NOWHERE is still flagged" do
      content = """
      # SPDX-License-Identifier: MPL-2.0
      name: CI
      on:
        push:
      jobs:
        build:
          runs-on: ubuntu-latest
          steps:
            - run: mix test
      """

      findings = WorkflowAudit.check_permissions(%{"ci.yml" => content})
      assert Enum.any?(findings, &(&1.type == :missing_permissions))
    end

    test "a workflow-level declaration still satisfies the rule" do
      content = "# SPDX-License-Identifier: MPL-2.0\npermissions:\n  contents: read\njobs: {}\n"
      findings = WorkflowAudit.check_permissions(%{"ci.yml" => content})
      refute Enum.any?(findings, &(&1.type == :missing_permissions))
    end
  end

  describe "check_concurrency_missing_readonly/1 — job-level concurrency (regression)" do
    # `concurrency:` is also legal per job. The same column-0 anchor made a
    # job-scoped concurrency group invisible, so WF021 fired on workflows that
    # already had exactly what it asks for.
    test "a job-level concurrency group silences WF021" do
      wf = """
      name: CI
      on:
        pull_request:
      permissions: read-all
      jobs:
        test:
          runs-on: ubuntu-latest
          concurrency:
            group: t-${{ github.ref }}
            cancel-in-progress: true
          steps:
            - run: echo hi
      """

      assert [] = WorkflowAudit.check_concurrency_missing_readonly(%{"ci.yml" => wf})
      # red half: the pre-fix anchor could not see it
      refute Regex.match?(~r/^concurrency:/m, wf)
    end

    test "a job-scoped read-only workflow with no concurrency anywhere still flags" do
      wf = """
      name: CI
      on:
        pull_request:
      jobs:
        test:
          runs-on: ubuntu-latest
          permissions:
            contents: read
          steps:
            - run: echo hi
      """

      [f] = WorkflowAudit.check_concurrency_missing_readonly(%{"ci.yml" => wf})
      assert f.rule == "WF021"
    end

    test "a job-level write scope still exempts the workflow" do
      wf = """
      name: Release
      on:
        pull_request:
      jobs:
        publish:
          permissions:
            contents: write
          steps:
            - run: echo hi
      """

      assert [] = WorkflowAudit.check_concurrency_missing_readonly(%{"release.yml" => wf})
    end
  end
end
