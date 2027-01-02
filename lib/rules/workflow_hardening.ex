# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.Rules.WorkflowHardening do
  @moduledoc """
  Static detection of dangerous GitHub Actions workflow patterns.

  This module catches the high-severity defects that `actionlint` and
  `zizmor` ship as built-in audits, plus a few from the GitHub Actions
  hardening guide and recent academic literature. It does **not**
  duplicate `BaselineHealth` (those rules concern baseline drift, not
  workflow content).

  Rule IDs WH001-WH018.

  ## Provenance map

  Each rule lists the upstream tool / spec that catches the same
  defect. Where two tools cover the same defect with slightly different
  framings (e.g. actionlint's `untrusted-inputs` vs zizmor's
  `template-injection`), the upstream tools are both cited.

  - **WH001** — Template injection from `${{ github.event.* }}` into
    `run:` blocks. Same as zizmor `template-injection` and actionlint
    `untrusted-inputs`. The single highest-impact GHA defect class
    (Benedetti et al. 2022 found ~7% of public workflows reachable).
  - **WH002** — Workflow-level `permissions:` block missing, set to
    `write-all`, or has top-level `contents: write`. Cassel et al. (MSR 2024)
    measured ~74% of public workflows at default permissions. Same as scorecard
    `Token-Permissions` (TokenPermissionsID) and zizmor `excessive-permissions`.
  - **WH003** — `pull_request_target` (or `workflow_run`) trigger
    combined with checkout of PR head ref. The infamous fork-PR
    credential-leak pattern. Same as zizmor `dangerous-triggers`
    + scorecard `Dangerous-Workflow`.
  - **WH004** — `uses:` reference not pinned to a full 40-char commit
    SHA. Same as zizmor `unpinned-uses` and scorecard
    `Pinned-Dependencies`.
  - **WH005** — `credentials.password:` or similar literal credential
    in a workflow `services:` / `container:` block. Same as actionlint
    `hardcoded-credentials` and zizmor `hardcoded-container-credentials`.
  - **WH006** — Job missing `timeout-minutes`. Default GHA timeout is
    360 minutes; runaway jobs waste runner-minutes and can mask hangs.
    From Datadog CI Visibility best-practices.
  - **WH007** — Workflow missing top-level `concurrency:` group on a
    PR-triggered run. Same as zizmor `concurrency-limits`. Costs money
    and risks races on the same head.
  - **WH008** — Reusable workflow call uses `secrets: inherit`. Forwards
    every secret in the caller's scope. Same as zizmor `secrets-inherit`.
  - **WH009** — `${{ toJSON(secrets) }}` (or whole-context `${{ secrets }}`)
    dumps every secret to the runner / logs. Same as zizmor
    `overprovisioned-secrets`.
  - **WH010** — Use of deprecated workflow commands (`::set-output::`,
    `::save-state::`, `::set-env::`, `::add-path::`). GitHub has
    deprecated all four since 2022; they still partially function but
    are removed periodically. Same as actionlint
    `deprecated-workflow-commands`.
  - **WH011** — `curl … | sh` / `wget … | sh` in a `run:` block. Pipes
    network content to a shell — a classic supply-chain ingress. From
    Semgrep CI rules and OWASP CICD-SEC-3.
  - **WH015** — Issue/PR/release creation with no idempotency ledger or
    dedup check in the same workflow, or masked (`|| true`) so a 403 is
    forgotten and the next run duplicates it. Advisory.
  - **WH016** — Job shape with no runner to run its shell steps
    (`steps:` but neither `runs-on:` nor a reusable `uses:`), or a
    reusable-workflow job carrying `runs-on:`/`steps:` it cannot have
    (the Proven reusable-caller shape).
  - **WH017** — `hyperpolymath/standards` referenced outside a job-level
    `uses:` (WF028 owns that call): the canon moved to
    `metadatastician/standards`, and a checkout/raw/env reference to the
    old owner resolves to nothing the estate maintains. Advisory.
  - **WH018** — Scanner/tool failure silently falling back (`|| true`,
    `|| echo`, `|| bash …fallback`) with no loud crash warning, marker
    or preserved crash status in the same workflow: a segfault must
    never be masked as a clean scan (hypatia#1378 pattern).
  - **WH012** — Untrusted input written to `$GITHUB_ENV` or
    `$GITHUB_PATH`. Persists attacker-controlled value into later steps
    of the same job. Same as zizmor `github-env`.

  ## Architecture

  All rules are pure-local file scans (no GitHub API). Each takes a
  `repo_path` and returns a list of finding maps in the standard shape:

      %{rule: "WHNNN", file: "...", severity: ..., reason: "...",
        action: ..., detail: %{...}}

  Workflow file discovery uses the same scope as BH004: only
  `<repo>/.github/workflows/*.yml`/`*.yaml` (root-level — GitHub Actions
  ignores nested `.github/workflows/` in monorepo subtrees).

  ## Implementation note

  WH013 and WH014 read job/step structure and scalar values through
  `Hypatia.Workflow`: they judge a job by its own keys and values, and a
  workflow the reader refuses is reported, not guessed at. WH014's shell
  analysis remains a bounded literal-path analysis. The remaining rules still
  use the legacy readers below; their migration is tracked in #971.

  Those remaining rules use regex-on-YAML-text rather than full YAML parsing because:

  1. The scanning corpus is ~370 repos × ~5 workflow files each ≈ 1800
     files. Regex is acceptably fast and easy to reason about.
  2. The patterns we care about are syntactically distinctive
     (`${{ ... }}` interpolation, `uses:` slugs, `run:` block prefix).
  3. False positives are caught downstream when the safety triangle
     routes through review (the same way `BaselineHealth` BH002 errs
     on side of caution).

  Where full YAML parsing would meaningfully improve precision
  (e.g. inter-step `$GITHUB_ENV` taint flow for WH012), the rule is
  scoped narrowly enough to make regex tractable.
  """

  # See the note in Hypatia.Rules.PinSites: the pass miscompiles accumulators.
  @compile :no_ssa_opt_destructive_update

  require Logger

  alias Hypatia.{Kyaml, Workflow}
  alias Hypatia.Workflow.Step

  # ─── Workflow-file discovery ────────────────────────────────────────

  @doc false
  def workflow_files(repo_path, opts \\ []) do
    case Keyword.get(opts, :workflow_files) do
      # A caller with a tracked-file inventory (the RSR 6.1.4 detector)
      # hands it over, so untracked workflows in the working tree are
      # not judged as if they were committed.
      rels when is_list(rels) ->
        rels
        |> Enum.map(&Path.join(repo_path, &1))
        |> Enum.filter(&File.regular?/1)

      _ ->
        root = Path.join([repo_path, ".github", "workflows"])

        cond do
          not File.dir?(root) ->
            []

          true ->
            root
            |> Hypatia.Walk.ls!()
            |> Enum.filter(&(String.ends_with?(&1, ".yml") or String.ends_with?(&1, ".yaml")))
            |> Enum.map(&Path.join(root, &1))
            |> Enum.filter(&File.regular?/1)
        end
    end
  end

  # Left-hand sides of `${{ ... }}` that are ATTACKER-CONTROLLED and so are
  # script-injection sources for WH001/WH012. Entries are deliberate
  # PREFIXES (`github.event.commits` must cover `...commits.*.message`), so
  # the pattern below appends a trailing boundary: without it every entry
  # also matches a LONGER identifier, and bare `github.ref` swallowed the
  # benign `github.ref_name` — 449 of 450 estate criticals were that alias.
  # `github.ref`/`github.ref_name` are NOT here: on `pull_request` they are
  # `refs/pull/N/merge` (GitHub-generated) and on `push` a ref only someone
  # with push access can set, so neither is attacker-controlled in the sense
  # GitHub's script-injection guidance means. A fork PR's branch name reaches
  # a workflow as `github.head_ref` / `event.pull_request.head.ref`, both
  # of which ARE listed.
  @untrusted_contexts ~w[
    github.event.issue.title github.event.issue.body
    github.event.pull_request.title github.event.pull_request.body
    github.event.pull_request.head.ref github.event.pull_request.head.label
    github.event.comment.body github.event.review.body
    github.event.commits github.event.head_commit.message
    github.event.head_commit.author github.event.pages
    github.head_ref
  ]
  @untrusted_pattern Regex.compile!(
                       "\\$\\{\\{\\s*(" <>
                         (@untrusted_contexts |> Enum.map(&Regex.escape/1) |> Enum.join("|")) <>
                         ")(?![A-Za-z0-9_])"
                     )

  @doc """
  The attacker-controlled contexts WH001/WH012 match on.

  Exposed so the boundary invariant can be asserted against the REAL list
  rather than a copy that silently drifts: entries are joined into one
  alternation and matched as prefixes, so ANY new member is a prefix trap
  until the trailing boundary proves otherwise.
  """
  def untrusted_contexts, do: @untrusted_contexts

  # ─── WH001: Template injection ──────────────────────────────────────

  @doc """
  WH001: `${{ github.event.* }}` (or other attacker-controlled context)
  interpolated directly into a `run:` block.

  The fix is to bind the value to an `env:` variable, then reference it
  via `"$VAR"` inside the shell:

      env:
        TITLE: ${{ github.event.pull_request.title }}
      run: echo "$TITLE"
  """
  def wh001_template_injection(repo_path, opts \\ []) do
    workflow_findings(repo_path, opts, "WH001", fn rel, workflow ->
      for job <- workflow.jobs,
          step <- job.steps,
          {run, line_of} <- Workflow.run_strings(step),
          [{offset, _} | _] <- [Regex.run(@untrusted_pattern, run, return: :index)],
          line = line_of.(offset) do
        %{
          rule: "WH001",
          file: rel,
          severity: :critical,
          line: line,
          reason:
            "workflow #{rel}:#{line} interpolates an attacker-controlled " <>
              "${{ github.event.* }} context directly into a `run:` shell " <>
              "block — script-injection vector",
          action: :report,
          detail: %{
            line: line,
            fix:
              "Bind to an `env:` variable then reference as `\"$VAR\"` " <>
                "inside the shell. See github.com/en/actions/security-guides."
          }
        }
      end
    end)
  end

  # ─── WH002: Excessive workflow permissions ──────────────────────────

  @doc """
  WH002: Workflow has no `permissions:` declaration at any level, OR has
  top-level `permissions: write-all`, `write-all: true` in a top-level
  permissions block, or top-level `contents: write`. Per Cassel
  et al. 2024, ~74% of public workflows are at the default (write-all-equivalent
  for many scopes). This catches Scorecard TokenPermissionsID alerts.

  Return a list of findings with repo-relative file paths. Missing permissions
  produce `:warn`; write-all grants produce `:high`. For `contents: write`,
  scan the workflow and referenced local scripts: detected writes or unresolved
  script references produce `:warn`, otherwise `:high`. Return `[]` when no
  workflow matches. Job-level permissions alone do not produce a finding.

  Raises `File.Error` if workflow directory listing, workflow reading or
  reading a selected local script fails.
  """
  def wh002_excessive_permissions(repo_path, opts \\ []) do
    repo_path
    |> workflow_files(opts)
    |> Enum.flat_map(fn path ->
      content = File.read!(path)
      rel = Path.relative_to(path, repo_path)

      cond do
        Regex.match?(~r/^permissions:\s*write-all\b/m, content) ->
          [finding_wh002(rel, "set to `write-all`", :high, permissions_line(content, rel))]

        Regex.match?(~r/^permissions:\s*\n\s+contents:\s*write/m, content) ->
          [wh002_contents_write_finding(rel, local_script_scan(content, repo_path))]

        Regex.match?(~r/^permissions:\s*\n\s+write-all:\s*true/m, content) ->
          [finding_wh002(rel, "with `write-all: true`", :high, permissions_line(content, rel))]

        # ⚠ A job-level `permissions:` block REPLACES the workflow-level one,
        # so a workflow that scopes every job individually and omits the
        # top-level block is CORRECTLY hardened, not unhardened. Anchoring
        # this test at column 0 (the historical bug) reported those as
        # "permissions absent" and drove remediation that rewrote the
        # workflow level only.
        not permissions_declared_anywhere?(content) ->
          [finding_wh002(rel, "absent (defaults to broad permissions)", :warn)]

        true ->
          []
      end
    end)
  end

  @doc """
  Return true when a `permissions:` block is declared at EITHER the workflow
  level (column 0) or the job level (indented). Comments are not matched:
  `#` is not whitespace.
  """
  def permissions_declared_anywhere?(content) when is_binary(content) do
    Regex.match?(~r/^[ \t]*permissions:/m, content)
  end

  # Operations that consume `contents: write`. If a workflow performs one of
  # these, narrowing its effective permission to `read` does not harden it —
  # it BREAKS it, silently, at the next run rather than at PR time. Nothing in
  # CI exercises the token, so the YAML stays valid and every check stays
  # green while the capability is gone.
  @contents_write_operations [
    ~r/\bgit\s+push\b/,
    ~r/\bgit\s+commit\b/,
    ~r/\bgh\s+pr\s+(create|merge)\b/,
    ~r/\bgh\s+release\s+(create|upload|edit)\b/,
    ~r/\bsoftprops\/action-gh-release\b/,
    ~r/\bpeter-evans\/create-pull-request\b/,
    ~r/\bactions\/create-release\b/,
    ~r/\bncipollo\/release-action\b/,
    ~r/\bstefanzweifel\/git-auto-commit-action\b/
  ]

  @doc """
  Return true when the workflow text performs an operation that actually
  requires `contents: write`.
  """
  def performs_contents_write?(content) when is_binary(content) do
    content = strip_foreign_pushes(content)
    Enum.any?(@contents_write_operations, &Regex.match?(&1, content))
  end

  # `git push <remote>` where <remote> is a NAMED remote other than `origin`
  # (`gitlab`, `codeberg`, `backup`, …). `contents: write` governs the job's
  # GITHUB_TOKEN, i.e. pushes to THIS repository; a mirror push to another
  # forge authenticates with its own SSH key or token and needs no grant.
  # Flags before the remote (`--force`, `-u`, `--mirror`) are skipped. A bare
  # `git push`, `git push origin …` and `git push "$REMOTE"` are all kept —
  # the last because the remote cannot be known statically (standards#943).
  @foreign_push ~r/\bgit\s+push\b(?:\s+-[-\w=]*)*\s+(?!origin\b)[A-Za-z][\w.-]*/

  @doc """
  Remove foreign-remote `git push` invocations, leaving any other operation on
  the same line (`git push gitlab main && git push origin main`) intact.
  """
  def strip_foreign_pushes(content) when is_binary(content) do
    Regex.replace(@foreign_push, content, "")
  end

  # A `run:` that calls a repo-local script (`bash scripts/wiki-sync.sh`,
  # `./ci/release.sh`) performs whatever that script performs. Reading only the
  # workflow text made WH002 call absolute-zero's wiki-sync.yml "no write
  # operation found — safe to narrow" while scripts/wiki-sync.sh does the
  # `git push` that needs the grant: the recommended narrowing breaks the sync.
  @local_script_ref ~r/(?<![\w\/.-])((?:\.\/)?[\w.-]+(?:\/[\w.-]+)*\.(?:sh|bash))\b/

  # Literal `working-directory:` values, at step level or under
  # `defaults: run:` (workflow or job). Expression values (`${{ … }}`, `$X`)
  # cannot be resolved statically and are not used as bases.
  @working_directory ~r/^\s*working-directory:\s*["']?([^"'\s#$]+)["']?\s*(?:#.*)?$/m

  @doc """
  Append each selected local shell script's text once to `content`, separated
  by newlines. Return `%{content: combined_text, unresolved: references}`.
  References ending in `.sh` or `.bash` are recognised anywhere in the input
  text, including comments; scripts are not executed or scanned recursively.

  Resolve references against the repo root and every recognised literal
  `working-directory:` in the workflow. For example, `working-directory: scripts`
  with `bash wiki-sync.sh` selects `scripts/wiki-sync.sh`. All matching bases
  are considered, without pairing references with individual steps.

  Candidates must expand beneath the repo root and have no symbolic links
  below that root. Missing paths, non-regular files and paths whose metadata
  cannot be read are rejected. `unresolved` contains each reference with
  in-repo candidates but no accepted candidate, in first-occurrence order.
  References whose candidates all escape the repo are ignored.

  Raises `File.Error` if reading an accepted script fails; this error is not
  converted into an unresolved reference.
  """
  def local_script_scan(content, repo_path) when is_binary(content) do
    root = Path.expand(repo_path)

    bases =
      [
        root
        | Enum.map(Regex.scan(@working_directory, content, capture: :all_but_first), fn [d] ->
            Path.expand(d, root)
          end)
      ]
      |> Enum.uniq()
      |> Enum.filter(&inside?(&1, root))

    {scripts, unresolved} =
      @local_script_ref
      |> Regex.scan(content, capture: :all_but_first)
      |> Enum.map(fn [ref] -> ref end)
      |> Enum.uniq()
      |> Enum.reduce({[], []}, fn ref, {found, missing} ->
        candidates =
          bases
          |> Enum.map(&Path.expand(ref, &1))
          |> Enum.uniq()
          |> Enum.filter(&(&1 != root and inside?(&1, root)))

        readable = Enum.filter(candidates, &unlinked_regular_file?(&1, root))

        cond do
          # Every candidate escapes the repo: not a repo-local script.
          candidates == [] -> {found, missing}
          readable == [] -> {found, [ref | missing]}
          true -> {readable ++ found, missing}
        end
      end)

    texts = scripts |> Enum.uniq() |> Enum.map(&File.read!/1)
    %{content: Enum.join([content | texts], "\n"), unresolved: Enum.reverse(unresolved)}
  end

  @doc """
  Return the combined text from `local_script_scan/2`, discarding its unresolved
  references. Uses the same reference selection and propagates `File.Error`
  if reading a selected script fails.
  """
  def with_local_scripts(content, repo_path) when is_binary(content) do
    local_script_scan(content, repo_path).content
  end

  defp inside?(path, root), do: path == root or String.starts_with?(path, root <> "/")

  # lstat every component from the root down; any symbolic link rejects.
  defp unlinked_regular_file?(path, root) do
    parts = path |> Path.relative_to(root) |> Path.split()

    parts
    |> Enum.scan(root, &Path.join(&2, &1))
    |> Enum.with_index(1)
    |> Enum.all?(fn {p, i} ->
      case File.lstat(p) do
        {:ok, %File.Stat{type: :regular}} -> i == length(parts)
        {:ok, %File.Stat{type: :directory}} -> i < length(parts)
        _ -> false
      end
    end)
  end

  @doc """
  Return true when at least one JOB declares its own `permissions:` block.
  A job-level block replaces the workflow-level one, so its presence means
  a workflow-level narrowing may be correct hardening rather than a break.
  """
  def job_level_permissions?(content) when is_binary(content) do
    Regex.match?(~r/^[ \t]+permissions:/m, content)
  end

  # The three probes, applied together. Judging a top-level `contents: write`
  # needs all of them:
  #   (1) is the workflow-level grant present  — the cond clause above;
  #   (2) does the file actually perform a write;
  #   (3) does a job carry its own `permissions:`.
  # Only (1) alone is NOT a finding — that was the defect that made this rule
  # recommend breaking narrowings.
  defp wh002_contents_write_finding(rel, %{content: content, unresolved: unresolved}) do
    writes? = performs_contents_write?(content)
    job_scoped? = job_level_permissions?(content)

    cond do
      # Writes, and no job-level elevation to fall back on. Narrowing the
      # workflow level here REMOVES a capability the workflow uses.
      writes? and not job_scoped? ->
        %{
          rule: "WH002",
          file: rel,
          severity: :warn,
          reason:
            "workflow #{rel} has top-level `permissions:` with `contents: write` " <>
              "AND performs a write (push/commit/release/PR). It is over-broad, but " <>
              "narrowing the workflow level alone WOULD BREAK IT — no job declares " <>
              "its own `permissions:`.",
          action: :report,
          fix_recipe: "add-job-level-contents-write-then-narrow-workflow-level",
          line: permissions_line(content, rel),
          detail: %{
            line: permissions_line(content, rel),
            fix:
              "Two steps, in this order: (1) add `permissions: {contents: write}` to " <>
                "the job that performs the write; (2) only then narrow the " <>
                "workflow-level block to `contents: read`. Doing (2) without (1) " <>
                "fails at the next write, not at PR time — nothing in CI exercises " <>
                "the token, so every check stays green."
          }
        }

      # Writes, but jobs are individually scoped — narrowing is safe for any
      # job carrying its own block. Still worth reporting, at low severity.
      writes? and job_scoped? ->
        finding_wh002(
          rel,
          "with `contents: write` (workflow performs a write, but jobs carry " <>
            "their own `permissions:` — verify the WRITING job is one of them " <>
            "before narrowing)",
          :warn,
          permissions_line(content, rel)
        )

      # A called script could not be read, so "no write found" is unproven.
      # Never tell the owner narrowing is safe on an unread script.
      unresolved != [] ->
        finding_wh002(
          rel,
          "with `contents: write` (calls #{Enum.join(unresolved, ", ")}, which " <>
            "could not be read (missing, or behind a symbolic link) — verify it " <>
            "performs no push/commit/release before narrowing)",
          :warn,
          permissions_line(content, rel)
        )

      # No write performed: narrowing is genuine least-privilege hardening.
      true ->
        finding_wh002(
          rel,
          "with `contents: write` (no write operation found — safe to narrow)",
          :high,
          permissions_line(content, rel)
        )
    end
  end

  # The line of the top-level `permissions:` declaration, from the
  # parsed model's positioned nodes, so inline suppressions are
  # judged where the finding occurs; 1 when absent or unreadable.
  defp permissions_line(content, rel) do
    case Workflow.parse(content, rel) do
      {:ok, %Workflow{doc: doc}} ->
        case Enum.find(Workflow.entries(doc), &(&1.key.value == "permissions")) do
          %{key: key} -> elem(key.loc, 0)
          _ -> 1
        end

      _ ->
        1
    end
  end

  defp finding_wh002(file, why, sev, line \\ 1) do
    %{
      rule: "WH002",
      file: file,
      severity: sev,
      line: line,
      reason:
        "workflow #{file} has top-level `permissions:` #{why} — " <>
          "GITHUB_TOKEN should be scoped to least-privilege",
      action: :report,
      detail: %{
        line: line,
        fix:
          "Add `permissions: contents: read` at the top of the workflow " <>
            "and grant per-job escalation only where needed."
      }
    }
  end

  # ─── WH003: Dangerous trigger + PR head checkout ────────────────────

  @doc """
  WH003: A workflow triggered by `pull_request_target` (or `workflow_run`)
  that ALSO checks out the head ref of the fork PR. This combination
  runs untrusted code with secrets in scope — the SolarWinds / Codecov
  attack vector.
  """
  def wh003_dangerous_trigger_with_checkout(repo_path, opts \\ []) do
    repo_path
    |> workflow_files(opts)
    |> Enum.flat_map(fn path ->
      content = File.read!(path)
      rel = Path.relative_to(path, repo_path)

      dangerous_trigger? =
        Regex.match?(~r/^\s*on:\s*$/m, content) and
          (Regex.match?(~r/^\s+pull_request_target:/m, content) or
             Regex.match?(~r/^\s+workflow_run:/m, content))

      # Inline form: `on: pull_request_target`
      dangerous_inline? =
        Regex.match?(~r/^\s*on:\s*pull_request_target\b/m, content) or
          Regex.match?(~r/^\s*on:\s*workflow_run\b/m, content)

      pr_head_checkout? =
        Regex.match?(
          ~r/uses:\s*actions\/checkout@.*\n\s+with:\s*\n(?:.*\n)*?\s+ref:\s*\$\{\{\s*github\.event\.pull_request\.head/m,
          content
        ) or
          Regex.match?(
            ~r/ref:\s*\$\{\{\s*github\.event\.pull_request\.head\.(sha|ref)/m,
            content
          )

      if (dangerous_trigger? or dangerous_inline?) and pr_head_checkout? do
        [
          %{
            rule: "WH003",
            file: rel,
            severity: :critical,
            reason:
              "workflow #{rel} uses `pull_request_target`/`workflow_run` " <>
                "AND checks out the fork PR head — runs untrusted code with " <>
                "secrets in scope",
            action: :report,
            detail: %{
              fix:
                "Replace with `pull_request` trigger (no secret access), OR " <>
                  "do not check out the head ref under the privileged trigger."
            }
          }
        ]
      else
        []
      end
    end)
  end

  # ─── WH004: Unpinned action `uses:` ─────────────────────────────────

  @doc """
  WH004: `uses: owner/repo@<ref>` where `<ref>` is a branch or tag
  rather than a 40-char commit SHA. Tag refs are mutable; a malicious
  release can substitute the implementation.
  """
  def wh004_unpinned_uses(repo_path, opts \\ []) do
    lock_path = Path.join([repo_path, ".github", "workflows", "actions.lock"])

    case File.read(lock_path) do
      {:error, :enoent} ->
        wh004_scan_repo(repo_path, nil, opts)

      {:error, reason} ->
        [invalid_actions_lock_finding(reason)]

      {:ok, content} ->
        callers =
          repo_path
          |> workflow_files(opts)
          |> Enum.map(&File.read!/1)
          |> Hypatia.Rules.ActionsLock.reusable_callers()

        case Hypatia.Rules.ActionsLock.parse(content, reusable_callers: callers) do
          {:ok, lock} -> wh004_scan_repo(repo_path, lock, opts)
          {:error, reason} -> [invalid_actions_lock_finding(reason)]
        end
    end
  end

  defp wh004_scan_repo(repo_path, lock, opts) do
    # Path-walking wrapper: enumerate workflow files and delegate per-file
    # scanning to `wh004_scan_content/2` so the same detection logic is
    # callable both from a repo-path walker (this function) and from a
    # pre-loaded `{filename, content}` mapper (workflow_audit). See audit
    # 2026-05-28 Part 3.1 — WH004 is now the canonical unpinned-action
    # source; workflow_audit/check_unpinned_actions delegates here.
    repo_path
    |> workflow_files(opts)
    |> Enum.flat_map(fn path ->
      content = File.read!(path)
      rel = Path.relative_to(path, repo_path)

      wh004_scan_content(rel, content)
      |> Enum.reject(fn finding ->
        Hypatia.Rules.ActionsLock.pinned?(lock, rel, finding.detail.uses)
      end)
      |> Enum.map(fn finding ->
        # A ref the lock holds at another version is a stale lock. Keep the
        # finding (a standalone hardening scan must still see it) but give it
        # the safe remedy: WH004's inline-SHA advice would drop the action
        # from the lock. Same remedy as workflow_audit's actions_lock_stale.
        case Hypatia.Rules.ActionsLock.stale_ref(lock, rel, finding.detail.uses) do
          nil when not is_nil(lock) -> missing_lock_entry_finding(finding)
          nil -> finding
          locked -> stale_lock_finding(finding, locked)
        end
      end)
    end)
  end

  defp stale_lock_finding(finding, locked) do
    %{
      finding
      | reason:
          "#{finding.file} uses `#{finding.detail.uses}` but actions.lock pins " <>
            "`#{locked}` for this workflow, so the job fails at Set up job. " <>
            "Regenerate the lock (`gh actions-lock`); do not SHA-pin inline.",
        action: :regenerate_actions_lock,
        detail:
          finding.detail
          |> Map.put(:kind, :actions_lock_stale)
          |> Map.put(:locked_ref, locked)
          |> Map.put(:fix, "Regenerate actions.lock in the same PR as the bump.")
    }
  end

  # A valid lock that simply has no entry for this ref (not stale: the lock
  # holds no other ref for it either) is a missing entry, not an invitation
  # to SHA-pin inline, which would drop the action from the lock entirely.
  # Canonical `sha1-<40 hex>` form is enforced by ActionsLock.parse/2; an
  # invalid pin invalidates the whole lock (invalid_actions_lock above).
  defp missing_lock_entry_finding(finding) do
    %{
      finding
      | reason:
          "workflow #{finding.file} uses `#{finding.detail.uses}` but " <>
            "actions.lock has no entry for it, so the job fails at Set up " <>
            "job. Regenerate the lock (`gh actions-lock`); do not SHA-pin inline.",
        action: :regenerate_actions_lock,
        detail:
          finding.detail
          |> Map.put(:kind, :actions_lock_missing_entry)
          |> Map.put(
            :fix,
            "Regenerate actions.lock so every symbolic ref has a canonical sha1- entry."
          )
    }
  end

  defp invalid_actions_lock_finding(reason) do
    %{
      rule: "invalid_actions_lock",
      file: ".github/workflows/actions.lock",
      severity: :high,
      reason: "actions.lock failed closed: #{inspect(reason)}",
      action: :regenerate,
      detail: %{
        kind: :invalid_actions_lock,
        fix: "Regenerate and verify the lock with `gh actions-lock`."
      }
    }
  end

  @doc """
  WH004 core scanner: detect unpinned `uses:` references in a single
  workflow file's content. Returns the canonical WH004 finding shape
  with severity `:warn` (no special-casing of main/master here; callers
  that want main-vs-tag severity bumps can post-process).

  Exempts: local-action refs (`./...`), docker images (`docker://...`),
  already-SHA-pinned refs (40 hex chars after `@`).

  This is the canonical unpinned-action detection per audit 2026-05-28
  Part 3.1. Direct consumers:

    * `wh004_unpinned_uses/1` — repo-path walker (this module)
    * `Hypatia.Rules.WorkflowAudit.check_unpinned_actions/1` — pre-
      loaded-content path; post-processes findings to add
      `pin_exempt?` carve-outs and `@known_good_shas` lookups.

  Both should be the only sites doing unpinned-action regex matching.
  """
  def wh004_scan_content(filename, content) do
    Regex.scan(~r/^\s*-?\s*uses:\s*(\S+)/m, content, return: :index)
    |> Enum.flat_map(fn [{full_start, _}, {slug_start, slug_len}] ->
      # `return: :index` yields BYTE offsets; String.slice/3 counts
      # graphemes. Any multi-byte character earlier in the file (em-dash
      # in a comment, emoji) shifted the slice, producing mangled slugs
      # ("tions/checkout@…", "urin 21 JRE…") that bypassed the
      # 40-hex-pinned exemption below and flagged SHA-pinned actions as
      # unpinned. binary_part/3 is the byte-correct slice.
      slug = binary_part(content, slug_start, slug_len)

      cond do
        String.starts_with?(slug, "./") or String.starts_with?(slug, "docker://") ->
          []

        # Already SHA-pinned (40 hex chars after @)
        Regex.match?(~r/@[a-fA-F0-9]{40}\b/, slug) ->
          []

        # Has an @ but it's a tag or branch
        String.contains?(slug, "@") ->
          line_no = line_number_for_offset(content, full_start)

          [
            %{
              rule: "WH004",
              file: filename,
              severity: :warn,
              reason:
                "workflow #{filename}:#{line_no} pins `#{slug}` to a tag/branch — " <>
                  "mutable ref allows upstream takeover",
              action: :report,
              detail: %{
                line: line_no,
                uses: slug,
                fix:
                  "Replace tag/branch ref with a 40-char commit SHA: " <>
                    "`gh api repos/<owner>/<repo>/git/refs/tags/<tag> --jq .object.sha`. " <>
                    "Append `# <tag>` as a comment for readability."
              }
            }
          ]

        true ->
          []
      end
    end)
  end

  # ─── WH005: Hardcoded credentials in services/container ─────────────

  @doc """
  WH005: A `credentials.password:` (or `services.<n>.credentials.password:`)
  block contains a literal string instead of a `${{ secrets.X }}` reference.
  """
  def wh005_hardcoded_credentials(repo_path, opts \\ []) do
    repo_path
    |> workflow_files(opts)
    |> Enum.flat_map(fn path ->
      content = File.read!(path)
      rel = Path.relative_to(path, repo_path)

      Regex.scan(~r/(?m)^\s*password:\s*(\S.*)$/, content, return: :index)
      |> Enum.flat_map(fn [{full_start, _}, {val_start, val_len}] ->
        # byte offsets from return: :index — see wh004_scan_content
        val = binary_part(content, val_start, val_len)
        line_no = line_number_for_offset(content, full_start)

        if String.contains?(val, "${{ secrets.") or String.contains?(val, "${{secrets.") do
          []
        else
          [
            %{
              rule: "WH005",
              file: rel,
              severity: :critical,
              reason:
                "workflow #{rel}:#{line_no} contains a literal `password:` " <>
                  "value — credential is now in git history",
              action: :report,
              detail: %{
                line: line_no,
                fix:
                  "Move the value to a repo or org secret, reference as " <>
                    "`${{ secrets.X }}`, and rotate the leaked credential immediately."
              }
            }
          ]
        end
      end)
    end)
  end

  # ─── WH006: Missing job timeout ─────────────────────────────────────

  @doc """
  WH006: A job has no `timeout-minutes:` declaration. The default is
  360 minutes (6h) — runaway jobs waste runner-minutes and mask hangs.

  Parsed as KYAML (`Hypatia.Workflow`), not by regex: flow-style jobs,
  quoted keys and aliased jobs are read as values, and a step-level
  `timeout-minutes:` does not satisfy the job. A workflow that does
  not parse as KYAML yields no WH006 findings. Reusable-workflow
  caller jobs (job-level `uses:`) are exempt — GitHub rejects
  `timeout-minutes:` there; the called workflow's jobs own theirs
  (standards#943).
  """
  def wh006_missing_job_timeout(repo_path, opts \\ []) do
    workflow_findings(repo_path, opts, "WH006", fn rel, workflow ->
      workflow.jobs
      |> Enum.reject(&(&1.timeout_minutes != nil or &1.uses != nil))
      |> Enum.map(fn job ->
        %{
          rule: "WH006",
          file: rel,
          severity: :warn,
          reason:
            "workflow #{rel}:#{job.line} job `#{job.id}` has no " <>
              "`timeout-minutes:` — defaults to 360 min on hang",
          action: :report,
          detail: %{
            line: job.line,
            job: job.id,
            fix: "Add `timeout-minutes: <N>` (typical: 5-30) under the job."
          }
        }
      end)
    end)
  end

  # ─── WH007: Missing concurrency on PR-triggered workflow ────────────

  @doc """
  WH007: A workflow that triggers on `pull_request` has no top-level
  `concurrency:` group. Pushing many commits to the same PR head in
  rapid succession queues N runs that mostly waste runner-minutes.

  Defers to WF021 (owner ruling, 2026-11-13): it fires only where WF021's
  safety gate holds, i.e. the workflow is read-only and not a publisher or
  mutator. Cancelling an in-flight release, Pages deploy, mirror or push is
  unsafe, so `cancel-in-progress: true` is never advised there.
  """
  def wh007_missing_concurrency(repo_path, opts \\ []) do
    repo_path
    |> workflow_files(opts)
    |> Enum.flat_map(fn path ->
      content = File.read!(path)
      rel = Path.relative_to(path, repo_path)

      pr_triggered? =
        Regex.match?(~r/^\s+pull_request\b/m, content) or
          Regex.match?(~r/^\s*on:\s*pull_request\b/m, content)

      has_concurrency? = Regex.match?(~r/^[ \t]*concurrency:/m, content)

      # WF021 is the single safety gate for advising cancel-in-progress.
      cancel_safe? =
        Hypatia.Rules.WorkflowAudit.check_concurrency_missing_readonly(%{rel => content}) != []

      if pr_triggered? and not has_concurrency? and cancel_safe? do
        [
          %{
            rule: "WH007",
            file: rel,
            severity: :info,
            reason:
              "workflow #{rel} triggers on `pull_request` but has no " <>
                "top-level `concurrency:` group — successive pushes queue " <>
                "duplicate runs",
            action: :report,
            detail: %{
              fix:
                "Add at the top:\n" <>
                  "  concurrency:\n" <>
                  "    group: ${{ github.workflow }}-${{ github.ref }}\n" <>
                  "    cancel-in-progress: true"
            }
          }
        ]
      else
        []
      end
    end)
  end

  # ─── WH008: secrets: inherit in reusable-workflow call ──────────────

  @doc """
  WH008: A `jobs.<id>.secrets: inherit` line — forwards every secret
  in the caller's scope to the reusable workflow, breaking scope
  isolation. Should be `secrets:` with explicit per-name forwarding.
  """
  def wh008_secrets_inherit(repo_path, opts \\ []) do
    repo_path
    |> workflow_files(opts)
    |> Enum.flat_map(fn path ->
      content = File.read!(path)
      rel = Path.relative_to(path, repo_path)

      Regex.scan(~r/(?m)^\s+secrets:\s*inherit\b/, content, return: :index)
      |> Enum.map(fn [{idx, _}] ->
        line_no = line_number_for_offset(content, idx)

        %{
          rule: "WH008",
          file: rel,
          severity: :warn,
          reason:
            "workflow #{rel}:#{line_no} uses `secrets: inherit` — " <>
              "forwards every caller secret to the reusable workflow",
          action: :report,
          detail: %{
            line: line_no,
            fix:
              "Replace with explicit per-name forwarding:\n" <>
                "  secrets:\n" <>
                "    MY_SECRET: ${{ secrets.MY_SECRET }}"
          }
        }
      end)
    end)
  end

  # ─── WH009: Overprovisioned secrets ─────────────────────────────────

  @doc """
  WH009: `${{ toJSON(secrets) }}` (or whole-context `${{ secrets }}`)
  dumps every secret as a single JSON blob — typically into a step
  output or env var, making redaction unreliable.
  """
  def wh009_overprovisioned_secrets(repo_path, opts \\ []) do
    repo_path
    |> workflow_files(opts)
    |> Enum.flat_map(fn path ->
      content = File.read!(path)
      rel = Path.relative_to(path, repo_path)

      Regex.scan(~r/\$\{\{\s*(toJSON|toJson|fromJSON|fromJson)\(\s*secrets\s*\)\s*\}\}/, content,
        return: :index
      )
      |> Enum.map(fn [{idx, _} | _] ->
        line_no = line_number_for_offset(content, idx)

        %{
          rule: "WH009",
          file: rel,
          severity: :critical,
          reason:
            "workflow #{rel}:#{line_no} serialises the entire `secrets` " <>
              "context — every secret is exposed to the runner",
          action: :report,
          detail: %{
            line: line_no,
            fix:
              "Reference specific secrets by name: `${{ secrets.X }}` per " <>
                "named credential. Never serialise the whole context."
          }
        }
      end)
    end)
  end

  # ─── WH010: Deprecated workflow commands ────────────────────────────

  @doc """
  WH010: Use of `::set-output::`, `::save-state::`, `::set-env::`, or
  `::add-path::`. All four are deprecated and removed-then-restored
  several times since 2022; rely on `$GITHUB_OUTPUT` / `$GITHUB_ENV`
  / `$GITHUB_PATH` instead.
  """
  def wh010_deprecated_workflow_commands(repo_path, opts \\ []) do
    repo_path
    |> workflow_files(opts)
    |> Enum.flat_map(fn path ->
      content = File.read!(path)
      rel = Path.relative_to(path, repo_path)

      Regex.scan(~r/::(?:set-output|save-state|set-env|add-path)\b/, content, return: :index)
      |> Enum.map(fn [{idx, _}] ->
        line_no = line_number_for_offset(content, idx)
        slice = byte_preview(content, idx, 20)

        %{
          rule: "WH010",
          file: rel,
          severity: :warn,
          reason:
            "workflow #{rel}:#{line_no} uses deprecated workflow command " <>
              "`#{slice}…` — replace with $GITHUB_OUTPUT / $GITHUB_ENV / $GITHUB_PATH",
          action: :report,
          detail: %{
            line: line_no,
            fix:
              "Migrate:\n" <>
                "  echo \"key=value\" >> \"$GITHUB_OUTPUT\"   (was ::set-output::)\n" <>
                "  echo \"key=value\" >> \"$GITHUB_ENV\"      (was ::set-env::)\n" <>
                "  echo \"/path\" >> \"$GITHUB_PATH\"          (was ::add-path::)"
          }
        }
      end)
    end)
  end

  # ─── WH011: Curl-pipe-shell in run: ─────────────────────────────────

  @doc """
  WH011: `curl … | sh` / `wget … | bash` in a `run:` block. Pipes
  network content to a shell — supply-chain ingress that bypasses
  every checksum/signature gate.
  """
  def wh011_curl_pipe_shell(repo_path, opts \\ []) do
    repo_path
    |> workflow_files(opts)
    |> Enum.flat_map(fn path ->
      content = File.read!(path)
      rel = Path.relative_to(path, repo_path)

      Regex.scan(
        ~r/(?:curl|wget)\s[^|\n]*\|\s*(?:bash|sh|zsh)(?:\s|$)/,
        content,
        return: :index
      )
      |> Enum.map(fn [{idx, _}] ->
        line_no = line_number_for_offset(content, idx)
        slice = byte_preview(content, idx, 60)

        %{
          rule: "WH011",
          file: rel,
          severity: :high,
          reason:
            "workflow #{rel}:#{line_no} pipes network content to a shell " <>
              "(`#{slice}…`) — bypasses every integrity gate",
          action: :report,
          detail: %{
            line: line_no,
            fix:
              "Download with `curl -fsSL -o /tmp/install.sh URL`, verify " <>
                "SHA256, then `bash /tmp/install.sh` — or use a versioned " <>
                "action that handles signing."
          }
        }
      end)
    end)
  end

  # ─── WH012: Untrusted input written to $GITHUB_ENV ──────────────────

  @doc """
  WH012: An `echo "<key>=${{ github.event.* }}" >> $GITHUB_ENV` (or
  similar) — persists attacker-controlled value into later steps of
  the same job, bypassing the per-step taint boundary.
  """
  def wh012_untrusted_to_github_env(repo_path, opts \\ []) do
    repo_path
    |> workflow_files(opts)
    |> Enum.flat_map(fn path ->
      content = File.read!(path)
      rel = Path.relative_to(path, repo_path)

      # Find every line that writes to $GITHUB_ENV or $GITHUB_PATH and
      # contains an untrusted-context interpolation.
      Regex.scan(
        ~r/(?m)^.*\$\{\{[^}]*(?:github\.event\.|github\.head_ref).*\}\}.*>>\s*"?\$GITHUB_(?:ENV|PATH)"?/,
        content,
        return: :index
      )
      |> Enum.map(fn [{idx, _}] ->
        line_no = line_number_for_offset(content, idx)

        %{
          rule: "WH012",
          file: rel,
          severity: :critical,
          reason:
            "workflow #{rel}:#{line_no} writes a github.event.* / " <>
              "github.head_ref value into $GITHUB_ENV / $GITHUB_PATH — " <>
              "attacker-controlled value persists across steps",
          action: :report,
          detail: %{
            line: line_no,
            fix:
              "Read the untrusted value into a bound `env:` first, " <>
                "validate/escape, then write the cleaned value to GITHUB_ENV."
          }
        }
      end)
    end)
  end

  # ─── Scan facade ────────────────────────────────────────────────────

  @doc """
  Run every workflow-hardening check on `repo_path` and return the
  standard scan-result map.
  """
  def scan(repo_path, opts \\ []) do
    findings =
      wh001_template_injection(repo_path) ++
        wh002_excessive_permissions(repo_path) ++
        wh003_dangerous_trigger_with_checkout(repo_path) ++
        wh004_unpinned_uses(repo_path) ++
        wh005_hardcoded_credentials(repo_path) ++
        wh006_missing_job_timeout(repo_path) ++
        wh007_missing_concurrency(repo_path) ++
        wh008_secrets_inherit(repo_path) ++
        wh009_overprovisioned_secrets(repo_path) ++
        wh010_deprecated_workflow_commands(repo_path) ++
        wh011_curl_pipe_shell(repo_path) ++
        wh012_untrusted_to_github_env(repo_path) ++
        wh013_permission_starved_write(repo_path) ++
        wh014_masked_scanner_upload(repo_path) ++
        wh015_non_idempotent_create(repo_path) ++
        wh016_missing_runner_shell(repo_path) ++
        wh017_wrong_org_standards(repo_path) ++
        wh018_silent_crash_fallback(repo_path)

    %{
      findings: findings,
      total: length(findings),
      by_severity: group_by_severity(findings),
      dispatch: dispatch_recommendations(findings)
    }
  end

  # ─── WH013: Permission-starved write ────────────────────────────────

  @doc """
  WH013: the workflow PERFORMS an operation requiring `contents: write`
  (push / commit / release / PR create) but neither the workflow level nor
  any job grants it.

  This is the inverse of WH002 and it detects a REAL, SILENT BREAKAGE rather
  than a hardening opportunity. It exists because an over-narrow remediation
  is invisible to CI: the YAML stays valid, nothing in a PR run exercises the
  token, so `statusCheckRollup` reads SUCCESS and the workflow looks healthy.
  The failure surfaces only at the next write, possibly weeks later — and if
  the write is written defensively, e.g.

      git push origin HEAD 2>/dev/null || echo "::warning::Could not push"

  then a DENIED PUSH EMITS A WARNING, NOT A FAILURE. The workflow stays green
  forever while recording nothing. That shape is scored `:high`, not `:warn`,
  because the masking is what makes it undetectable.

  Judging this needs all three probes — a workflow-level grant alone is not
  the answer, because a job-level `permissions:` block REPLACES the
  workflow-level one:

    1. is there a workflow-level `contents: write`;
    2. does the file actually perform a write;
    3. does a job carry its own `permissions:` (and so possibly its own grant).

  ## Writes that do not ride on `GITHUB_TOKEN`

  `contents: write` governs the job's `GITHUB_TOKEN` only. A job that brings
  its own credential (a PAT or app token as `actions/checkout`'s `token:`, or
  as the `GH_TOKEN`/`GITHUB_TOKEN` env of its steps) writes with THAT
  credential. The check associates each writing step with its own inputs,
  effective environment and preceding checkout. It does not establish how
  an external action uses a token. This repository's `estate-rescan.yml` (a
  PAT clone of another repository) and `inbox-steward-intake.yml` (checkout
  with `FARM_PAT`) were both reported as starved for this reason.

  Masking stays a defect there: `git push … 2>/dev/null || echo` cannot turn
  the job red when the credential expires or loses scope. That shape is
  reported at `:warn` with its own fix recipe, because no grant is missing.

  ## Reading the workflow

  The workflow is read through `Hypatia.Workflow`: grants are `permissions:`
  values, writes and masks come from real step scripts and actions, a
  credential from a step input, persisted checkout or effective environment, and a
  step's own `continue-on-error: true`, in any layout. A workflow the reader
  refuses is reported at `:warn`, at the error's line, when its text names a
  write, and skipped otherwise.
  """
  def wh013_permission_starved_write(repo_path, opts \\ []) do
    repo_path
    |> workflow_files(opts)
    |> Enum.flat_map(fn path ->
      bytes = File.read!(path)
      rel = Path.relative_to(path, repo_path)

      case Workflow.parse(bytes, rel) do
        {:ok, nil} ->
          []

        {:ok, workflow} ->
          wh013_workflow(rel, workflow)

        # A workflow the reader refuses is reported when its text names a
        # write, and skipped otherwise: its grants and jobs cannot be read,
        # and a silent skip of a writing workflow would read as a pass.
        {:error, error} ->
          if performs_contents_write?(bytes), do: [wh013_unreadable(rel, error)], else: []
      end
    end)
  end

  defp wh013_workflow(rel, workflow) do
    {credentialed, token_writes} =
      workflow
      |> writing_steps()
      |> Enum.split_with(& &1.credentialed?)

    masked_credentialed =
      case Enum.find(credentialed, & &1.masked?) do
        nil -> []
        write -> [Map.put(wh013_masked_credentialed_finding(rel), :line, write.line)]
      end

    starved =
      for finding <- wh013_starved_findings(rel, workflow, token_writes) do
        write = Enum.find(token_writes, & &1.masked?) || hd(token_writes)
        Map.put(finding, :line, write.line)
      end

    starved ++ masked_credentialed
  end

  defp wh013_unreadable(rel, error) do
    %{
      rule: "WH013",
      file: rel,
      severity: :warn,
      line: error.line,
      reason:
        "#{rel} could not be read as KYAML (#{error.code} at line #{error.line}, column " <>
          "#{error.column}: #{error.message}), so WH013 cannot check that its writes " <>
          "(push/commit/release/PR) are granted `contents: write`",
      action: :report,
      detail: %{
        analysis_status: :unreadable,
        parse_error: error.code,
        column: error.column,
        line: error.line,
        fix:
          "Rewrite the construct the reader names in the KYAML subset (kyq " <>
            "docs/KYAML_SPEC.adoc; standards YAML-POLICY). GitHub Actions refuses some of " <>
            "these too, such as the `<<` merge key."
      }
    }
  end

  # Keep the evidence for each write together. A separate, non-writing
  # step's env or action inputs cannot supply a credential to this step.
  # Checkout can persist a token for later git commands in the same job.
  defp writing_steps(workflow) do
    Enum.flat_map(workflow.jobs, fn job ->
      {writes, _} =
        Enum.map_reduce(job.steps, false, fn step, checkout ->
          values = write_values(step)

          write =
            if Enum.any?(values, &performs_contents_write?/1) do
              %{
                line: step.line,
                masked?: continued?(step) or Enum.any?(values, &shell_masked_write?/1),
                credentialed?: step_credential?(workflow, job, step, checkout, values)
              }
            end

          {write, checkout_credential(step, checkout)}
        end)

      Enum.reject(writes, &is_nil/1)
    end)
  end

  defp write_values(%Step{run: run, uses: uses}) do
    [Workflow.shell_mask(run || ""), uses || ""]
  end

  defp checkout_credential(%Step{uses: "actions/checkout@" <> _} = step, _) do
    Workflow.input(step, "persist-credentials") in [nil, "true"] and token_input?(step)
  end

  defp checkout_credential(_, previous), do: previous

  defp token_input?(step) do
    own_credential_job?("token: " <> (Workflow.input(step, "token") || ""))
  end

  defp step_credential?(workflow, job, step, checkout, [script, _action]) do
    env = Workflow.effective_env(workflow, job, step)

    persisted_git =
      checkout and Regex.match?(~r/\bgit\s+(push|commit)\b/, script) and
        not Regex.match?(~r/\bgh\s+(pr|release)\b/, script)

    Enum.any?(["GH_TOKEN", "GITHUB_TOKEN"], fn key ->
      own_credential_job?(key <> ": " <> (Workflow.text(env[key]) || ""))
    end) or (step.uses != nil and token_input?(step)) or persisted_git
  end

  # `token:` / `GH_TOKEN:` / `GITHUB_TOKEN:` set to a secret other than
  # `secrets.GITHUB_TOKEN` (dot or index form), or to a step-minted token.
  @own_credential ~r/^[ \t]*(?:-[ \t]+)?(?:token|GH_TOKEN|GITHUB_TOKEN):[ \t]*["']?\$\{\{\s*(?:secrets\.(?!GITHUB_TOKEN\b)[A-Za-z_][A-Za-z0-9_]*|secrets\[\s*['"](?!GITHUB_TOKEN['"])[A-Za-z_][A-Za-z0-9_]*['"]\s*\]|steps\.[A-Za-z0-9_-]+\.outputs\.token)\s*\}\}/m

  @doc """
  Return true when a job body supplies its own write credential instead of
  relying on `GITHUB_TOKEN`: `token:` (e.g. on `actions/checkout`), `GH_TOKEN:`
  or `GITHUB_TOKEN:` set to a secret other than `secrets.GITHUB_TOKEN` (as
  `secrets.NAME` or `secrets['NAME']`), or to a step-minted
  `steps.<id>.outputs.token`.

  This recognizes a credential binding. It does not prove token validity or scope.
  """
  def own_credential_job?(body) when is_binary(body) do
    Regex.match?(@own_credential, body)
  end

  defp wh013_masked_credentialed_finding(rel) do
    %{
      rule: "WH013",
      file: rel,
      severity: :warn,
      reason:
        "workflow #{rel} performs a write with its own credential (PAT or app " <>
          "token), and the write is masked (`2>/dev/null`, `|| true`, `|| echo`, or the " <>
          "step's `continue-on-error: true`). " <>
          "If the credential expires or loses scope, the write fails and the " <>
          "workflow stays green.",
      action: :report,
      fix_recipe: "unmask-credentialed-write",
      detail: %{
        fix:
          "Remove the `2>/dev/null` / `|| true` / `|| echo` mask, or the step's " <>
            "`continue-on-error: true`, so a failed write " <>
            "fails the job. Skip an empty commit with `git diff --cached --quiet` " <>
            "rather than swallowing `git commit`'s exit."
      }
    }
  end

  # The grant is judged workflow-wide; starvation and masking only
  # over the steps whose writes ride on GITHUB_TOKEN (`token_writes`).
  defp wh013_starved_findings(rel, workflow, token_writes) do
    cond do
      token_writes == [] ->
        []

      # A grant exists at either level. This rule deliberately does not try
      # to prove the grant is on the RIGHT job (a job-level block replaces
      # the workflow-level one, and an absent block inherits it): a false
      # "you are broken" is worse than a missed one.
      grants_contents_write_anywhere?(workflow) ->
        []

      # No grant anywhere, and the write is masked so it can never go red.
      Enum.any?(token_writes, & &1.masked?) ->
        [
          %{
            rule: "WH013",
            file: rel,
            severity: :high,
            reason:
              "workflow #{rel} performs a write (push/commit/release/PR) with NO " <>
                "`contents: write` at the workflow level or any job level, AND the " <>
                "write is masked (`2>/dev/null`, `|| true`, `|| echo`, or the step's " <>
                "`continue-on-error: true`). The push " <>
                "is denied, the error is swallowed, and the workflow stays GREEN " <>
                "while recording nothing.",
            action: :report,
            fix_recipe: "grant-contents-write-to-writing-job-and-unmask",
            detail: %{
              fix:
                "Add `permissions: {contents: write}` to the job that performs the " <>
                  "write, and remove the `2>/dev/null` / `|| echo` mask (or the step's " <>
                  "`continue-on-error: true`) so a denied " <>
                  "push fails the job instead of warning."
            }
          }
        ]

      true ->
        [
          %{
            rule: "WH013",
            file: rel,
            severity: :high,
            reason:
              "workflow #{rel} performs a write (push/commit/release/PR) but grants " <>
                "no `contents: write` at the workflow level or any job level — the " <>
                "write will be denied at run time.",
            action: :report,
            fix_recipe: "grant-contents-write-to-writing-job",
            detail: %{
              fix:
                "Add `permissions: {contents: write}` to the job that performs the " <>
                  "write. Do not widen the workflow level if other jobs are correctly " <>
                  "scoped — a job-level block replaces the workflow-level one."
            }
          }
        ]
    end
  end

  @doc """
  Return true when `contents: write` (or `write-all`) is granted at the
  workflow level or at any job level: a `permissions:` value of `write-all`,
  or a `permissions:` mapping whose `contents` is `write`, in any layout
  (`permissions: {contents: write}` is the same grant as the block form).
  Text that only looks like a grant, such as a `run:` script that writes a
  workflow file, is not one.

  It takes the parsed model or workflow text. Text the reader refuses grants
  nothing.
  """
  def grants_contents_write_anywhere?(content) when is_binary(content) do
    case Workflow.parse(content) do
      {:ok, %Workflow{} = workflow} -> grants_contents_write_anywhere?(workflow)
      _ -> false
    end
  end

  def grants_contents_write_anywhere?(%Workflow{permissions: permissions, jobs: jobs}) do
    Enum.any?([permissions | Enum.map(jobs, & &1.permissions)], &grants_contents_write?/1)
  end

  defp grants_contents_write?(nil), do: false

  defp grants_contents_write?(permissions) do
    Workflow.text(permissions) == "write-all" or
      Workflow.text(Kyaml.get(permissions, "contents")) == "write"
  end

  # A write whose failure is swallowed: stderr redirected away, or the
  # command `||`-chained into a warning or a no-op. AGENTS.md §5 — never
  # `2>/dev/null` the thing under test.
  @write_masks [
    ~r/(?:git\s+push|git\s+commit|gh\s+pr\s+(?:create|merge)|gh\s+release\s+(?:create|upload|edit))[^\n]*2>\s*\/dev\/null/,
    ~r/(?:git\s+push|git\s+commit|gh\s+pr\s+(?:create|merge)|gh\s+release\s+(?:create|upload|edit))[^\n]*\|\|\s*(?:true|:)\s*$/m,
    ~r/(?:git\s+push|git\s+commit|gh\s+pr\s+(?:create|merge)|gh\s+release\s+(?:create|upload|edit))[^\n]*\|\|\s*echo/
  ]

  @doc """
  Return true when a write operation's failure is masked, so a denied write
  cannot turn the job red: a shell mask on the write itself, or
  `continue-on-error: true` on the very step that performs the write. A flag
  on a sibling step does not mask this write, and a job-level
  `continue-on-error` is not counted: it is a deliberate, visible job setting
  (standards' github-backup-mirror-reusable.yml documents and surfaces it).

  `content` is a workflow (or a fragment of one). Its steps are read with
  `Hypatia.Workflow`, so only the items of each job's own `steps:` count; a
  fragment the reader cannot read as a workflow is judged by its shell masks
  alone.
  """
  def masked_write?(content) when is_binary(content) do
    shell_masked_write?(content) or
      case Workflow.parse(content) do
        {:ok, %Workflow{jobs: jobs}} ->
          Enum.any?(jobs, fn job -> Enum.any?(job.steps, &masked_step?/1) end)

        _ ->
          false
      end
  end

  defp shell_masked_write?(text), do: Enum.any?(@write_masks, &Regex.match?(&1, text))

  # `continue-on-error: true` as a key of the step itself, on a step that
  # writes. Text deeper in the step (a `run: |` script that writes a workflow
  # file, a `with:` value) is not the step's flag.
  defp masked_step?(%Step{} = step) do
    continued?(step) and Enum.any?(write_values(step), &performs_contents_write?/1)
  end

  defp continued?(%Step{node: node}) do
    match?(%{kind: :bool, value: true}, Kyaml.deref(Kyaml.get(node, "continue-on-error")))
  end

  # ─── Internals ──────────────────────────────────────────────────────

  # `opts` carries a caller's tracked workflow inventory (see
  # `workflow_files/2`); without it every workflow in the tree is read.
  defp workflow_findings(repo_path, opts, rule, check) do
    repo_path
    |> workflow_files(opts)
    |> Enum.flat_map(fn path ->
      rel = Path.relative_to(path, repo_path)

      case Workflow.read(path) do
        {:ok, nil} -> []
        {:ok, workflow} -> check.(rel, workflow)
        {:error, error} -> [workflow_unreadable(rule, rel, error)]
      end
    end)
  end

  defp workflow_unreadable(rule, rel, error) do
    %{
      rule: rule,
      file: rel,
      severity: :warn,
      line: error.line,
      reason:
        "#{rel} could not be read as KYAML (#{error.code} at line #{error.line}, " <>
          "column #{error.column}: #{error.message}), so #{rule} cannot check this workflow",
      action: :report,
      detail: %{
        line: error.line,
        analysis_status: :unreadable,
        parse_error: error.code,
        column: error.column,
        fix: "Correct the located KYAML error and rerun the incomplete analysis."
      }
    }
  end

  defp indent_of(line) do
    case Regex.run(~r/^(\s*)/, line) do
      [_, ws] -> String.length(ws)
      _ -> 0
    end
  end

  @doc """
  Return true when a job body (as produced by the job extractor, header line
  first) has a JOB-LEVEL `uses:` key, i.e. it calls a reusable workflow.
  Step-level `uses:` sits deeper (`- uses:` or under `- name:`) and is not
  matched: only a `uses:` at the job's own key indentation counts.
  """
  def reusable_caller_job?(body) when is_binary(body) do
    keys =
      body
      |> String.split("\n")
      |> Enum.drop(1)
      |> Enum.reject(&(String.trim(&1) == "" or String.starts_with?(String.trim(&1), "#")))

    case keys do
      [] ->
        false

      [first | _] ->
        key_indent = indent_of(first)

        Enum.any?(keys, fn line ->
          indent_of(line) == key_indent and Regex.match?(~r/^\s*uses:\s*\S/, line)
        end)
    end
  end

  defp line_number_for_offset(content, offset) when offset >= 0 do
    content
    |> binary_part(0, min(offset, byte_size(content)))
    |> String.graphemes()
    |> Enum.count(&(&1 == "\n"))
    |> Kernel.+(1)
  end

  # Fixed-length excerpt starting at a BYTE offset (regex match start, so
  # always on a character boundary). Clamps to the remaining bytes —
  # binary_part/3 raises on overrun — and trims any trailing partial
  # UTF-8 sequence so the preview stays Jason-encodable.
  defp byte_preview(content, idx, len) do
    avail = max(byte_size(content) - idx, 0)
    trim_partial_utf8(binary_part(content, idx, min(len, avail)))
  end

  defp trim_partial_utf8(bin) do
    if String.valid?(bin) or byte_size(bin) == 0 do
      bin
    else
      trim_partial_utf8(binary_part(bin, 0, byte_size(bin) - 1))
    end
  end

  defp group_by_severity(findings) do
    findings
    |> Enum.group_by(& &1.severity)
    |> Enum.map(fn {sev, items} -> {sev, length(items)} end)
    |> Map.new()
  end

  defp dispatch_recommendations(findings) do
    Enum.map(findings, fn finding ->
      # Workflow-hardening findings are not auto-fixable in the general
      # case (the fix shape varies per defect class). Always route to
      # sustainabot for advisory.
      confidence =
        case finding.severity do
          :critical -> 0.92
          :high -> 0.85
          :warn -> 0.75
          :info -> 0.60
          _ -> 0.50
        end

      %{
        bot: :sustainabot,
        confidence: confidence,
        rule: finding.rule,
        action: finding.action,
        reason: finding.reason
      }
    end)
  end

  # WH014 is a bounded literal-path check, not a shell interpreter. Tokens
  # keep quoted data separate from control operators. Command substitutions
  # are analysed as commands; quoted examples and comments are not commands.
  @wh014_report_path ~r/\A[A-Za-z0-9_.\/-]+\.(?:json|sarif)\z/
  @wh014_upload ~r/\Agithub\/codeql-action\/upload-sarif@[^ \t]+\z/
  @wh014_workspace "/__wh014_workspace__"

  defp wh014_masked_upload?(%Workflow.Job{} = job, inherited_directory) do
    directory = wh014_default_directory(job.node, inherited_directory)

    job.steps
    |> Enum.reduce_while(MapSet.new(), fn step, tainted ->
      report = wh014_path(Workflow.input(step, "sarif_file"), @wh014_workspace)

      if is_binary(step.uses) and Regex.match?(@wh014_upload, step.uses) and
           not is_nil(report) and MapSet.member?(tainted, report) do
        {:halt, :masked_upload}
      else
        step_directory =
          case Kyaml.get(step.node, "working-directory") do
            nil -> directory
            node -> wh014_directory(Workflow.text(node), @wh014_workspace)
          end

        next =
          if is_nil(step_directory) do
            tainted
          else
            case wh014_run_tokens(step.run) do
              {:ok, tokens} -> wh014_follow_commands(tokens, tainted, step_directory)
              :unknown -> tainted
            end
          end

        {:cont, next}
      end
    end)
    |> Kernel.==(:masked_upload)
  end

  defp wh014_default_directory(node, inherited) do
    case node |> Kyaml.get("defaults") |> Kyaml.get("run") |> Kyaml.get("working-directory") do
      nil -> inherited
      value -> wh014_directory(Workflow.text(value), @wh014_workspace)
    end
  end

  defp wh014_directory(value, base) do
    if is_binary(value) and Regex.match?(~r/\A[A-Za-z0-9_.\/-]+\z/, value),
      do: Path.expand(value, base),
      else: nil
  end

  defp wh014_path(value, directory) do
    if is_binary(value) and Regex.match?(@wh014_report_path, value),
      do: Path.expand(value, directory),
      else: nil
  end

  # The YAML reader already decoded/folded/chomped the scalar. Only this
  # step's own run value enters the bounded shell tokenizer.
  defp wh014_run_tokens(script) when is_binary(script) do
    case wh014_lex(script, :plain, nil, [], false) do
      {:ok, tokens, ""} -> {:ok, tokens}
      _ -> :unknown
    end
  end

  defp wh014_run_tokens(_), do: :unknown

  defp wh014_flush(tokens, nil), do: tokens
  defp wh014_flush(tokens, word), do: [{:word, word} | tokens]

  defp wh014_lex("", :plain, word, tokens, false),
    do: {:ok, Enum.reverse(wh014_flush(tokens, word)), ""}

  defp wh014_lex("", _quote, _word, _tokens, _nested), do: :unknown

  defp wh014_lex(<<")", rest::binary>>, :plain, word, tokens, true),
    do: {:ok, Enum.reverse(wh014_flush(tokens, word)), rest}

  defp wh014_lex(<<"'", rest::binary>>, :single, word, tokens, nested),
    do: wh014_lex(rest, :plain, word, tokens, nested)

  defp wh014_lex(<<"'", rest::binary>>, :plain, word, tokens, nested),
    do: wh014_lex(rest, :single, word || "", tokens, nested)

  defp wh014_lex(<<"\"", rest::binary>>, :double, word, tokens, nested),
    do: wh014_lex(rest, :plain, word, tokens, nested)

  defp wh014_lex(<<"\"", rest::binary>>, :plain, word, tokens, nested),
    do: wh014_lex(rest, :double, word || "", tokens, nested)

  defp wh014_lex(<<"\\\r\n", rest::binary>>, quote, word, tokens, nested)
       when quote in [:plain, :double],
       do: wh014_lex(rest, quote, word, tokens, nested)

  defp wh014_lex(<<"\\\n", rest::binary>>, quote, word, tokens, nested)
       when quote in [:plain, :double],
       do: wh014_lex(rest, quote, word, tokens, nested)

  defp wh014_lex(<<"\\", char::utf8, rest::binary>>, :plain, word, tokens, nested),
    do: wh014_lex(rest, :plain, (word || "") <> <<char::utf8>>, tokens, nested)

  defp wh014_lex(<<"\\", char::utf8, rest::binary>>, :double, word, tokens, nested)
       when char in [36, 96, 34, 92],
       do: wh014_lex(rest, :double, (word || "") <> <<char::utf8>>, tokens, nested)

  # $$ expands to the shell PID. Its second dollar is not the start of a
  # command substitution in printed text such as "$$(jq ... || echo 0)".
  defp wh014_lex(<<"$$", rest::binary>>, quote, word, tokens, nested)
       when quote in [:plain, :double],
       do: wh014_lex(rest, quote, (word || "") <> "$$", tokens, nested)

  # Arithmetic expansion has different token rules and is outside the
  # command-substitution grammar. Do not interpret its data as commands.
  defp wh014_lex(<<"$((", _rest::binary>>, quote, _word, _tokens, _nested)
       when quote in [:plain, :double],
       do: :unknown

  defp wh014_lex(<<"$(", rest::binary>>, quote, word, tokens, nested)
       when quote in [:plain, :double] do
    case wh014_lex(rest, :plain, nil, [], true) do
      {:ok, inner, tail} ->
        wh014_lex(tail, quote, (word || "") <> "$()", [{:nested, inner} | tokens], nested)

      _ ->
        :unknown
    end
  end

  defp wh014_lex(<<"(", rest::binary>>, :plain, word, tokens, nested) do
    case wh014_lex(rest, :plain, nil, [], true) do
      {:ok, inner, tail} ->
        wh014_lex(tail, :plain, nil, [{:nested, inner} | wh014_flush(tokens, word)], nested)

      _ ->
        :unknown
    end
  end

  # A here-document needs its own grammar. Do not read its data as shell
  # commands or claim that this run's dynamic flow has been analysed.
  defp wh014_lex(<<"<<", _rest::binary>>, :plain, _word, _tokens, _nested), do: :unknown

  defp wh014_lex(<<"#", rest::binary>>, :plain, nil, tokens, nested) do
    case String.split(rest, "\n", parts: 2) do
      [_comment, tail] -> wh014_lex("\n" <> tail, :plain, nil, tokens, nested)
      [_comment] -> wh014_lex("", :plain, nil, tokens, nested)
    end
  end

  defp wh014_lex(<<char, rest::binary>>, :plain, word, tokens, nested)
       when char in [?\s, ?\t, ?\r],
       do: wh014_lex(rest, :plain, nil, wh014_flush(tokens, word), nested)

  defp wh014_lex(<<char, rest::binary>>, :plain, word, tokens, nested)
       when char in [?\n, ?;],
       do: wh014_lex(rest, :plain, nil, [:sequence | wh014_flush(tokens, word)], nested)

  defp wh014_lex(<<"||", rest::binary>>, :plain, word, tokens, nested),
    do: wh014_lex(rest, :plain, nil, [:or | wh014_flush(tokens, word)], nested)

  defp wh014_lex(<<"&&", rest::binary>>, :plain, word, tokens, nested),
    do: wh014_lex(rest, :plain, nil, [:and | wh014_flush(tokens, word)], nested)

  defp wh014_lex(<<"&", rest::binary>>, :plain, word, tokens, nested),
    do: wh014_lex(rest, :plain, nil, [:sequence | wh014_flush(tokens, word)], nested)

  defp wh014_lex(<<"|", rest::binary>>, :plain, word, tokens, nested),
    do: wh014_lex(rest, :plain, nil, [:pipe | wh014_flush(tokens, word)], nested)

  # Descriptor duplication is part of this command, not a background '&'.
  # Preserve the boundary without inferring a dynamic descriptor-to-file flow.
  defp wh014_lex(<<redirect, ?&, rest::binary>>, :plain, word, tokens, nested)
       when redirect in [?<, ?>] do
    words =
      if is_binary(word) and Regex.match?(~r/\A[0-9]+\z/, word),
        do: tokens,
        else: wh014_flush(tokens, word)

    wh014_lex(rest, :plain, nil, [:fd_duplicate | words], nested)
  end

  defp wh014_lex(<<">", rest::binary>>, :plain, word, tokens, nested) do
    {kind, rest} =
      if String.starts_with?(rest, ">"),
        do: {:append, String.slice(rest, 1..-1//1)},
        else: {:out, rest}

    {descriptor, words} =
      if word in ["1", "2"],
        do: {word, tokens},
        else: {"1", wh014_flush(tokens, word)}

    wh014_lex(rest, :plain, nil, [{kind, descriptor} | words], nested)
  end

  defp wh014_lex(<<"<", rest::binary>>, :plain, word, tokens, nested),
    do: wh014_lex(rest, :plain, nil, [:input | wh014_flush(tokens, word)], nested)

  defp wh014_lex(<<char::utf8, rest::binary>>, quote, word, tokens, nested),
    do: wh014_lex(rest, quote, (word || "") <> <<char::utf8>>, tokens, nested)

  defp wh014_segments(tokens) do
    {segments, current} =
      Enum.reduce(tokens, {[], []}, fn token, {segments, current} ->
        if token in [:sequence, :and, :or, :pipe] do
          if current == [] do
            {segments, current}
          else
            {[{Enum.reverse(current), token} | segments], []}
          end
        else
          {segments, [token | current]}
        end
      end)

    Enum.reverse([{Enum.reverse(current), :sequence} | segments])
    |> Enum.reject(&(elem(&1, 0) == []))
  end

  defp wh014_follow_commands(tokens, tainted, directory) do
    segments = wh014_segments(tokens)

    segments
    |> Enum.with_index()
    |> Enum.reduce({tainted, []}, fn {{command, separator}, index}, {paths, piped_inputs} ->
      paths =
        Enum.reduce(command, paths, fn
          {:nested, inner}, acc -> wh014_follow_commands(inner, acc, directory)
          _, acc -> acc
        end)

      {words, redirects} = wh014_command_parts(command)
      {inputs, copy_target} = wh014_inputs(words)

      inputs =
        if List.first(words) in ["jq", "cat"] do
          redirected = for {:input, "0", path} <- redirects, do: path
          inputs ++ redirected
        else
          inputs
        end

      inputs = Enum.map(inputs, &wh014_path(&1, directory)) |> Enum.reject(&is_nil/1)
      inputs = if List.first(words) in ["jq", "cat"], do: inputs ++ piped_inputs, else: inputs

      outputs =
        for {kind, "1", value} <- redirects,
            path = wh014_path(value, directory),
            not is_nil(path),
            do: {kind, path}

      outputs =
        case wh014_path(copy_target, directory) do
          nil -> outputs
          path -> [{:out, path} | outputs]
        end

      next_words =
        case Enum.at(segments, index + 1) do
          {next, _} -> next |> wh014_command_parts() |> elem(0)
          nil -> []
        end

      count_mask? = List.first(words) == "jq" and separator == :or and next_words == ["echo", "0"]

      paths = if count_mask?, do: Enum.reduce(inputs, paths, &MapSet.put(&2, &1)), else: paths

      inherited? = Enum.any?(inputs, &MapSet.member?(paths, &1))
      output_mask? = separator == :or and next_words == ["true"]

      paths =
        Enum.reduce(outputs, paths, fn {kind, path}, acc ->
          # Outputs have already passed the JSON/SARIF literal-path boundary.
          if inherited? or output_mask? or (kind == :append and MapSet.member?(acc, path)),
            do: MapSet.put(acc, path),
            else: MapSet.delete(acc, path)
        end)

      {paths, if(separator == :pipe, do: inputs, else: [])}
    end)
    |> elem(0)
  end

  defp wh014_command_parts(tokens), do: wh014_command_parts(tokens, [], [])

  defp wh014_command_parts([{kind, descriptor}, {:word, path} | rest], words, redirects)
       when kind in [:out, :append],
       do: wh014_command_parts(rest, words, [{kind, descriptor, path} | redirects])

  # The target of >& / <& is a descriptor, not an input/output filename.
  defp wh014_command_parts([:fd_duplicate, {:word, _descriptor} | rest], words, redirects),
    do: wh014_command_parts(rest, words, redirects)

  defp wh014_command_parts([:input, {:word, path} | rest], words, redirects),
    do: wh014_command_parts(rest, words, [{:input, "0", path} | redirects])

  defp wh014_command_parts([{:word, word} | rest], words, redirects),
    do: wh014_command_parts(rest, [word | words], redirects)

  defp wh014_command_parts([_ | rest], words, redirects),
    do: wh014_command_parts(rest, words, redirects)

  defp wh014_command_parts([], words, redirects),
    do: {Enum.reverse(words), Enum.reverse(redirects)}

  defp wh014_inputs(["jq" | args]), do: {wh014_jq_inputs(args, false, []), nil}

  defp wh014_inputs(["cat" | args]),
    do: {Enum.reject(args, &String.starts_with?(&1, "-")), nil}

  defp wh014_inputs([command | args]) when command in ["cp", "mv"] do
    case Enum.reject(args, &(&1 in ["-f", "-v", "--"])) do
      [source, target] -> {[source], target}
      _ -> {[], nil}
    end
  end

  defp wh014_inputs(_), do: {[], nil}

  defp wh014_jq_inputs([option, _name, path | rest], filter?, inputs)
       when option in ["--slurpfile", "--rawfile"],
       do: wh014_jq_inputs(rest, filter?, [path | inputs])

  defp wh014_jq_inputs([option, _name, _value | rest], filter?, inputs)
       when option in ["--arg", "--argjson"],
       do: wh014_jq_inputs(rest, filter?, inputs)

  defp wh014_jq_inputs([option, _program | rest], _filter?, inputs)
       when option in ["-f", "--from-file"],
       do: wh014_jq_inputs(rest, true, inputs)

  defp wh014_jq_inputs([option | _], _filter?, _inputs)
       when option in ["--args", "--jsonargs"],
       do: []

  defp wh014_jq_inputs([arg | rest], filter?, inputs) do
    cond do
      String.starts_with?(arg, "-") -> wh014_jq_inputs(rest, filter?, inputs)
      not filter? -> wh014_jq_inputs(rest, true, inputs)
      true -> wh014_jq_inputs(rest, true, [arg | inputs])
    end
  end

  defp wh014_jq_inputs([], _filter?, inputs), do: Enum.reverse(inputs)

  # ── WH014 ───────────────────────────────────────────────────────────────
  # Measured 2026-09-14: this shape DELETED 84 real code-scanning alerts from
  # hyperpolymath/academic-workflow-suite while every run reported success.

  @doc """
  WH014 — a scanner or findings-count failure is masked in a workflow that
  uploads SARIF to GitHub code scanning.

  A failed or incomplete scan must not become a complete empty analysis.
  GitHub reconciles code-scanning uploads against previous analyses for the
  same tool and category, so an empty analysis can close existing alerts.
  For example:

      hypatia-cli.sh scan . --exit-zero > hypatia-findings.json || true
      FINDING_COUNT=$(jq '. | length' hypatia-findings.json 2>/dev/null || echo 0)

  can proceed with a manufactured zero, render a valid SARIF with no results,
  and upload it despite the scanner having failed.

  Measured on 2026-09-14 in `hyperpolymath/academic-workflow-suite`: an analysis
  carrying **84** findings on 09-11 was followed by six green runs uploading
  **0** results, closing all 84.

  The rule reports a masked JSON/SARIF-producing invocation or count (`|| true`,
  `|| echo 0`) only when a visible literal-path chain carries that report
  to the named `sarif_file` of a later code-scanning upload in the same job.
  A masked count of unrelated optional metadata does not establish that
  relationship. Neither does an external converter's name alone.

  Neither `jq -e` nor a non-empty array establishes scanner completion: the
  assertion may inspect unrelated data, or a failed scan may leave partial
  valid findings. Conversely, a complete clean scan may legitimately produce
  an empty array. Preserve the scanner's exit status and findings, reject
  execution or coverage errors, then validate the expected report shape.

  This report-only rule follows literal JSON/SARIF paths through `jq`, `cat`,
  `cp`, `mv` and shell redirections, in extracted step order. It recognises
  `$(...)` command substitutions and backslash-newline continuations, keeps
  independent commands separate, and ignores mask text inside comments or quoted data.
  A known overwrite replaces the earlier path relationship. Literal working
  directories are resolved relative to the workspace.

  This is deliberately bounded: dynamic paths, external script internals,
  cross-job artefacts, arithmetic expansions, here-documents and general shell
  control flow are not analysed. Workflow structure and scalar values come from the
  canonical Workflow model, including aliases and folded/quoted scalars. Missing literal-flow evidence
  means this rule cannot establish its pattern; it is never a scan-completion
  or safety verdict. Do not treat absence of WH014 as assurance.
  """
  def wh014_masked_scanner_upload(repo_path, opts \\ []) do
    repo_path
    |> workflow_files(opts)
    |> Enum.flat_map(fn path ->
      content = File.read!(path)
      rel = Path.relative_to(path, repo_path)

      case Workflow.parse(content, rel) do
        {:ok, nil} -> []
        {:ok, workflow} -> wh014_findings(rel, workflow)
        {:error, error} -> [wh014_unreadable(rel, error)]
      end
    end)
  end

  defp wh014_findings(rel, workflow) do
    directory = wh014_default_directory(workflow.doc, @wh014_workspace)
    affected_jobs = Enum.filter(workflow.jobs, &wh014_masked_upload?(&1, directory))

    if affected_jobs != [] do
      [
        %{
          rule: "WH014",
          line: hd(affected_jobs).line,
          file: rel,
          severity: :high,
          reason:
            "workflow #{rel} has a literal report path from a masked JSON/SARIF-producing " <>
              "command or findings count (`|| true` / `|| echo 0`) to a SARIF upload. A failed or " <>
              "incomplete scan can become an empty SARIF upload that closes existing " <>
              "alerts. An unrelated assertion or non-empty findings array does not " <>
              "establish scanner completion.",
          action: :report,
          fix_recipe: "assert-findings-before-sarif-upload",
          detail: %{
            jobs: Enum.map(affected_jobs, & &1.id),
            analysis_scope: "literal report paths in the same job; not scan-completion evidence",
            fix:
              "Preserve the scanner exit status and reject execution or coverage " <>
                "errors before uploading. For Hypatia, exit 0 is a successful scan, " <>
                "exit 1 carries findings, and exit 2 is an error; retain real findings. " <>
                "Then validate `jq -e 'type == \"array\"' findings.json`, allowing an " <>
                "empty array from a complete scan. Remove `|| true` / `|| echo 0`; " <>
                "never turn a scanner or parsing failure into zero findings."
          }
        }
      ]
    else
      []
    end
  end

  defp wh014_unreadable(rel, error) do
    %{
      rule: "WH014",
      file: rel,
      severity: :warn,
      line: error.line,
      reason:
        "#{rel} could not be read as KYAML (#{error.code} at line #{error.line}, " <>
          "column #{error.column}: #{error.message}), so WH014 cannot check its report uploads",
      action: :report,
      detail: %{
        analysis_status: :unreadable,
        parse_error: error.code,
        column: error.column,
        fix: "Correct the located KYAML error and rerun the scan; this is incomplete analysis."
      }
    }
  end

  # ─── WH015–WH018: Copilot duplicate-concern classes ─────────────────
  # Taught 2027-01-02 from repeated Copilot review concerns across the
  # estate. Each rule is bounded and report-only; WH015/WH017 are advisory
  # (fleet repair, never a blocking gate) until Jonathan promotes them.
  # Already-taught siblings, deliberately not duplicated here: WH008
  # (secrets: inherit), WF028 (moved-repo reusable call), ActionsLock
  # invalid/stale/missing entries, WH014 (masked scanner -> SARIF).

  defp wh_lines(repo_path) do
    repo_path
    |> workflow_files()
    |> Enum.map(fn path ->
      content = File.read!(path)
      {Path.relative_to(path, repo_path), content, String.split(content, "\n")}
    end)
  end

  defp wh_comment?(line), do: String.starts_with?(String.trim_leading(line), "#")

  @doc """
  WH015: a workflow creates an issue/PR/release (gh create, or a POST to
  the issues/pulls API) with no dedup evidence in the same file — no
  prior list/search/view, no idempotency key, ledger or marker — so a
  rerun duplicates it. A create masked with `|| true`/`|| echo` fires
  even with dedup evidence: a 403 is forgotten, nothing is recorded,
  and the next run creates the duplicate the ledger never saw.
  """
  def wh015_non_idempotent_create(repo_path) do
    create_re =
      ~r/\bgh\s+(?:issue|pr|release)\s+create\b|\bgh\s+api\b[^\n]*-X\s*POST[^\n]*\/(?:issues|pulls|comments)\b|\bcurl\b[^\n]*-X\s*POST[^\n]*api\.github\.com[^\n]*\/(?:issues|pulls)\b/

    dedup_re =
      ~r/\bgh\s+(?:issue|pr)\s+(?:list|search|view)\b|idempoten|dedup|ledger|already exists|existing (?:issue|pr|pull)/i

    Enum.flat_map(wh_lines(repo_path), fn {rel, content, lines} ->
      dedup? = Regex.match?(dedup_re, content)

      lines
      |> Enum.with_index(1)
      |> Enum.flat_map(fn {line, line_no} ->
        masked? = Regex.match?(~r/\|\|\s*(?:true|echo)\b/, line)

        if not wh_comment?(line) and Regex.match?(create_re, line) and
             (masked? or not dedup?) do
          [
            %{
              rule: "WH015",
              file: rel,
              severity: :warn,
              advisory: true,
              action: :report,
              reason:
                "workflow #{rel}:#{line_no} creates an issue/PR/release " <>
                  if(masked?,
                    do:
                      "behind `|| true`/`|| echo`, so a 403 is forgotten and a rerun duplicates it",
                    else:
                      "with no dedup check or idempotency ledger in the same workflow, so a rerun duplicates it"
                  ),
              detail: %{
                line: line_no,
                masked: masked?,
                fix:
                  "Check for an existing item first (gh issue/pr list --search with a stable marker), " <>
                    "record the created id in a ledger, and never mask the create: a 403 must stay loud."
              }
            }
          ]
        else
          []
        end
      end)
    end)
  end

  @doc """
  WH016: a job whose shell steps have no runner — `steps:` with neither
  `runs-on:` nor a job-level reusable `uses:` — or the inverse Proven
  reusable-caller shape, a reusable job carrying `runs-on:`/`steps:`.
  Both are startup failures GitHub reports without naming the job shape.
  Read through the canonical Workflow model; an unreadable workflow is
  WH014's finding to report, not guessed at here.
  """
  def wh016_missing_runner_shell(repo_path) do
    Enum.flat_map(wh_lines(repo_path), fn {rel, content, _lines} ->
      case Workflow.parse(content, rel) do
        {:ok, %Workflow{jobs: jobs}} ->
          Enum.flat_map(jobs, fn job ->
            cond do
              is_nil(job.uses) and job.steps != [] and is_nil(job.runs_on) ->
                [wh016_finding(rel, job, :missing_runner)]

              not is_nil(job.uses) and (not is_nil(job.runs_on) or job.steps != []) ->
                [wh016_finding(rel, job, :reusable_job_shape)]

              true ->
                []
            end
          end)

        _ ->
          []
      end
    end)
  end

  defp wh016_finding(rel, job, kind) do
    reason =
      case kind do
        :missing_runner ->
          "workflow #{rel} job `#{job.id}` has shell steps but no `runs-on:` " <>
            "and no reusable `uses:` — no runner ever picks it up"

        :reusable_job_shape ->
          "workflow #{rel} job `#{job.id}` calls a reusable workflow but also " <>
            "carries `runs-on:`/`steps:`, which a reusable job cannot have — " <>
            "the runner and shell belong to the called workflow"
      end

    %{
      rule: "WH016",
      file: rel,
      severity: :warn,
      action: :report,
      reason: reason,
      detail: %{
        line: job.line,
        job: job.id,
        kind: kind,
        fix:
          "Give a steps job its own `runs-on:`; for a reusable call remove " <>
            "`runs-on:`/`steps:`/`shell:` from the caller and pass inputs instead."
      }
    }
  end

  @doc """
  WH017: `hyperpolymath/standards` referenced outside a job-level
  `uses:` line (WF028 owns the reusable call itself) — a checkout
  `repository:`, raw URL or env value naming the old owner. The canon
  moved to `metadatastician/standards` (MovedRepositories); comments
  and former-name guards naming both owners do not fire. This is the
  secret-scanner wrong-org class: a rail fetched from the old owner is
  not coverage.
  """
  def wh017_wrong_org_standards(repo_path) do
    Enum.flat_map(wh_lines(repo_path), fn {rel, _content, lines} ->
      lines
      |> Enum.with_index(1)
      |> Enum.flat_map(fn {line, line_no} ->
        if String.contains?(line, "hyperpolymath/standards") and
             not wh_comment?(line) and
             not Regex.match?(~r/^\s*-?\s*uses:/, line) and
             not String.contains?(line, "metadatastician/standards") and
             not Regex.match?(~r/formerly|moved/i, line) do
          [
            %{
              rule: "WH017",
              file: rel,
              severity: :warn,
              advisory: true,
              action: :report,
              reason:
                "workflow #{rel}:#{line_no} references hyperpolymath/standards " <>
                  "outside a reusable `uses:` — the canon is metadatastician/standards",
              detail: %{
                line: line_no,
                fix:
                  "Re-point the reference to metadatastician/standards at the same pinned revision."
              }
            }
          ]
        else
          []
        end
      end)
    end)
  end

  @doc """
  WH018: a scanner/tool invocation silently falling back — `|| true`,
  `|| echo …` or `|| bash …fallback` — with no loud crash evidence in
  the same workflow (WARNING, CRASH, SEGV, 139, marker). The taught
  pattern (hypatia#1378) is the opposite: report the crash loudly on
  stderr, write a crash marker, run the weaker fallback, and preserve
  the crash status if the fallback is unusable. A crash is never
  masked as a clean scan. WH014 covers the SARIF-upload chain; this
  covers the masking itself.
  """
  def wh018_silent_crash_fallback(repo_path) do
    fallback_re =
      ~r/\b(?:hypatia|scanner|escript|gitleaks|trufflehog|codeql)\b[^\n]*\|\|\s*(?:true|echo|bash|sh)\b|\|\|\s*(?:bash|sh)\s+\S*fallback/

    loud_re = ~r/WARNING|CRASH|SEGV|139|marker/i

    Enum.flat_map(wh_lines(repo_path), fn {rel, content, lines} ->
      if Regex.match?(loud_re, content) do
        []
      else
        lines
        |> Enum.with_index(1)
        |> Enum.flat_map(fn {line, line_no} ->
          if not wh_comment?(line) and Regex.match?(fallback_re, line) do
            [
              %{
                rule: "WH018",
                file: rel,
                severity: :high,
                action: :report,
                reason:
                  "workflow #{rel}:#{line_no} silently falls back from a " <>
                    "scanner/tool failure with no loud crash warning, marker " <>
                    "or preserved crash status — a segfault reads as a clean scan",
                detail: %{
                  line: line_no,
                  fix:
                    "Warn loudly on stderr, write a crash marker, run the fallback, " <>
                      "and preserve the original crash status (e.g. 139) if it is unusable."
                }
              }
            ]
          else
            []
          end
        end)
      end
    end)
  end
end
