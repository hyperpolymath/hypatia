# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.Rules.StructuralDrift do
  @moduledoc """
  Structural drift detection rules.

  Detects repos that have drifted from the canonical RSR file layout,
  including legacy formats (.scm, .hs, .djot), misplaced state files,
  orphan gitlinks, and stale references in documentation/manifests.

  When a violation is found, triggers an INTENSIVE SCAN of the entire
  repo to check for other drift patterns -- because where there's one
  cockroach, there are usually more.

  Dispatches to:
  - rhodibot: auto-fix file moves/renames/deletions
  - echidnabot: intensive semantic analysis after initial finding
  - panicbot: security audit if secrets or unsafe patterns found

  Rule IDs: SD001-SD020
  """

  # ─── SD001: Legacy .scm state files ────────────────────────────────────

  @legacy_scm_files [
    "STATE.scm",
    "META.scm",
    "ECOSYSTEM.scm",
    "AGENTIC.scm",
    "NEUROSYM.scm",
    "PLAYBOOK.scm",
    "LANGUAGES.scm"
  ]

  @doc """
  SD001: Detect .scm state files anywhere in the repo.
  These should have been migrated to descriptile deeds in
  .machine_readable/descriptiles/ (or clauses of the repo chora deed);
  A2ML is fully retired and is not a conversion target.
  Severity: critical (blocks compliance).
  Action: convert to .deed, move to .machine_readable/descriptiles/, delete
  .scm.
  Triggers: intensive scan of entire repo.
  """
  def sd001_legacy_scm(repo_path) do
    findings =
      @legacy_scm_files
      |> Enum.flat_map(fn scm_file ->
        locations = [
          Path.join(repo_path, scm_file),
          Path.join([repo_path, ".machine_readable", scm_file]),
          Path.join([repo_path, ".machine_readable", "6a2", scm_file]),
          Path.join([repo_path, ".machine_readable", "descriptiles", scm_file])
        ]

        locations
        |> Enum.filter(&File.exists?/1)
        |> Enum.map(fn path ->
          %{
            rule: "SD001",
            file: Path.relative_to(path, repo_path),
            severity: :critical,
            reason:
              "Legacy .scm state file -- must be converted to .machine_readable/descriptiles/#{String.replace_suffix(scm_file, ".scm", ".deed")} (or a clause of the repo chora deed)",
            action: :convert_and_move,
            trigger_intensive: true
          }
        end)
      end)

    findings
  end

  # ─── SD002: Trustfile.hs (legacy Haskell format) ───────────────────────

  @doc """
  SD002: Detect Trustfile.hs files anywhere in the repo.
  These should be Trustfile.deed in .machine_readable/contractiles/trust/.
  Severity: high.
  Action: convert to deed, delete .hs.
  Triggers: intensive scan.
  """
  def sd002_trustfile_hs(repo_path) do
    case find_files(repo_path, "Trustfile.hs") do
      [] ->
        []

      files ->
        Enum.map(files, fn path ->
          %{
            rule: "SD002",
            file: Path.relative_to(path, repo_path),
            severity: :high,
            reason:
              "Legacy Trustfile.hs -- must be Trustfile.deed in .machine_readable/contractiles/trust/",
            action: :convert_and_move,
            trigger_intensive: true
          }
        end)
    end
  end

  # ─── SD003: AI.djot (superseded by 0-AI-MANIFEST.deed) ────────────────

  @doc """
  SD003: Detect AI.djot files.
  Superseded by 0-AI-MANIFEST.deed. Content should be merged into gatekeeper.
  Severity: high.
  Action: merge into 0-AI-MANIFEST.deed, delete .djot.
  """
  def sd003_ai_djot(repo_path) do
    case find_files(repo_path, "AI.djot") do
      [] ->
        []

      files ->
        Enum.map(files, fn path ->
          %{
            rule: "SD003",
            file: Path.relative_to(path, repo_path),
            severity: :high,
            reason: "AI.djot superseded by 0-AI-MANIFEST.deed -- merge and delete",
            action: :merge_and_delete,
            trigger_intensive: true
          }
        end)
    end
  end

  # ─── SD004: Retired or misplaced descriptile files ─────────────────────

  @a2ml_state_files [
    "STATE.a2ml",
    "META.a2ml",
    "ECOSYSTEM.a2ml",
    "AGENTIC.a2ml",
    "NEUROSYM.a2ml",
    "PLAYBOOK.a2ml",
    "ANCHOR.a2ml",
    "CLADE.a2ml"
  ]

  @doc """
  SD004: Detect retired A2ML descriptile files, wherever they sit.

  A2ML is fully retired (13/12/2026): no location makes a
  `descriptiles/<NAME>.a2ml` canonical any more, including
  `.machine_readable/descriptiles/` itself. The carriers are the
  descriptile deed `.machine_readable/descriptiles/<NAME>.deed` and the
  corresponding clause of the repo chora deed ((anchor) has no deed
  file; its clause is the only carrier).
  Severity: medium. This is layout drift, not a security finding, so it
  must not block a merge: a repository still on the old layout is not
  unsafe. The finding is `advisory: true`, so the CLI never counts it
  towards exit 1 at any threshold (as WF026, WF027).
  Action: convert to the descriptile deed / chora-deed clause and delete
  the .a2ml (standards D312, D313).
  """
  def sd004_misplaced_a2ml(repo_path) do
    @a2ml_state_files
    |> Enum.flat_map(fn a2ml_file ->
      locations = [
        Path.join(repo_path, a2ml_file),
        Path.join([repo_path, ".machine_readable", a2ml_file]),
        Path.join([repo_path, ".machine_readable", "6a2", a2ml_file]),
        Path.join([repo_path, ".machine_readable", "descriptiles", a2ml_file])
      ]

      locations
      |> Enum.filter(&File.exists?/1)
      |> Enum.map(fn path ->
        %{
          rule: "SD004",
          file: Path.relative_to(path, repo_path),
          severity: :medium,
          advisory: true,
          reason:
            "Retired A2ML descriptile (layout drift, not a security issue); " <>
              "A2ML is fully retired -- convert to " <>
              ".machine_readable/descriptiles/#{String.replace_suffix(a2ml_file, ".a2ml", ".deed")} " <>
              "or the corresponding clause of the repo chora deed, and delete the .a2ml",
          action: :convert_and_delete,
          target:
            ".machine_readable/descriptiles/#{String.replace_suffix(a2ml_file, ".a2ml", ".deed")}"
        }
      end)
    end)
  end

  # ─── SD005: Orphan gitlinks without .gitmodules ────────────────────────

  # When orphan gitlink count exceeds this threshold, actions/checkout
  # post-job cleanup (git submodule foreach) will startup_failure on
  # every gitlink it cannot resolve. Surfaced by the developer-ecosystem
  # fix (hyperpolymath/developer-ecosystem@baab1534): 69 mode-160000 stale
  # gitlinks caused scorecard workflow startup_failure on every push.
  @orphan_gitlink_checkout_failure_threshold 5

  @doc """
  SD005: Detect gitlinks (mode 160000) without corresponding .gitmodules entry.
  This is how stray repos-inside-repos (like svalinn in ats2-tui) happen.
  Bot `git add -A` catches stray clones and creates orphan submodule refs.
  Severity: critical (data corruption risk).
  Action: investigate -- move nested repo to canonical location, remove gitlink.
  Triggers: intensive scan + alert user.

  When the orphan count exceeds #{@orphan_gitlink_checkout_failure_threshold},
  emits one additional summary finding at severity :high with a reason that
  explicitly names the actions/checkout startup_failure risk.
  """
  def sd005_orphan_gitlinks(repo_path) do
    gitmodules_path = Path.join(repo_path, ".gitmodules")
    has_gitmodules = File.exists?(gitmodules_path)

    # Get all gitlinks from git index
    case System.cmd("git", ["ls-files", "--stage"], cd: repo_path) do
      {output, 0} ->
        gitlinks =
          output
          |> String.split("\n", trim: true)
          |> Enum.filter(&String.starts_with?(&1, "160000"))
          |> Enum.map(fn line ->
            # Format: "160000 <hash> <stage>\t<path>"
            line |> String.split("\t") |> List.last()
          end)
          |> Enum.filter(& &1)

        if gitlinks == [] do
          []
        else
          # Check which are in .gitmodules
          gitmodules_content = if has_gitmodules, do: File.read!(gitmodules_path), else: ""

          per_link_findings =
            Enum.flat_map(gitlinks, fn path ->
              if String.contains?(gitmodules_content, "path = #{path}") do
                # Legitimate submodule
                []
              else
                [
                  %{
                    rule: "SD005",
                    file: path,
                    severity: :critical,
                    reason:
                      "Orphan gitlink -- submodule ref without .gitmodules entry. Likely a stray clone caught by bot git-add-all.",
                    action: :investigate,
                    trigger_intensive: true,
                    alert_user: true
                  }
                ]
              end
            end)

          orphan_count = length(per_link_findings)

          # When count > threshold, emit an additional summary finding that
          # explicitly calls out the actions/checkout startup_failure risk.
          # This is the count-level signal that per-link :critical findings
          # don't surface on their own (developer-ecosystem@baab1534 had 69
          # stale gitlinks and scorecard's startup_failure was only diagnosed
          # after manual inspection of the submodule foreach error).
          summary_finding =
            if orphan_count > @orphan_gitlink_checkout_failure_threshold do
              [
                %{
                  rule: "SD005",
                  file: ".git (index)",
                  severity: :high,
                  reason:
                    "#{orphan_count} orphan gitlinks detected -- actions/checkout post-job cleanup " <>
                      "(git submodule foreach) will startup_failure with this many stale refs. " <>
                      "Remove all orphan gitlinks before next push.",
                  action: :investigate,
                  trigger_intensive: true,
                  alert_user: true,
                  count: orphan_count
                }
              ]
            else
              []
            end

          per_link_findings ++ summary_finding
        end

      _ ->
        []
    end
  end

  # ─── SD006: Trustfile example files ────────────────────────────────────

  @doc """
  SD006: Detect Trustfile example/template files that should have been
  removed after customisation.
  Severity: low.
  Action: delete.
  """
  def sd006_trustfile_examples(repo_path) do
    find_files_matching(repo_path, ~r/Trustfile.*example|example.*Trustfile/i)
    |> Enum.map(fn path ->
      %{
        rule: "SD006",
        file: Path.relative_to(path, repo_path),
        severity: :low,
        reason: "Trustfile example/template file -- should be deleted after customisation",
        action: :delete
      }
    end)
  end

  # ─── SD007: Stale references in 0-AI-MANIFEST.deed ────────────────────

  @stale_reference_patterns [
    {~r/STATE\.scm/,
     "References STATE.scm -- should be .machine_readable/descriptiles/STATE.deed or the (status) clause"},
    {~r/META\.scm/, "References META.scm -- should be .machine_readable/descriptiles/META.deed"},
    {~r/ECOSYSTEM\.scm/,
     "References ECOSYSTEM.scm -- should be .machine_readable/descriptiles/ECOSYSTEM.deed"},
    {~r/AGENTIC\.scm/,
     "References AGENTIC.scm -- should be .machine_readable/descriptiles/AGENTIC.deed"},
    {~r/NEUROSYM\.scm/,
     "References NEUROSYM.scm -- should be .machine_readable/descriptiles/NEUROSYM.deed"},
    {~r/PLAYBOOK\.scm/,
     "References PLAYBOOK.scm -- should be .machine_readable/descriptiles/PLAYBOOK.deed"},
    {~r/AI\.djot/, "References AI.djot -- file has been superseded by 0-AI-MANIFEST.deed"},
    {~r/Trustfile\.hs/, "References Trustfile.hs -- should be Trustfile.deed"},
    {~r/(?:STATE|META|ECOSYSTEM|AGENTIC|NEUROSYM|PLAYBOOK|ANCHOR|CLADE)\.a2ml/,
     "References a retired A2ML descriptile -- should be the descriptile .deed or the corresponding chora-deed clause"},
    {~r/0-AI-MANIFEST\.a2ml/,
     "References 0-AI-MANIFEST.a2ml -- A2ML is retired; should be 0-AI-MANIFEST.deed"},
    {~r/\.machine_readable\/6a2\//,
     "References retired .machine_readable/6a2/ -- should be .machine_readable/descriptiles/"}
  ]

  # A mention is provenance, not a stale reference, when a retirement word
  # sits right before it ("was `STATE.a2ml`", "replaces 0-AI-MANIFEST.a2ml")
  # or right after it ("STATE.a2ml (retired)", "META.a2ml, removed").
  # Migration notes name the retired file on purpose, and the estate's
  # migration ledgers ask for exactly that wording.
  @provenance_before ~r/(?i)\b(?:was|were|replaces|replaced|supersedes|superseded|formerly|previously|retired|removed|deleted)\b[\s`'"*_:,(\[]*$/
  @provenance_after ~r/(?i)^[`'"*_\])]*\s*[,;:(\-]?\s*(?:retired|removed|deleted|superseded)\b/

  @doc """
  SD007: Detect stale path references in manifest, README, and documentation files.
  These references point to files that have been moved or renamed.
  Severity: medium.
  Action: update references to canonical paths.

  The rule reads each file line by line. A mention that is provenance (see
  `@provenance_before` and `@provenance_after`) does not count. A line that
  carries an inline `hypatia: allow structural_drift/SD007` directive, or that
  follows one, does not count either. Each pattern still gives at most one
  finding per file, at the first line that counts.
  """
  def sd007_stale_references(repo_path) do
    files_to_check = [
      Path.join(repo_path, "0-AI-MANIFEST.deed"),
      Path.join(repo_path, "README.adoc"),
      Path.join(repo_path, "README.md"),
      Path.join([repo_path, ".claude", "CLAUDE.md"])
    ]

    files_to_check
    |> Enum.filter(&File.exists?/1)
    |> Enum.flat_map(fn file_path ->
      lines = file_path |> File.read!() |> String.split("\n")

      @stale_reference_patterns
      |> Enum.flat_map(fn {pattern, reason} ->
        case sd007_first_live_line(lines, pattern) do
          nil ->
            []

          line ->
            [
              %{
                rule: "SD007",
                file: Path.relative_to(file_path, repo_path),
                line: line,
                severity: :medium,
                reason: reason,
                action: :update_reference
              }
            ]
        end
      end)
    end)
  end

  # The 1-based number of the first line on which `pattern` names a stale
  # path as a live reference, or nil.
  defp sd007_first_live_line(lines, pattern) do
    # Pair each line with the one before it in one pass: indexing the list
    # for the previous line made a long file quadratic in its line count.
    lines
    |> Enum.zip([nil | lines])
    |> Enum.with_index()
    |> Enum.find_value(fn {{line, prev}, idx} ->
      if sd007_live_mention?(line, pattern) and
           not Hypatia.ScannerSuppression.inline_allowed?(
             line,
             prev,
             "structural_drift",
             "SD007"
           ) do
        idx + 1
      end
    end)
  end

  # True when at least one match of `pattern` on `line` is not provenance.
  defp sd007_live_mention?(line, pattern) do
    pattern
    |> Regex.scan(line, return: :index)
    |> Enum.any?(fn [{start, len} | _] ->
      before = binary_part(line, 0, start)
      rest = binary_part(line, start + len, byte_size(line) - start - len)

      not (Regex.match?(@provenance_before, before) or Regex.match?(@provenance_after, rest))
    end)
  end

  # ─── SD008: Unsound formal verification patterns ───────────────────────
  #
  # Historically SD008 carried per-language patterns that were *also* picked
  # up by `Hypatia.Rules.CodeSafety.patterns_for_language/1` — every Idris,
  # Lean, Coq, Haskell, OCaml, Ada/SPARK pattern below was a duplicate of a
  # code_safety entry, so a single intentional `believe_me` would emit one
  # `code_safety/believe_me` finding AND one `structural_drift/SD008` finding
  # for the same line, inflating the count and forcing both into baselines.
  #
  # SD008 now defers to code_safety for any pattern code_safety already
  # covers. The list below holds only cross-language structural drift
  # patterns *not* otherwise reachable via the per-language pattern sets.
  # If you're adding a new per-language proof-bypass pattern, add it to
  # `lib/rules/code_safety.ex` instead.

  @unsound_patterns []

  @doc """
  SD008: Detect unsound formal verification patterns across all proof languages.
  These patterns bypass the guarantees the type/proof system provides.
  Severity: critical.
  Action: replace with proper proofs/implementations.
  Triggers: intensive scan + alert user.
  """
  def sd008_unsound_patterns(repo_path) do
    @unsound_patterns
    |> Enum.flat_map(fn {pattern, extensions, severity, reason} ->
      extensions
      |> Enum.flat_map(fn ext ->
        find_files_with_extension(repo_path, ext)
        |> Enum.flat_map(fn file_path ->
          content = File.read!(file_path)

          if Regex.match?(pattern, content) do
            # Count occurrences for severity escalation
            count = length(Regex.scan(pattern, content))

            [
              %{
                rule: "SD008",
                file: Path.relative_to(file_path, repo_path),
                severity: if(count > 3, do: :critical, else: severity),
                reason: "#{reason} (#{count} occurrence#{if count > 1, do: "s", else: ""})",
                action: :fix_proof,
                count: count,
                trigger_intensive: true,
                alert_user: true
              }
            ]
          else
            []
          end
        end)
      end)
    end)
  end

  # ─── SD009: Missing SPDX headers ──────────────────────────────────────

  @doc """
  SD009: Detect source files missing SPDX-License-Identifier header.
  Checks the first 5 lines of each source file.
  Severity: medium.
  Action: add appropriate SPDX header.
  """
  def sd009_missing_spdx(repo_path) do
    source_extensions = [
      ".idr",
      ".zig",
      ".rs",
      ".res",
      ".ex",
      ".exs",
      ".gleam",
      ".jl",
      ".ncl",
      ".hs",
      ".ads",
      ".adb",
      ".as",
      ".ml",
      ".lean"
    ]

    source_extensions
    |> Enum.flat_map(fn ext ->
      find_files_with_extension(repo_path, ext)
      # Sample -- don't scan every file
      |> Enum.take(5)
      |> Enum.flat_map(fn file_path ->
        case File.read(file_path) do
          {:ok, content} ->
            first_lines = content |> String.split("\n") |> Enum.take(5) |> Enum.join("\n")

            if String.contains?(first_lines, "SPDX-License-Identifier") do
              []
            else
              [
                %{
                  rule: "SD009",
                  file: Path.relative_to(file_path, repo_path),
                  severity: :medium,
                  reason: "Source file missing SPDX-License-Identifier header",
                  action: :add_spdx_header
                }
              ]
            end

          _ ->
            []
        end
      end)
    end)
  end

  # ─── SD010: Tracked node_modules ────────────────────────────────────────

  @doc """
  SD010: Detect node_modules/ directories that are tracked in git.
  These should ALWAYS be in .gitignore and never committed.
  Severity: high (bloats repo, security risk from vendored deps).
  Action: add to .gitignore, remove from tracking.
  """
  def sd010_tracked_node_modules(repo_path) do
    # Check if node_modules exists as a directory in the repo
    node_modules_path = Path.join(repo_path, "node_modules")

    if File.dir?(node_modules_path) do
      # Check if it's tracked by git (not in .gitignore)
      case System.cmd("git", ["ls-files", "node_modules"], cd: repo_path, stderr_to_stdout: true) do
        {output, 0} when output != "" ->
          tracked_count = output |> String.split("\n", trim: true) |> length()

          [
            %{
              rule: "SD010",
              file: "node_modules/",
              severity: :high,
              reason:
                "node_modules/ is tracked in git (#{tracked_count} files) -- must be in .gitignore",
              action: :untrack_and_gitignore,
              trigger_intensive: true
            }
          ]

        _ ->
          []
      end
    else
      # Also check for node_modules in subdirectories (monorepo packages)
      case System.cmd(
             "find",
             [
               repo_path,
               "-maxdepth",
               "3",
               "-type",
               "d",
               "-name",
               "node_modules",
               "-not",
               "-path",
               "*/.git/*"
             ],
             cd: repo_path,
             stderr_to_stdout: true
           ) do
        {output, 0} when output != "" ->
          output
          |> String.split("\n", trim: true)
          |> Enum.flat_map(fn dir ->
            case System.cmd("git", ["ls-files", Path.relative_to(dir, repo_path)],
                   cd: repo_path,
                   stderr_to_stdout: true
                 ) do
              {tracked, 0} when tracked != "" ->
                [
                  %{
                    rule: "SD010",
                    file: Path.relative_to(dir, repo_path) <> "/",
                    severity: :high,
                    reason: "Nested node_modules/ tracked in git -- must be in .gitignore",
                    action: :untrack_and_gitignore,
                    trigger_intensive: true
                  }
                ]

              _ ->
                []
            end
          end)

        _ ->
          []
      end
    end
  end

  # ─── SD011: Missing .gitignore entries ─────────────────────────────────

  @required_gitignore_patterns [
    {"node_modules", "node_modules/"},
    {"_build", "_build/"},
    {"target", "target/"},
    {"deps", "deps/"},
    {"zig-cache", "zig-cache/"},
    {"zig-out", "zig-out/"},
    {".lake", ".lake/"}
  ]

  @doc """
  SD011: Detect directories that exist but aren't in .gitignore.
  Severity: medium.
  Action: add to .gitignore.
  """
  def sd011_missing_gitignore(repo_path) do
    gitignore_path = Path.join(repo_path, ".gitignore")

    gitignore_content =
      case File.read(gitignore_path) do
        {:ok, content} -> content
        _ -> ""
      end

    @required_gitignore_patterns
    |> Enum.flat_map(fn {dir_name, pattern} ->
      dir_path = Path.join(repo_path, dir_name)

      if File.dir?(dir_path) and not String.contains?(gitignore_content, dir_name) do
        [
          %{
            rule: "SD011",
            file: ".gitignore",
            severity: :medium,
            reason: "#{dir_name}/ directory exists but is not in .gitignore -- add '#{pattern}'",
            action: :add_gitignore_entry
          }
        ]
      else
        []
      end
    end)
  end

  # ─── SD012: TOMBSTONE ────────────────────────────────────────────────
  # SD012 was never implemented; gap left between SD011 and SD013
  # during a prior renumbering. Documented as a tombstone (rather than
  # deleted from the sequence) per Hypatia audit 2026-05-28, Part 4.5:
  # reusing the SD012 slot for a fresh rule could collide with an
  # operator's mental model from logs. New rules should take SD014+.

  # ─── SD013: Path-specific gitignore patterns ───────────────────────────

  @path_specific_artifacts [
    {".zig-cache/", ~r|[^\s]*/.zig-cache/|},
    {"zig-out/", ~r|[^\s]*/zig-out/|},
    {"node_modules/", ~r|[^\s]*/node_modules/|},
    {"_build/", ~r|[^\s]*/_build/|},
    {"target/", ~r|[^\s]*/target/|}
  ]

  @doc """
  SD013: Detect path-specific gitignore patterns for build artifacts that
  should be global. For example, `src/path/.zig-cache/` should be `.zig-cache/`
  globally instead.
  Severity: low.
  Action: replace path-specific pattern with global pattern.
  """
  def sd013_path_specific_gitignore(repo_path) do
    gitignore_path = Path.join(repo_path, ".gitignore")

    case File.read(gitignore_path) do
      {:ok, content} ->
        @path_specific_artifacts
        |> Enum.flat_map(fn {global_pattern, path_regex} ->
          matches =
            content
            |> String.split("\n", trim: true)
            |> Enum.reject(&String.starts_with?(String.trim(&1), "#"))
            |> Enum.filter(&Regex.match?(path_regex, &1))

          Enum.map(matches, fn line ->
            %{
              rule: "SD013",
              file: ".gitignore",
              severity: :low,
              reason:
                "Path-specific gitignore pattern '#{String.trim(line)}' -- use global '#{global_pattern}' instead",
              action: :globalise_gitignore_pattern,
              detail: %{current: String.trim(line), recommended: global_pattern}
            }
          end)
        end)

      _ ->
        []
    end
  end

  # ─── SD014: SafeDOMExample dialect mismatch (.res lingers without .affine) ───

  @doc """
  SD014: Detect `examples/SafeDOMExample.res` lingering in repos that
  haven't picked up the canonical AffineScript version
  `examples/SafeDOMExample.affine` (lives in burble/main since the
  2026-05 ReScript→AffineScript migration).

  Three states:
    * `.res` only → `:fail` (dialect_mismatch) — repo carries the legacy
      ReScript variant with no AffineScript replacement.
    * Both `.res` and `.affine` → `:warn` (both_dialects) — delete the
      `.res` copy; the `.affine` is canonical.
    * `.affine` only or neither → no finding.

  Origin: dominant per-PR failure class on the otpiser#11 + 48-PR
  sweep was `governance / Language / package anti-pattern policy`
  firing on `examples/SafeDOMExample.res`. Template repos kept
  regenerating it; this rule catches the long tail. See
  hyperpolymath/hypatia#336.
  """
  def sd014_safedom_example_dialect(repo_path) do
    res_path = Path.join(repo_path, "examples/SafeDOMExample.res")
    affine_path = Path.join(repo_path, "examples/SafeDOMExample.affine")
    has_res = File.exists?(res_path)
    has_affine = File.exists?(affine_path)

    cond do
      has_res and not has_affine ->
        [
          %{
            rule: "SD014",
            type: :safedom_example_dialect_mismatch,
            file: "examples/SafeDOMExample.res",
            severity: :high,
            reason:
              "examples/SafeDOMExample.res lingers without the canonical " <>
                "AffineScript replacement examples/SafeDOMExample.affine. " <>
                "ReScript is banned in new code as of 2026-04-30 " <>
                "(estate policy); the canonical .affine version lives in " <>
                "burble/main. The governance/language-policy check fires " <>
                "on every push until the .res is replaced.",
            action: :replace_safedom_with_affine,
            trigger_intensive: false
          }
        ]

      has_res and has_affine ->
        [
          %{
            rule: "SD014",
            type: :safedom_example_both_dialects,
            file: "examples/SafeDOMExample.res",
            severity: :medium,
            reason:
              "Both examples/SafeDOMExample.res and " <>
                "examples/SafeDOMExample.affine are present. The .affine " <>
                "is canonical; delete the .res copy.",
            action: :delete_legacy_safedom_res,
            trigger_intensive: false
          }
        ]

      true ->
        []
    end
  end

  # ─── Comprehensive scan (triggered by any finding) ─────────────────────

  @doc """
  Run ALL structural drift checks on a repo.
  If any finding has trigger_intensive: true, escalates to echidnabot
  for deep semantic analysis of the entire repo.
  """
  def scan(repo_path) do
    findings =
      sd001_legacy_scm(repo_path) ++
        sd002_trustfile_hs(repo_path) ++
        sd003_ai_djot(repo_path) ++
        sd004_misplaced_a2ml(repo_path) ++
        sd005_orphan_gitlinks(repo_path) ++
        sd006_trustfile_examples(repo_path) ++
        sd007_stale_references(repo_path) ++
        sd008_unsound_patterns(repo_path) ++
        sd009_missing_spdx(repo_path) ++
        sd010_tracked_node_modules(repo_path) ++
        sd011_missing_gitignore(repo_path) ++
        sd013_path_specific_gitignore(repo_path) ++
        sd014_safedom_example_dialect(repo_path) ++
        sd022_stale_path_after_rename(repo_path) ++
        sd023_state_a2ml_divergence(repo_path) ++
        sd024_retired_descriptile_policy(repo_path)

    needs_intensive = Enum.any?(findings, & &1[:trigger_intensive])
    needs_alert = Enum.any?(findings, & &1[:alert_user])

    %{
      findings: findings,
      total: length(findings),
      by_severity: group_by_severity(findings),
      trigger_intensive: needs_intensive,
      alert_user: needs_alert,
      dispatch: determine_dispatch(findings)
    }
  end

  # ─── Helpers ───────────────────────────────────────────────────────────

  @doc """
  SD024: Detect executable policy that requires a retired A2ML descriptile.

  A2ML is fully retired, so a check for any `descriptiles/<NAME>.a2ml`
  (or the older `.machine_readable/<NAME>.a2ml` / `6a2/` paths) can never
  be satisfied by a canonical tree, and SD004 flags the file it demands.
  Report the policy file for reference repair; do not suggest recreating the
  retired file. Documentation and commented examples are outside this rule.
  """
  def sd024_retired_descriptile_policy(repo_path) do
    files =
      Hypatia.FileNames.with_suffix(Path.join(repo_path, ".github/workflows"), [".yml", ".yaml"]) ++
        Hypatia.FileNames.with_suffix(Path.join(repo_path, "scripts"), [".sh"]) ++
        Hypatia.FileNames.with_suffix(Path.join(repo_path, ".githooks"), [".sh"]) ++
        Enum.map(["Justfile", "justfile"], &Path.join(repo_path, &1))

    Enum.flat_map(files, fn file ->
      case File.read(file) do
        {:ok, content} ->
          content
          |> String.split("\n")
          |> Enum.with_index(1)
          |> Enum.flat_map(fn {line, number} ->
            legacy =
              ~r/\.machine_readable\/(?:descriptiles\/|6a2\/)?(?:STATE|META|ECOSYSTEM|AGENTIC|NEUROSYM|PLAYBOOK|ANCHOR|CLADE)\.a2ml/

            # Quoted examples are prose, but quoted literal paths and shell
            # command substitutions still participate in executable checks.
            code =
              Regex.replace(~r/"(?:\\.|[^"\\])*"|'[^']*'/, line, fn quoted ->
                value = String.slice(quoted, 1, String.length(quoted) - 2)

                if Regex.match?(~r/^#{legacy.source}$/, value) or
                     (String.starts_with?(quoted, "\"") and
                        (String.contains?(value, "$(") or String.contains?(value, "`"))) do
                  value
                else
                  " "
                end
              end)

            if not String.starts_with?(String.trim_leading(line), "#") and
                 Regex.match?(~r/(?:\s-f\s|\s-e\s|check_file\s)/, code) and
                 Regex.match?(legacy, code) do
              [
                %{
                  rule: "SD024",
                  file: Path.relative_to(file, repo_path),
                  line: number,
                  severity: :high,
                  reason:
                    "CI policy requires a retired A2ML descriptile; align the check with the descriptile .deed or the chora-deed clause",
                  category: "RetiredDescriptilePolicy",
                  action: :update_reference,
                  recipe_id: "recipe-retired-descriptile-policy",
                  fix_script: "fix-retired-descriptile-policy.sh"
                }
              ]
            else
              []
            end
          end)

        {:error, _} ->
          []
      end
    end)
  end

  defp group_by_severity(findings) do
    findings
    |> Enum.group_by(& &1.severity)
    |> Enum.map(fn {sev, items} -> {sev, length(items)} end)
    |> Map.new()
  end

  defp determine_dispatch(findings) do
    cond do
      Enum.any?(findings, &(&1.severity == :critical)) ->
        [:rhodibot, :echidnabot, :panicbot]

      Enum.any?(findings, &(&1.severity == :high)) ->
        [:rhodibot, :echidnabot]

      Enum.any?(findings, &(&1.severity == :medium)) ->
        [:rhodibot]

      true ->
        [:sustainabot]
    end
  end

  defp find_files(repo_path, filename) do
    case System.cmd(
           "find",
           [repo_path, "-maxdepth", "4", "-name", filename, "-not", "-path", "*/.git/*"],
           stderr_to_stdout: true
         ) do
      {output, 0} -> output |> String.split("\n", trim: true)
      _ -> []
    end
  end

  defp find_files_matching(repo_path, regex) do
    case System.cmd(
           "find",
           [
             repo_path,
             "-maxdepth",
             "4",
             "-type",
             "f",
             "-not",
             "-path",
             "*/.git/*",
             "-not",
             "-path",
             "*/node_modules/*",
             "-not",
             "-path",
             "*/target/*",
             "-not",
             "-path",
             "*/_build/*"
           ],
           stderr_to_stdout: true
         ) do
      {output, 0} ->
        output
        |> String.split("\n", trim: true)
        |> Enum.filter(fn path -> Regex.match?(regex, Path.basename(path)) end)

      _ ->
        []
    end
  end

  defp find_files_with_extension(repo_path, ext) do
    src_dirs =
      [
        Path.join(repo_path, "src"),
        Path.join(repo_path, "lib"),
        Path.join(repo_path, "ffi")
      ]
      |> Enum.filter(&File.dir?/1)

    case src_dirs do
      [] ->
        []

      dirs ->
        dirs
        |> Enum.flat_map(fn dir ->
          case System.cmd(
                 "find",
                 [
                   dir,
                   "-maxdepth",
                   "5",
                   "-name",
                   "*#{ext}",
                   "-not",
                   "-path",
                   "*/.git/*",
                   "-not",
                   "-path",
                   "*/node_modules/*",
                   "-not",
                   "-path",
                   "*/target/*",
                   "-not",
                   "-path",
                   "*/_build/*",
                   "-not",
                   "-path",
                   "*/deps/*"
                 ],
                 stderr_to_stdout: true
               ) do
            {output, 0} -> output |> String.split("\n", trim: true)
            _ -> []
          end
        end)
    end
  end

  # ─── SD021: Workflow trigger references a non-existent branch (#363) ───
  #
  # `on.push.branches` / `on.pull_request.branches` entries that don't
  # resolve to a real branch are dead config (consolidation drift). Globs
  # and the default branch are exempt. The actual-branch list is injected by
  # the caller (git index / GitHub API). Cohort hypatia#333, pattern 4.
  @doc """
  SD021: flag workflow trigger branch refs that aren't real branches.

  `actual_branches` is the repo's live branch list (injected). Glob patterns
  and `opts[:default_branch]` (default `"main"`) are exempt. Returns one
  finding per (file, dead-branch).
  """
  def check_workflow_branch_refs(workflow_contents, actual_branches, opts \\ []) do
    default = Keyword.get(opts, :default_branch, "main")

    Enum.flat_map(workflow_contents, fn {file, content} ->
      content
      |> trigger_branches()
      |> Enum.filter(fn b ->
        b != default and not String.contains?(b, "*") and b not in actual_branches
      end)
      |> Enum.uniq()
      |> Enum.map(fn b ->
        %{
          rule: "SD021",
          file: file,
          severity: :low,
          reason:
            "workflow trigger references branch `#{b}`, which is not a real branch in this repo (dead config / consolidation drift)",
          action: :update_reference,
          branch: b
        }
      end)
    end)
  end

  defp trigger_branches(content) do
    inline =
      ~r/branches(?:-ignore)?:\s*\[([^\]]+)\]/
      |> Regex.scan(content)
      |> Enum.flat_map(fn [_, inner] -> String.split(inner, ",") end)
      |> Enum.map(&(&1 |> String.trim() |> String.trim("\"") |> String.trim("'")))

    block = content |> String.split("\n") |> branch_block_items(false, [])
    Enum.reject(inline ++ block, &(&1 == ""))
  end

  defp branch_block_items([], _in?, acc), do: Enum.reverse(acc)

  defp branch_block_items([line | rest], in?, acc) do
    item = Regex.run(~r/^\s*-\s*['"]?([A-Za-z0-9._\/*-]+)['"]?\s*$/, line)

    cond do
      Regex.match?(~r/^\s*branches(?:-ignore)?:\s*$/, line) -> branch_block_items(rest, true, acc)
      in? and Regex.match?(~r/^\s*#/, line) -> branch_block_items(rest, true, acc)
      in? and item != nil -> branch_block_items(rest, true, [Enum.at(item, 1) | acc])
      true -> branch_block_items(rest, false, acc)
    end
  end

  # ─── SD022: Stale path references after directory rename ───────────────
  #
  # When a source directory is renamed (e.g. `src/ephapax/` → `src/paint_core/`
  # in a single commit), trailing-edge documentation references frequently
  # outlive the rename. This rule scans docs for `src/<dir>/` references and
  # flags any whose `<dir>` is NOT a real directory in the current tree.
  #
  # Discovered on JoshuaJewell/paint-type 2026-06-02: PR #48 renamed
  # src/ephapax → src/paint_core in the Cargo workspace; 25 docs (49
  # occurrences) still pointed at the old path. Caught by manual sweep
  # in PR #49. This rule prevents the next recurrence.
  #
  # Exemption: CHANGELOG.md (historical references are documentation, not
  # drift) and anything under `third_party/` or `vendor/` (vendored).

  @doc """
  SD022: Detect documentation that references a `src/<dir>/` path
  whose `<dir>` is not a real directory in the current tree.

  Severity: medium (doc-only; doesn't break the build, but misleads readers).
  Action: sed sweep `s|src/<stale-dir>|src/<new-dir>|g` once the rename
  target is identified (typically via `git log --diff-filter=R`).
  Triggers: intensive scan (where one rename-drift hits, others follow).
  """
  def sd022_stale_path_after_rename(repo_path) do
    # `real_basenames` = every <name> for which a directory `**/src/<name>`
    # (or root `src/<name>`) exists ANYWHERE in the tree. A `src/<dir>/`
    # reference that resolves to such a directory is real — it was merely
    # written unanchored (crate-relative `scripts/x/src/bin`, doc-relative
    # `ffi/zig` → `src/connectors`, or prefixed `cli/src/commands`). Only a
    # `<dir>` that exists nowhere is a drift candidate.
    {real_basenames, _top_dirs} = src_dir_index(repo_path)

    if MapSet.size(real_basenames) == 0 and not File.dir?(Path.join(repo_path, "src")) do
      []
    else
      # Corpus / vendored / historical docs cite paths that are illustrative by
      # nature (training subjects, foreign examples), not this tree's layout.
      # Mirror the universal exemptions in lib/hypatia/scanner_suppression.ex.
      corpus_prefixes = [
        ".audittraining/",
        "test/",
        "tests/",
        "integration/fixtures/",
        "test/fixtures/",
        "tests/fixtures/",
        "scripts/fix-scripts/",
        "third_party/",
        # The same class under its other usual name. A vendored copy is kept byte
        # for byte, so its paths name the upstream tree and cannot be edited here.
        # Measured 2026-12-25 on proven-tests-and-benches: the vendored
        # TESTING-TAXONOMY.adoc quotes echidna's `src/rust/` and fired.
        "vendor/",
        # Archived session notes record the tree AS IT WAS. A path that was
        # valid when written is not rename drift; "fixing" it would falsify
        # the record.
        "docs/archive/"
      ]

      find_files_by_ext(repo_path, [
        ".md",
        ".adoc",
        ".txt",
        ".deed",
        ".contractile",
        ".toml",
        ".twasm"
      ])
      |> Enum.reject(fn rel ->
        rel == "CHANGELOG.md" or Enum.any?(corpus_prefixes, &String.starts_with?(rel, &1)) or
          nested_project_doc?(repo_path, rel) or planning_doc?(rel)
      end)
      |> Enum.flat_map(fn rel ->
        path = Path.join(repo_path, rel)

        case File.read(path) do
          {:ok, raw} ->
            content = strip_full_line_comments(raw, Path.extname(rel))

            # A REPOSITORY-qualified `src/<dir>/` (`panic-attack:src/aggregate/`,
            # `hyperpolymath/proven:src/lib/`) names that repository's tree, not
            # this one (ptb#78), so the qualifier colon is neutralised to a
            # slash before scanning and the lookbehind below then skips it like
            # any path-segment prefix. AsciiDoc macro calls (`link:src/…[]`,
            # `xref:src/…[]`, `include:src/…[]`, …) DO reference this repo's
            # tree, so they are explicitly preserved and still checked.
            content =
              Regex.replace(
                ~r{\b(?!(?:link|xref|image|video|audio|include|download|pass):)[A-Za-z0-9_][A-Za-z0-9_./-]*:src/},
                content,
                fn m -> String.replace(m, ":src/", "/src/") end
              )

            # Negative lookbehind: only a *repo-root-relative* `src/<dir>/`
            # is rename-drift. A `src/` preceded by another path segment
            # (`vcl-ut/src/bridges/`, `cli/src/commands/`, `echidna/src/rust/`,
            # `integration/src/ci_simulation/`, `examples/nestjs/src/i18n/`)
            # belongs to that other tree/crate/repo, not this repo's `src/`.
            ~r{(?<![\w./-])src/([A-Za-z0-9_][A-Za-z0-9_-]*)/}
            |> Regex.scan(content)
            |> Enum.map(fn [_, dir] -> dir end)
            |> Enum.uniq()
            |> Enum.reject(fn dir ->
              # Real repo-root `src/<dir>/`, OR a crate-/module-relative
              # reference that resolves against the referencing file's OWN
              # directory (e.g. a `scripts/<crate>/Cargo.toml` declaring
              # `path = "src/bin/…"`, or `ffi/zig/README.adoc` describing
              # its sibling `src/connectors/`). Only a reference that
              # resolves NOWHERE is genuine post-rename drift.
              MapSet.member?(real_basenames, dir) or
                File.dir?(Path.join([repo_path, Path.dirname(rel), "src", dir])) or
                not describes_a_local_src_tree?(repo_path, rel)
            end)
            |> Enum.map(fn stale_dir ->
              %{
                rule: "SD022",
                file: rel,
                severity: :medium,
                reason:
                  "doc references `src/#{stale_dir}/` but no such directory exists in the tree (likely surviving a directory rename)",
                action: :rename_sweep,
                stale_dir: stale_dir,
                trigger_intensive: true
              }
            end)

          _ ->
            []
        end
      end)
    end
  end

  # A root-relative `src/<dir>/` can only be rename drift of a tree that HAS a
  # `src/`: the repo root's, or the referencing doc's own directory's. In a
  # repo with neither (standards: an estate-level repo whose specs and audits
  # quote OTHER repos' layouts, e.g. the k9 spec's `src/tea/` example), the
  # reference describes a foreign tree and cannot drift here. This was the
  # single largest SD022 false-positive class — 34 baselined entries in
  # standards alone (standards#945).
  defp describes_a_local_src_tree?(repo_path, rel) do
    File.dir?(Path.join(repo_path, "src")) or
      File.dir?(Path.join([repo_path, Path.dirname(rel), "src"]))
  end

  # A plan or roadmap describes the tree as it WILL be: the paths it lists are
  # files a work package is to create, not paths that survived a rename. It is
  # the mirror of CHANGELOG.md, which records the tree as it WAS; neither
  # describes the current layout, so neither can show rename drift.
  #
  # Measured 2026-11-15 on bactrian#37: docs/status/BACTRIAN-ULTRAPLAN.adoc
  # lists `src/driver/`, `src/ppx/` and `src/frontend/` under a work package's
  # "Files:" line. None exists yet, so SD022 fired three times on a correct plan.
  #
  # Recognised by name only: a file-name segment ending in PLAN (PLAN,
  # ULTRAPLAN, IMPLEMENTATION-PLAN) or equal to ROADMAP, or a directory named
  # plan/plans/roadmap. EXPLAINME and other current-state docs stay in scope.
  defp planning_doc?(rel) do
    segments = fn s -> s |> String.upcase() |> String.split(~r/[-_.\s]+/, trim: true) end

    name_hit =
      rel
      |> Path.basename()
      |> Path.rootname()
      |> segments.()
      |> Enum.any?(&(&1 == "ROADMAP" or String.ends_with?(&1, "PLAN")))

    dir_hit =
      rel
      |> Path.dirname()
      |> Path.split()
      |> Enum.any?(&(String.downcase(&1) in ["plan", "plans", "roadmap"]))

    name_hit or dir_hit
  end

  # Drop whole-line comments before matching. A commented-out example is not a
  # live claim about the tree.
  #
  # Measured 2026-07-29 on gitbot-fleet's .machine_readable/INTENT.contractile,
  # where SD022 fired on
  #
  #     ; "src/abi/ - formal proofs, changes require re-verification"
  #
  # inside a `; *REMINDER: List areas where LLMs should check...*` block --
  # template boilerplate, entirely commented out. Same family as the known
  # unwrap-rule-matches-comments defect.
  #
  # Deliberately conservative: only `;` (scheme-shaped contractile/twasm) and
  # `#` in TOML-shaped files. Markdown/AsciiDoc are left alone, since `#` there
  # is a heading and may legitimately carry a path.
  defp strip_full_line_comments(content, ext) do
    leaders =
      case ext do
        e when e in [".contractile", ".twasm", ".deed"] -> [";"]
        e when e in [".toml"] -> ["#", ";"]
        _ -> []
      end

    if leaders == [] do
      content
    else
      content
      |> String.split("\n")
      |> Enum.reject(fn line ->
        t = String.trim_leading(line)
        Enum.any?(leaders, &String.starts_with?(t, &1))
      end)
      |> Enum.join("\n")
    end
  end

  # A doc inside a NESTED PROJECT ROOT (a subdirectory carrying its own build
  # manifest) describes THAT project, whose layout is governed by its own
  # repository -- not by this one. Reporting its paths as this repo's rename
  # drift is noise the mirror cannot act on.
  #
  # Measured 2026-07-29 on gitbot-fleet: `bots/echidnabot/` is a vendored copy
  # of the standalone echidnabot repo. Its CANONICAL_SOURCE.md documents
  # `src/abi/` and states in the same table that the ABI namespace is
  # "owner-managed in standalone; fleet does not need it for deploy". `src/abi/`
  # exists upstream and is deliberately absent here, so SD022 fired on a doc
  # that is correct. 10 of 11 findings in that repo were this shape.
  #
  # Only subtrees BELOW the repo root count -- a root manifest means the repo
  # itself is the project, and its drift is in scope.
  defp nested_project_doc?(repo_path, rel) do
    manifests = ["Cargo.toml", "mix.exs", "package.json", "go.mod", "pyproject.toml"]

    rel
    |> Path.dirname()
    |> Path.split()
    |> Enum.scan(fn seg, acc -> Path.join(acc, seg) end)
    |> Enum.reject(&(&1 in [".", ""]))
    |> Enum.any?(fn dir ->
      Enum.any?(manifests, &File.exists?(Path.join([repo_path, dir, &1])))
    end)
  end

  # Index every `**/src/<name>` directory in the tracked tree (via the file
  # list, so it respects .gitignore and skips _build/deps), returning the set
  # of <name> basenames plus the set of real top-level directory names.
  defp src_dir_index(repo_path) do
    files =
      case System.cmd("git", ["-C", repo_path, "ls-files"], stderr_to_stdout: true) do
        {output, 0} -> String.split(output, "\n", trim: true)
        _ -> []
      end

    Enum.reduce(files, {MapSet.new(), MapSet.new()}, fn rel, {bases, tops} ->
      segs = String.split(rel, "/")

      tops =
        case segs do
          [_single] -> tops
          [top | _] -> MapSet.put(tops, top)
          _ -> tops
        end

      bases =
        segs
        |> Enum.chunk_every(2, 1, :discard)
        |> Enum.reduce(bases, fn
          ["src", name], acc -> MapSet.put(acc, name)
          _, acc -> acc
        end)

      {bases, tops}
    end)
  end

  # ─── SD023: STATE.a2ml divergence (canonical vs retired) ───────────────
  #
  # Both `.machine_readable/descriptiles/STATE.a2ml` and
  # `.machine_readable/6a2/STATE.a2ml` are retired (A2ML is fully
  # replaced by `.deed`). When both exist and their `last-updated`
  # fields disagree, the conversion to STATE.deed / the (status) clause
  # must take the freshest, or consumers see the wrong reality.
  #
  # Discovered on JoshuaJewell/paint-type 2026-06-02: two state files had
  # diverged. Caught by manual sweep; PR #49 unified them.

  @doc """
  SD023: Detect divergence between the two retired STATE.a2ml copies
  (`.machine_readable/descriptiles/` and `.machine_readable/6a2/`)
  when both exist.

  Severity: medium (one is stale; the deed conversion must take the
  freshest).
  Action: convert the freshest copy to STATE.deed / the (status)
  clause and remove both .a2ml copies.
  """
  def sd023_state_a2ml_divergence(repo_path) do
    canonical = Path.join([repo_path, ".machine_readable", "descriptiles", "STATE.a2ml"])
    legacy = Path.join([repo_path, ".machine_readable", "6a2", "STATE.a2ml"])

    with true <- File.exists?(canonical),
         true <- File.exists?(legacy),
         {:ok, canonical_content} <- File.read(canonical),
         {:ok, legacy_content} <- File.read(legacy) do
      canonical_date = extract_last_updated(canonical_content)
      legacy_date = extract_last_updated(legacy_content)

      cond do
        canonical_date == nil or legacy_date == nil ->
          []

        canonical_date == legacy_date ->
          []

        true ->
          [
            %{
              rule: "SD023",
              file:
                ".machine_readable/descriptiles/STATE.a2ml + .machine_readable/6a2/STATE.a2ml",
              severity: :medium,
              reason:
                "STATE.a2ml divergence: descriptiles/ last-updated=#{canonical_date}, 6a2/ last-updated=#{legacy_date}. Convert the freshest copy to STATE.deed / the (status) clause and remove both retired .a2ml copies.",
              action: :retire_legacy_state,
              canonical_last_updated: canonical_date,
              legacy_last_updated: legacy_date,
              trigger_intensive: false
            }
          ]
      end
    else
      _ -> []
    end
  end

  defp extract_last_updated(content) do
    # Matches both TOML (`last-updated = "2026-06-02"`) and Scheme
    # (`(last-updated "2026-06-02")`) variants.
    case Regex.run(~r/last[-_]updated\s*[=\s]\s*"([^"]+)"/, content) do
      [_, date] -> date
      _ -> nil
    end
  end

  defp find_files_by_ext(repo_path, exts) do
    case System.cmd("git", ["-C", repo_path, "ls-files"], stderr_to_stdout: true) do
      {output, 0} ->
        output
        |> String.split("\n", trim: true)
        |> Enum.filter(fn rel -> Path.extname(rel) in exts end)

      _ ->
        []
    end
  end
end
