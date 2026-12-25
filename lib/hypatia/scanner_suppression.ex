# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.ScannerSuppression do
  @moduledoc """
  Provenance-aware suppression for the Hypatia scanner.

  The scanner has no innate concept of "this file is a fixture / training
  corpus / known-safe pattern reference," so secret-detection and other
  pattern rules re-discover their own training data and fixtures as findings
  (e.g. `.audittraining/` documents, `lib/rules/security_errors.ex` where the
  patterns themselves live, `scripts/fix-scripts/fix-hardcoded-secrets.sh`).

  This module centralises:

    * Built-in default exemption globs for rules that are content-pattern
      rather than logic-driven (i.e. secret detection, hardcoded credential
      detection). These are deliberately narrow — they suppress only the
      rules whose pattern *is* the training corpus, not all rules.

    * Optional repo-level `.hypatia-ignore` overrides (per-rule paths).

    * Inline `# hypatia: allow <rule_module>/<type> -- <reason>` directives
      recognised on the matching line or the line immediately above. This
      replaces the `// nosemgrep` mechanism for hypatia's native rules and
      gives a uniform, auditable suppression signal across languages.

  Anything not pattern-rule-noise should NOT be added here; real findings
  belong in `.hypatia-baseline.json` so they're tracked and can be reviewed
  during a follow-up PR.
  """

  # ─── Built-in path exemptions, by (rule_module, rule_type) ─────────────
  #
  # Two-level map: the outer key is the rule module (e.g. "security_errors"),
  # the inner key is the rule type (e.g. "secret_detected"). The list of
  # glob-style suffixes / substrings is matched against the file's repo-
  # relative path.
  #
  # `:any` as inner key applies to every rule type in that module.

  # Path fragments that are *by definition* a rule's training corpus:
  # rule-definition modules (the regex set lives here — flagging it is
  # self-recursion), remediation scripts (they document the bad pattern
  # they fix), training corpora, and test fixtures. Any content-pattern
  # rule (`secret_detected`, `shell_download_then_run`, `elixir_*`, etc.)
  # firing in these paths is provenance noise, not signal.
  @training_corpus_paths [
    ".audittraining/",
    "lib/rules/",
    "scripts/fix-scripts/",
    "test/",
    "tests/",
    "integration/fixtures/"
  ]

  @default_exemptions %{
    # `:any` key under a module: applies to every rule type in that module.
    "security_errors" => %{
      :any =>
        @training_corpus_paths ++
          [".github/workflows/integration.yml"],
      # `harvested-registry/` is a corpus of OTHER projects' manifests kept as
      # reference material; example credentials are its content, the same
      # justification as `.audittraining/` (#865). Scoped to `secret_detected`
      # only — every other security_errors rule still scans it.
      "secret_detected" => ["harvested-registry/"]
    },
    # ⚠ `benches/` is exempted for code_safety ONLY, deliberately not for
    # security_errors. Cargo's convention puts benchmarks in `benches/`, and a
    # benchmark that unwraps or panics is normal — the failure costs a
    # benchmark run, not a user's session, and setup code in a bench has no
    # error path to take. But a hardcoded credential in a bench file is a real
    # leak like any other, so the secret rules keep scanning it.
    "code_safety" => %{
      :any => @training_corpus_paths ++ ["benches/"]
    },
    # migration_rules detects deprecated APIs. The soundness fixtures
    # under test/soundness/fixtures/ DELIBERATELY use deprecated patterns
    # so the scanner has something to flag — flagging them via
    # migration_rules is self-recursion, same class as the existing
    # code_safety / security_errors exemptions for the training corpus.
    "migration_rules" => %{
      :any => @training_corpus_paths
    },
    # structural_drift's SD0xx rules scan docs/manifests for stale path
    # references. The training corpus under `.audittraining/` deliberately
    # contains example trees (e.g. `examples/nestjs/src/i18n/`) and the
    # rule-definition files under `lib/rules/` quote the very patterns they
    # detect — flagging either is self-recursion, same class as the
    # code_safety / migration_rules exemptions above.
    "structural_drift" => %{
      :any => @training_corpus_paths
    },
    # ⚠ Keyed "content_patterns", NOT "cicd_rules". The content engine lives
    # in CicdRules, but cli.ex normalises its findings with
    # `rule_module: "content_patterns"` (alert ids read
    # `hypatia/content_patterns/<rule>`). A "cicd_rules" key here would be
    # vacuous — it names the module, not the string the consumer compares.
    # Same training-corpus policy as above: a fixture photographing a bad
    # pattern (launch-scaffolder's frozen /tmp launcher) is provenance, and
    # the generator's own tests are its detector.
    "content_patterns" => %{
      :any => @training_corpus_paths
    },
    # dogfooding (opt-in) flags stale names such as the old AGPL-3.0 licence.
    # Fix scripts and fixtures quote those names on purpose: same policy.
    "dogfooding" => %{
      :any => @training_corpus_paths
    }
  }

  # Default exemption directory globs that suppress *every* content-pattern
  # rule (not logic rules) — used for vendored / generated / .git dirs.
  @universal_excludes [
    ".git/",
    "node_modules/",
    "_build/",
    "deps/",
    "target/",
    "dist/",
    ".hypatia-exemptions.md",
    ".hypatia-baseline.json"
  ]

  # Frozen history: the standards verdict grid reports, but never grades, what
  # sits under its `scope-excludes` input (hypatia-scan-reusable.yml), whose
  # default this mirrors. A workflow that passes that input as
  # HYPATIA_SCOPE_EXCLUDES gives the scan the grid's own list.
  @frozen_history_env "HYPATIA_SCOPE_EXCLUDES"
  @frozen_history_default "9-archive/"

  # Never scoped out: a leaked credential is leaked wherever it is kept, and
  # the language ban is total (see suppressed?/4).
  @never_frozen [
    {"cicd_rules", "banned_language_file"},
    {"security_errors", "secret_detected"}
  ]

  @doc """
  Path prefixes the scan treats as frozen history: the comma-separated
  `HYPATIA_SCOPE_EXCLUDES`, or `9-archive/` when it is unset. An empty value
  excludes nothing, as the grid's `scope-excludes: ""` does.
  """
  def frozen_history_prefixes do
    @frozen_history_env
    |> System.get_env(@frozen_history_default)
    |> String.split(",", trim: true)
  end

  @doc """
  Return true if a finding is left out of the scan because `file` is frozen
  history. Prefixes match the start of the repo-relative path only.
  """
  def frozen_history?(file, rule_module, rule_type, opts \\ [])

  def frozen_history?(_file, "secret_scanning_alerts", _rule_type, _opts), do: false

  def frozen_history?(file, rule_module, rule_type, opts) do
    rel =
      file
      |> relative(Keyword.get(opts, :repo_path))
      |> String.replace_prefix("./", "")

    {rule_module, rule_type} not in @never_frozen and
      String.starts_with?(rel, frozen_history_prefixes())
  end

  @doc """
  Return true if (rule_module, rule_type) is suppressed for `file` by either
  the built-in defaults or the repo's `.hypatia-ignore`.

  `file` is matched as a normalised relative path. Absolute paths are
  normalised by stripping the leading repo_path when supplied.

  ## Unsuppressible findings

  The banned-language ban (`cicd_rules/banned_language_file`) is **total
  with no exceptions** as of org policy 2026-05-18 — including the former
  SaltStack carve-out. No `.hypatia-ignore` entry, built-in default
  exemption, universal exclude, or training-corpus path may suppress it;
  this clause short-circuits every suppression vector for that rule so the
  gate cannot be silenced repo-side.

  ### Known policy tension: migration-tool test fixtures (affinescript#361)

  Repos that ship a "migrate `.X` → `.Y`" tool (e.g.
  `affinescript/tools/res-to-affine/` for `.res` → `.affine`) need a real
  `.X` corpus checked into `test/fixtures/` to exercise the migration
  pipeline. The estate banned-language scanner correctly flags those
  files, and this module's no-exception clause refuses to suppress them.

  affinescript#361 surfaced the friction. Notably the SHARED governance
  bundle (`hyperpolymath/standards`) DOES honour an inline
  `hypatia:ignore cicd_rules/banned_language_file` pragma read from the
  first 8 lines of the file, but THIS scanner refuses regardless. The
  two scanners are intentionally divergent: the governance bundle
  enforces a coarse repo-level gate (PR-blocking on .res / .go / .py),
  while Hypatia's own scanner is the finer downstream consumer where the
  "no exceptions" policy was hardened in 2026-05.

  Acceptable resolutions when this friction recurs, in order of
  preference: (a) encode fixtures as base64 / string literals in test
  code rather than raw `.X` files, (b) move fixtures to a sibling repo
  outside language-policy scope, or (c) revisit the no-exception policy
  with explicit org-level approval. Do NOT add a per-repo
  `.hypatia-ignore` carve-out — that would silently re-introduce the
  "policy by exception" drift the 2026-05 hardening was meant to
  eliminate.
  """
  def suppressed?(file, rule_module, rule_type, opts \\ [])

  # banned_language_file dispatch:
  # Python / Go / Makefile / Ruby (Gemfile) — TOTAL ban, no exceptions
  # (org policy 2026-05-18 hardening). The former SaltStack carve-out is
  # explicitly rejected here so no `.hypatia-ignore` or path heuristic
  # can re-introduce drift.
  # TypeScript / ReScript / JavaScript — banned-by-default with narrow,
  # documented carve-outs honoured via blocked_pattern_allow_match?/1,
  # which delegates to the `path_allow_prefixes` on
  # `Hypatia.Rules.CicdRules.@blocked_patterns` (the single source of
  # truth). A hand-copied local carve-out table used to sit here too; it
  # drifted to 3 of the ~12 documented carve-outs (k9-svc/bindings/deno
  # flagged Critical on standards#382) and was removed once every entry
  # was verified covered by the canonical lists — do not re-add one.
  def suppressed?(file, "cicd_rules", "banned_language_file", opts) do
    cond do
      String.ends_with?(file, ".py") ->
        false

      String.ends_with?(file, ".go") ->
        false

      String.ends_with?(file, "/Makefile") or String.ends_with?(file, "Makefile") ->
        false

      String.ends_with?(file, "/Gemfile") or String.ends_with?(file, "Gemfile") ->
        false

      true ->
        repo_path = Keyword.get(opts, :repo_path, nil)
        rel = relative(file, repo_path)
        blocked_pattern_allow_match?(rel)
    end
  end

  # Secret-scanning alerts come from GitHub, not from this scan's content
  # patterns: each is a credential GitHub found committed to the repository.
  # Their `file` is the secret's real location, which may be vendored or
  # generated (`node_modules/`, `dist/`, `test/`). The universal excludes and
  # default exemptions exist to quiet local pattern noise in such paths, and
  # must not hide a leaked credential. Only a `.hypatia-ignore` entry that
  # names this module explicitly suppresses one; GitHub's own dismissal
  # vocabulary (`revoked`, `used_in_tests`, ...) is the usual way to accept
  # an alert.
  def suppressed?(file, "secret_scanning_alerts" = rule_module, rule_type, opts) do
    repo_path = Keyword.get(opts, :repo_path, nil)
    explicit = Map.take(user_exemptions(repo_path), [rule_module])
    match_exemptions?(relative(file, repo_path), explicit, rule_module, rule_type)
  end

  def suppressed?(file, rule_module, rule_type, opts) do
    repo_path = Keyword.get(opts, :repo_path, nil)
    rel = relative(file, repo_path)

    universal_excluded?(rel) or
      match_exemptions?(rel, @default_exemptions, rule_module, rule_type) or
      match_exemptions?(rel, user_exemptions(repo_path), rule_module, rule_type)
  end

  # Honour the `path_allow_prefixes` of the matching CicdRules blocked
  # pattern. Those lists are the SINGLE SOURCE OF TRUTH for the
  # banned-language exemption tables in standards/.claude/CLAUDE.md
  # (TypeScript/ReScript/V-lang carve-outs: /bindings/deno/, /vscode/,
  # upstream forks, Coq `.v` proof scripts, …). Python/Go stay
  # hard-refused above (total bans, no prefixes to honour).
  defp blocked_pattern_allow_match?(rel) do
    Hypatia.Rules.CicdRules.blocked_patterns()
    |> Enum.any?(fn p ->
      glob = Map.get(p, :glob)
      prefixes = Map.get(p, :path_allow_prefixes, [])

      glob != nil and prefixes != [] and
        String.ends_with?(rel, String.replace(glob, "*", "")) and
        Enum.any?(prefixes, &String.contains?(rel, &1))
    end)
  end

  @doc """
  Return true if `line` is itself a non-finding even when the pattern matches
  (e.g. a GitHub Actions `${{ secrets.X }}` reference is *not* a leaked
  secret — it is a reference to the secret store). Centralised so future
  rules can opt in via the same predicate.
  """
  def context_safe_line?(rule_type, line), do: context_safe_line?(rule_type, line, nil)

  def context_safe_line?("secret_detected", line, _line_number) do
    Regex.match?(gha_secret_ref_re(), line) or
      Regex.match?(gha_vars_ref_re(), line) or
      Regex.match?(shell_param_expansion_re(), line) or
      Regex.match?(env_default_re(), line) or
      Regex.match?(rust_test_literal_re(), line)
  end

  # A download-and-execute pattern that lives INSIDE A QUOTED STRING is text,
  # not execution — installers routinely print the command a user should run:
  #
  #     echo "  curl --proto '=https' -sSf https://sh.rustup.rs | sh"
  #
  # ⚠ The test is NOT "the line starts with echo". `echo foo | sh` really does
  # execute, and so does `printf '%s' x | bash`. The question is whether the
  # pipe-to-shell sits inside the quotes or outside them. So the quoted
  # segments are removed and the pattern re-tested against what remains: if it
  # no longer matches, every match was inside a string.
  def context_safe_line?("shell_download_then_run", line, line_number) when is_binary(line) do
    stripped_line = String.trim_leading(line)
    stripped = strip_quoted_segments(line)

    (line_number != 1 and String.starts_with?(stripped_line, "#")) or
      (Regex.match?(download_then_run_re(), line) and
         not Regex.match?(download_then_run_re(), stripped) and
         not executable_shell_evaluation?(stripped))
  end

  def context_safe_line?(_rule_type, _line, _line_number), do: false

  # ── Comment-masked generic secrets ────────────────────────────────────────
  #
  # Three of the 18 `@secret_patterns` in `Hypatia.Rules.SecurityErrors` match
  # on FORM ALONE. Spelling those three shapes out is what makes this comment
  # useful — and it is also, unavoidably, three matches for the very patterns
  # being described. That is why the line below carries a directive. It is
  # scoped to that ONE line: a real credential anywhere else in this file
  # still fails the gate, which a file-level or baseline suppression would
  # not guarantee.
  #
  # hypatia: allow security_errors/secret_detected -- documentation example
  # `api_key = "..."`, `secret = "..."`, `password = "..."`
  #
  # Any prose example, changelog entry or commented-out config line carrying
  # that shape is indistinguishable from a real leak, and commented-out
  # examples are the entire measured false-positive population.
  #
  # The other 15 patterns are structurally unforgeable: a `ghp_` + 36 chars,
  # an `AKIA` + 16, a `-----BEGIN … PRIVATE KEY-----` header. A string of that
  # shape sitting in a comment is a LEAKED CREDENTIAL that someone commented
  # out — arguably more urgent, not less. So suppression is keyed on the
  # LABEL, never on the comment alone.
  #
  # This is deliberately applied AFTER `detect_secrets/1` (see `cli.ex`), so
  # the matched label is known. `context_safe_line?/3` runs before detection
  # and therefore cannot make this distinction.
  # Labels matched by the shape of an assignment, not by an unforgeable
  # credential prefix, so a commented-out example is documentation.
  @form_ambiguous_secret_labels [
    "Generic API key",
    "Generic secret",
    "Password",
    "Token assignment"
  ]

  # ── Placeholder-shaped values (#746, #748) ────────────────────────────────
  #
  # Measured 2026-09-03 across 73 repos with a live gate: 45 of 614 critical
  # findings were commented-out placeholders from templates
  # (API keys filled with ellipses or GitHub tokens filled with x's), zero
  # real credentials. The shapes below are placeholder tell-tales: ellipses,
  # angle-bracket metavariables, long same-character runs, `your-*`/`my-*`
  # fillers, `changeme`. They cannot plausibly occur in a real generated
  # credential; and where they might (a pathological all-same-char key) the
  # cost is a severity downgrade to `medium`, never a suppression.
  @placeholder_re ~r/(?:\.{3,}|…|<[^<>]{1,40}>|[xX*]{6,}|(?:your|my|our)[-_][a-z0-9_-]{2,}|change[-_]?me\b|redacted\b|dummy[-_]?\w*\b|placeholder\b|insert[-_]?here\b|example\b)/i

  @doc """
  Return true when `line` carries an obvious placeholder value rather than a
  real credential (`#746`/`#748`). Used to DOWNGRADE a finding to `medium`,
  never to drop it.
  """
  def placeholder_secret_line?(line) when is_binary(line) do
    Regex.match?(@placeholder_re, line)
  end

  def placeholder_secret_line?(_line), do: false

  @doc """
  Severity/action disposition for a secret-detection hit on `line`.

  Returns `{severity, action, reason_suffix}`:

    * placeholder-shaped value  → `{"medium", "report", ...}` — template
      filler, inform but do not gate (the `revoke_rotate_and_purge` of a
      commented placeholder is the expensive direction to be wrong in).
    * whole-line comment        → `{"medium", "report", " (commented-out
      credential placeholder — verify before rotating)"}` — a commented
      leak is still reported (never silenced), just not merge-blocking.
    * anything else             → `{"critical", "revoke_rotate_and_purge", ""}`.

  Comment detection deliberately uses `whole_line_comment?/2`, which never
  treats `--` as a comment marker (shell long-options) and never suppresses
  a shebang line. Note also `comment_masked_secret_label?/3` runs BEFORE
  this and fully suppresses the three form-ambiguous labels in comments;
  this disposition covers everything else.
  """
  def secret_line_disposition(line, line_number \\ nil) when is_binary(line) do
    cond do
      placeholder_secret_line?(line) ->
        {"medium", "report", " (placeholder-shaped value — verify it is not a real credential)"}

      whole_line_comment?(line, line_number) ->
        {"medium", "report", " (commented-out credential placeholder — verify before rotating)"}

      true ->
        {"critical", "revoke_rotate_and_purge", ""}
    end
  end

  @doc """
  Return true when `label` is one of the three form-ambiguous secret labels
  AND `line` is a whole-line comment — i.e. a commented-out example rather
  than a leak. Structurally-unforgeable labels are never suppressed.
  """
  def comment_masked_secret_label?(label, line, line_number)
      when is_binary(label) and is_binary(line) do
    label in @form_ambiguous_secret_labels and whole_line_comment?(line, line_number)
  end

  def comment_masked_secret_label?(_label, _line, _line_number), do: false

  # Proof-assistant sources name lemmas and facts with `name:` followed by a
  # quoted proposition (Isabelle `lemma inj_secret:`, `assumes pw_ok:`, each
  # then a double-quoted prop), which is exactly the shape of a `secret:`
  # string assignment. Only that declaration shape is dropped, and only
  # for the three form-ambiguous labels: a plain `password =` string
  # assignment in a proof source still fires, as do the
  # structurally-unforgeable shapes (`ghp_…`, `AKIA…`, PEM blocks).
  # absolute-zero OND.thy:62.
  @proof_source_exts ~w(.thy .v .agda .lagda .lean .idr .lidr)

  @proof_named_fact ~r/^\s*(?:lemma|theorem|corollary|proposition|schematic_goal|definition|abbreviation|fun|function|primrec|inductive|assumes|shows|and|have|show|hence|thus|obtain|note)\s+[A-Za-z_][\w']*\s*:\s*"/

  @doc """
  Return true when `label` is `"Generic API key"`, `"Generic secret"` or
  `"Password"`, `file` ends in `.thy`, `.v`, `.agda`, `.lagda`, `.lagda.md`,
  `.lean`, `.idr` or `.lidr`, and `line` starts with a recognised named proof
  declaration (`lemma <name>: "<prop>"`), allowing leading whitespace.

  Return false for assignments, other labels or extensions, or non-binary
  arguments. This predicate does not read the file.
  """
  def proof_source_ambiguous_label?(label, file, line)
      when is_binary(label) and is_binary(file) and is_binary(line) do
    label in @form_ambiguous_secret_labels and
      (Path.extname(file) in @proof_source_exts or String.ends_with?(file, ".lagda.md")) and
      Regex.match?(@proof_named_fact, line)
  end

  def proof_source_ambiguous_label?(_label, _file, _line), do: false

  @doc """
  Return true when `line` is a whole-line comment.

  ⚠ `--` is NOT treated as a comment introducer here. A leading `--` is
  overwhelmingly a long-option prefix in the shell and YAML this scanner
  reads — `--server.password="$ARANGO_PW"` is a live credential on a command
  line, not SQL commentary.

  ⚠ A shebang is excluded by FORM, not by position: `#!` never suppresses,
  wherever it appears. Line 1 is additionally excluded outright, matching the
  `shell_download_then_run` clause above.
  """
  def whole_line_comment?(line, line_number \\ nil) when is_binary(line) do
    t = String.trim_leading(line)

    not String.starts_with?(t, "#!") and
      line_number != 1 and
      (String.starts_with?(t, "#") or String.starts_with?(t, "//"))
  end

  @doc """
  Return true if an inline `hypatia: allow` directive on `line` or
  `prev_line` covers `(rule_module, rule_type)`.

  Recognised forms (case-insensitive, leading comment marker `#`, `//`, `--`,
  `;` accepted):

      # hypatia: allow security_errors/secret_detected -- example for docs
      // hypatia: allow code_safety/believe_me -- intentional proof bypass
      -- hypatia: allow code_safety/believe_me

  Either the bare rule type or the fully qualified `module/type` form match.
  A wildcard `*` in either position matches everything (use sparingly).
  """
  def inline_allowed?(line, prev_line, rule_module, rule_type) do
    Enum.any?([line, prev_line], fn l ->
      is_binary(l) and directive_matches?(l, rule_module, rule_type)
    end)
  end

  @doc """
  File-level allow directive: any of the first `:max_header_lines` (default
  20) of the file may include a `hypatia: allow <module>/<type>` directive
  that suppresses *every* matching finding in the file. Used for files like
  `src/Hypatia/ABI/RuleEngine.idr` which contain intentional `believe_me` usage and
  want to declare the allowance once at the top.
  """
  def file_allowed?(content, rule_module, rule_type, opts \\ []) do
    max = Keyword.get(opts, :max_header_lines, 20)

    content
    |> String.split("\n", parts: max + 1)
    |> Enum.take(max)
    |> Enum.any?(fn line -> directive_matches?(line, rule_module, rule_type) end)
  end

  # ─── Internals ──────────────────────────────────────────────────────────

  # Mirrors code_safety's :shell_download_then_run pattern. Kept here rather
  # than imported so a change to one is a visible, deliberate change to both.
  defp download_then_run_re,
    do: ~r/\b(?:curl|wget)\b[^\n|;]*\|\s*(?:sh|bash)\b/

  # `sh -c '…'` and an `env -S` shebang pass their quoted argument to a
  # shell, so it is executable rather than display-only text. Check the
  # quote-stripped line for the invocation: this retains those arguments
  # without treating an `echo` or `printf` argument as executable.
  defp executable_shell_evaluation?(stripped_line) do
    Regex.match?(
      ~r/^\s*(?:(?:#!\s*\S*|env)\s+-S\s+)?(?:sh|bash)\b(?:\s+-[A-Za-z]+)*\s+-[A-Za-z]*c[A-Za-z]*\b/,
      stripped_line
    )
  end

  # Remove the CONTENTS of single- and double-quoted segments, leaving the
  # quotes, so that anything written inside a string cannot satisfy a pattern
  # tested against the remainder. Escaped quotes are honoured.
  defp strip_quoted_segments(line) do
    line
    |> String.replace(~r/"(?:\\.|[^"\\])*"/, "\"\"")
    |> String.replace(~r/'(?:\\.|[^'\\])*'/, "''")
  end

  defp gha_secret_ref_re,
    do: ~r/\$\{\{\s*secrets\.[A-Za-z_][A-Za-z0-9_]*\s*\}\}/

  defp gha_vars_ref_re,
    do: ~r/\$\{\{\s*vars\.[A-Za-z_][A-Za-z0-9_]*\s*\}\}/

  # Shell parameter expansion — `"${VAR:-default}"`, `"$VAR"`, `"$(cmd)"`,
  # etc. The value is dereferenced at runtime, so the line isn't a
  # hardcoded secret. Matches both braced (`${X}`) and bare (`$X`) forms.
  defp shell_param_expansion_re,
    do: ~r/(?i)(?:password|secret|api[_-]?key|token)\s*[:=]\s*["']?\$(?:\{|\(|[A-Za-z_])/

  # `PASSWORD="${PASSWORD:-}"` style env-default binding — the variable is
  # exported only if already set in the environment; the literal here is the
  # empty-default sentinel, not a secret.
  defp env_default_re,
    do: ~r/(?i)(?:password|secret|api[_-]?key|token)\s*=\s*"\$\{[A-Za-z_][A-Za-z0-9_]*:-[^}]*\}"/

  # Rust test fixtures — `let secret = "test-secret"` and similar `test-`
  # / `dummy-` / `fake-` prefixed literals appearing in `#[test]` bodies.
  # The line-level check is a heuristic (the secret scanner is line-local
  # and can't tell #[cfg(test)] context); the `test-` prefix is the strong
  # signal that this is fixture data, not a real credential.
  defp rust_test_literal_re,
    do:
      ~r/(?i)(?:password|secret|api[_-]?key|token)\s*[:=]\s*["'](?:test|dummy|fake|example|placeholder)[-_].*?["']/

  # `hypatia:ignore` is a spelling alias for `hypatia: allow` — issue #834's
  # pragmas (`hypatia:ignore RE005 -- <reason>`, `hypatia:ignore zig_ptr_cast`)
  # use the verb form; both are honoured identically.
  defp directive_re,
    do:
      ~r/(?:^|[\s#\/\-;])hypatia:\s*(?:allow|ignore)\s+([A-Za-z0-9_\*]+)(?:\/([A-Za-z0-9_\*]+))?/i

  defp directive_matches?(line, rule_module, rule_type) do
    case Regex.run(directive_re(), line) do
      nil ->
        false

      [_full, declared_mod] ->
        # No slash: bare type form `hypatia: allow secret_detected`
        declared_mod in [rule_type, rule_module, "*"]

      [_full, declared_mod, declared_type] ->
        declared_mod in [rule_module, "*"] and
          declared_type in [rule_type, "*"]
    end
  end

  defp universal_excluded?(rel) do
    Enum.any?(@universal_excludes, &String.contains?(rel, &1))
  end

  defp match_exemptions?(rel, exemptions, rule_module, rule_type) do
    rule_map =
      Map.merge(
        Map.get(exemptions, rule_module, %{}),
        Map.get(exemptions, "*", %{}),
        fn _k, v1, v2 -> v1 ++ v2 end
      )

    paths =
      Map.get(rule_map, rule_type, []) ++
        Map.get(rule_map, "*", []) ++
        Map.get(rule_map, :any, [])

    Enum.any?(paths, fn fragment -> String.contains?(rel, fragment) end)
  end

  defp user_exemptions(nil), do: %{}

  defp user_exemptions(repo_path) do
    case File.read(Path.join(repo_path, ".hypatia-ignore")) do
      {:ok, contents} -> parse_user_exemptions(contents)
      _ -> %{}
    end
  end

  # `.hypatia-ignore` format (one per line, # for comments):
  #   <rule_module>/<rule_type>:<path-fragment>
  #   <rule_module>/*:<path-fragment>          (any type in module)
  #   <path-fragment>                           (any rule, any module)
  defp parse_user_exemptions(contents) do
    contents
    |> String.split("\n", trim: true)
    |> Enum.map(&String.trim/1)
    |> Enum.reject(fn l -> l == "" or String.starts_with?(l, "#") end)
    |> Enum.reduce(%{}, fn line, acc ->
      case String.split(line, ":", parts: 2) do
        [rule_spec, path] ->
          add_user_exemption(acc, rule_spec, String.trim(path))

        [path] ->
          add_user_exemption(acc, "*/*", String.trim(path))
      end
    end)
  end

  defp add_user_exemption(acc, rule_spec, path) do
    case String.split(rule_spec, "/", parts: 2) do
      [mod, type] ->
        update_in(acc, [Access.key(mod, %{}), Access.key(type, [])], &[path | &1])

      [mod] ->
        update_in(acc, [Access.key(mod, %{}), Access.key(:any, [])], &[path | &1])
    end
  end

  defp relative(file, nil), do: file

  defp relative(file, repo_path) do
    cond do
      String.starts_with?(file, repo_path <> "/") ->
        String.replace_prefix(file, repo_path <> "/", "")

      String.starts_with?(file, repo_path) ->
        String.replace_prefix(file, repo_path, "")

      true ->
        file
    end
  end
end
