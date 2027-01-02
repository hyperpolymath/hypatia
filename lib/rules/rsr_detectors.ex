# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.Rules.RsrDetectors do
  @moduledoc """
  Whole-tree detectors for RSR v2.0 criteria that the file-presence tranche of
  `Hypatia.Rules.RsrConformance` cannot decide.

  | id    | criterion         | fails on |
  |-------|-------------------|----------|
  | 4.1.1 | spdx-headers      | a source file with no `SPDX-License-Identifier:` in its first 10 lines |
  | 4.1.4 | https-only        | an `http://` URL that is not an identifier (XML namespace, DTD, schema id) or a name that cannot leave the host (loopback, RFC 2606/6761) |
  | 4.1.5 | no-weak-hash      | a call to MD5 or SHA-1 in source or a workflow |
  | 6.1.4 | workflow-hardened | a `Hypatia.Rules.WorkflowHardening` least-privilege or injection finding (WH001-WH003, WH008, WH009, WH012) |
  | 6.1.5 | no-silent-skip    | a build or test recipe line that turns a failure into success: `\\|\\| echo` or `\\|\\| printf` saying skipped, not installed, not found or unavailable, or `\\|\\| exit 0` |
  | 7.1.3 | spdx-audit        | an SPDX header whose expression is malformed, or names a licence with no text in `LICENSES/` (the REUSE rule) |
  | 8.1.2 | pinned-deps       | a manifest that declares dependencies with no lockfile beside it or in an ancestor directory |

  `findings/2` returns the evidence, `[{path, line, detail}]`. `verdict/2` is
  `:pass` when there is none and `:fail` otherwise. Licence findings (4.1.1 and
  7.1.3) are reports only: nothing here edits a file.

  ## Scope

  A detector reads the repository's tracked files (`git ls-files`), or every
  regular file when it is not a git checkout. It leaves out:

  * vendored and build trees (`deps/`, `_build/`, `node_modules/`, `target/`,
    `.deno/`, `.lake/`, `vendor/`) and compiler output (`*.res.js`, `*.bs.js`,
    `lib/js/`, `lib/es6/`, `lib/bs/`);
  * frozen history (`Hypatia.ScannerSuppression.frozen_history?/4`, `9-archive/`
    unless `HYPATIA_SCOPE_EXCLUDES` says otherwise), as the verdict grid does;
  * fixtures (`fixtures/`, `test-fixtures/`, `testdata/`), which carry a defect
    on purpose;
  * for 4.1.4 and 4.1.5 only, test trees, whose job is to hold the bad URL or
    hash they check is refused, and for 4.1.4 verbatim licence texts (`LICENSE*`,
    `COPYING*`, `LICENSES/`), which may not be edited;
  * anything the repository's `.hypatia-ignore` suppresses for `rsr/<id>`.

  A line is also left out when it, or the line just above it, carries
  `hypatia: allow <key> -- <reason>` with a non-empty reason. The key is
  `rsr/<id>` or the criterion's `detect` key in the catalogue
  (`security_errors/http_url`, `security_errors/weak_hash`,
  `honest_completion/silent_skip`); for 4.1.4 it may also be the older
  `content_patterns/http_in_docs`.
  """

  alias Hypatia.ScannerSuppression

  @ids ~w(4.1.1 4.1.4 4.1.5 6.1.4 6.1.5 7.1.3 8.1.2)

  @allow_keys %{
    "4.1.1" => ~w(rsr/4.1.1 cicd_rules/missing_spdx),
    "4.1.4" => ~w(rsr/4.1.4 security_errors/http_url content_patterns/http_in_docs),
    "4.1.5" => ~w(rsr/4.1.5 security_errors/weak_hash),
    "6.1.4" => ~w(rsr/6.1.4),
    "6.1.5" => ~w(rsr/6.1.5 honest_completion/silent_skip),
    "7.1.3" => ~w(rsr/7.1.3 cicd_rules/spdx_valid),
    "8.1.2" => ~w(rsr/8.1.2 supply_chain/unpinned_dep)
  }

  @doc "The criterion ids these detectors decide."
  def ids, do: @ids

  @doc "Evidence for criterion `id` in `repo`: `[{relative_path, line, detail}]`."
  def findings("4.1.1", repo), do: find_4_1_1(repo)
  def findings("4.1.4", repo), do: find_4_1_4(repo)
  def findings("4.1.5", repo), do: find_4_1_5(repo)
  def findings("6.1.4", repo), do: find_6_1_4(repo)
  def findings("6.1.5", repo), do: find_6_1_5(repo)
  def findings("7.1.3", repo), do: find_7_1_3(repo)
  def findings("8.1.2", repo), do: find_8_1_2(repo)

  @doc "`:pass` when `findings/2` is empty, else `:fail`."
  def verdict(id, repo) when id in @ids do
    if findings(id, repo) == [], do: :pass, else: :fail
  end

  # ── file inventory and scope ────────────────────────────────────────

  @vendored ~w(deps _build node_modules target .deno .lake vendor .git)
  @generated_dirs [["lib", "js"], ["lib", "es6"], ["lib", "bs"]]
  @generated_suffixes ~w(.res.js .res.mjs .res.cjs .bs.js)
  @fixture_dirs ~w(fixtures test-fixtures testdata)
  @test_dirs ~w(test tests __tests__ spec)

  @source_exts ~w(.sh .bash .ex .exs .erl .hrl .rs .zig .idr .agda .lean .ncl .scm .jl .ml .mli
                  .hs .gleam .affine .js .mjs .cjs .res .resi .c .h .cc .cpp .hpp .adb .ads
                  .dats .sats .hats .nim .lua .k9 .v)
  @source_names ~w(Justfile justfile Mustfile Containerfile)

  @doc false
  def files(repo) do
    listed =
      case System.cmd("git", ["-C", repo, "ls-files", "-z"], stderr_to_stdout: true) do
        {out, 0} ->
          String.split(out, "\0", trim: true)

        {out, status} ->
          # A git checkout whose index cannot be listed has established
          # nothing: raise so the verdict is :unverified, never a pass
          # built on a walk that would also sweep in untracked files.
          if File.exists?(Path.join(repo, ".git")) do
            raise "git ls-files failed in #{repo} (#{status}): #{String.trim(out)}"
          else
            walk(repo, "")
          end
      end

    listed_set = MapSet.new(listed)

    Enum.filter(
      listed,
      &(tracked_regular?(repo, &1, listed_set) and not out_of_tree?(&1, repo))
    )
  rescue
    e in ErlangError ->
      if File.exists?(Path.join(repo, ".git")) do
        reraise e, __STACKTRACE__
      else
        Enum.reject(walk(repo, ""), &out_of_tree?(&1, repo))
      end
  end

  # A tracked symlink is evidence only when its target is itself a
  # tracked regular file in scope: a link to an untracked or external
  # file would not accompany a clean checkout, so it cannot establish
  # compliance (a licence text, a lockfile) for one.
  defp tracked_regular?(repo, rel, listed_set) do
    case File.lstat(Path.join(repo, rel)) do
      {:ok, %File.Stat{type: :regular}} ->
        true

      {:ok, %File.Stat{type: :symlink}} ->
        case File.read_link(Path.join(repo, rel)) do
          {:ok, target} ->
            resolved = normalize_rel(Path.join(Path.dirname(rel), target))

            MapSet.member?(listed_set, resolved) and
              match?(
                {:ok, %File.Stat{type: :regular}},
                File.lstat(Path.join(repo, resolved))
              ) and
              not out_of_tree?(resolved, repo)

          _ ->
            false
        end

      _ ->
        false
    end
  end

  defp walk(repo, rel) do
    case Hypatia.Walk.ls(Path.join(repo, rel)) do
      {:ok, names} ->
        Enum.flat_map(names, fn n ->
          r = if rel == "", do: n, else: Path.join(rel, n)

          case File.lstat(Path.join(repo, r)) do
            {:ok, %File.Stat{type: :directory}} ->
              if n in @vendored, do: [], else: walk(repo, r)

            {:ok, %File.Stat{type: :regular}} ->
              [r]

            {:ok, _} ->
              []

            {:error, reason} ->
              raise File.Error, reason: reason, action: "lstat", path: Path.join(repo, r)
          end
        end)

      {:error, reason} ->
        raise File.Error, reason: reason, action: "list directory", path: Path.join(repo, rel)
    end
  end

  # Out of every detector's scope: vendored, generated, fixtures, frozen history.
  defp out_of_tree?(rel, repo) do
    segs = Path.split(rel)

    Enum.any?(segs, &(&1 in @vendored or &1 in @fixture_dirs)) or
      Enum.any?(@generated_dirs, &contains_run?(segs, &1)) or
      String.ends_with?(rel, @generated_suffixes) or
      ScannerSuppression.frozen_history?(rel, "rsr", "*", repo_path: repo)
  end

  defp contains_run?(segs, run) when length(segs) < length(run), do: false

  defp contains_run?([_ | rest] = segs, run),
    do: List.starts_with?(segs, run) or contains_run?(rest, run)

  defp test_tree?(rel) do
    base = Path.basename(rel)

    Enum.any?(Path.split(rel), &(&1 in @test_dirs)) or
      Regex.match?(~r/(_test|\.test|-test|_spec|\.spec)\.[A-Za-z0-9]+\z/, base)
  end

  defp licence_text?(rel) do
    base = Path.basename(rel)

    String.starts_with?(rel, "LICENSES/") or String.starts_with?(base, "LICENSE") or
      String.starts_with?(base, "LICENCE") or String.starts_with?(base, "COPYING")
  end

  defp source?(rel),
    do: Path.extname(rel) in @source_exts or Path.basename(rel) in @source_names

  # GitHub Actions executes only immediate children of
  # .github/workflows/; YAML in subdirectories is templates, not
  # workflows, and must not enter the 6.1.4 inventory.
  defp workflow?(rel),
    do:
      Path.dirname(rel) == ".github/workflows" and
        Path.extname(rel) in [".yml", ".yaml"]

  defp just_recipe?(rel),
    do: Path.basename(rel) in ~w(Justfile justfile) or Path.extname(rel) == ".just"

  defp must_recipe?(rel), do: Path.basename(rel) == "Mustfile"

  defp suppressed?(repo, rel, id),
    do: ScannerSuppression.suppressed?(Path.join(repo, rel), "rsr", id, repo_path: repo)

  # nil only for a file that is not UTF-8 (its bytes are still judged by
  # 4.1.1). A read error raises: an incomplete scan must report
  # :unverified through the conformance wrapper, never :pass.
  defp read(repo, rel) do
    case File.read(Path.join(repo, rel)) do
      {:ok, bin} ->
        if String.valid?(bin), do: bin, else: nil

      {:error, reason} ->
        raise File.Error, reason: reason, action: "read file", path: Path.join(repo, rel)
    end
  end

  defp numbered(text), do: text |> String.split("\n") |> Enum.with_index(1)

  @allow_re ~r/hypatia:\s*allow\s+(\S+)\s+--\s*\S/

  defp allows?(line, id) do
    case Regex.run(@allow_re, line) do
      [_, key] -> key in Map.get(@allow_keys, id, [])
      _ -> false
    end
  end

  # Pair each line with the one above it, for the allow directive.
  defp with_previous(text) do
    rows = numbered(text)
    Enum.zip(rows, [{"", 0} | rows])
  end

  # Scan each in-scope text file line by line with `match`, which returns a
  # detail string for a finding or nil.
  defp line_scan(repo, id, pick, match) do
    for rel <- files(repo),
        pick.(rel),
        not suppressed?(repo, rel, id),
        text = read(repo, rel),
        text != nil,
        {{line, n}, {above, _}} <- with_previous(text),
        not allows?(line, id),
        not allows?(above, id),
        detail = if(is_function(match, 2), do: match.(rel, line), else: match.(line)),
        detail != nil,
        do: {rel, n, detail}
  end

  defp head(text, k), do: text |> String.split("\n") |> Enum.take(k)

  # ── 4.1.1 spdx-headers ──────────────────────────────────────────────

  # A header tag: after nothing but a comment leader, emphasis, or a key whose
  # string value starts with it (JSON `"_spdx": "…"`, TOML `spdx = "…"`). A
  # tag quoted mid-line, in a grep pattern or in prose, is not a header.
  @spdx_tag ~r/\A\s*(?:#+|\/\/+|--|;+|%+|\/\*+|\(\*|\{-|<!--|\.\.|'|(?:rem|REM)\s|::|"[^"]*"\s*:\s*"|[A-Za-z_][A-Za-z0-9_-]*\s*=\s*")?\s*\**\s*SPDX-License-Identifier:\s*(.*)\z/

  defp find_4_1_1(repo) do
    for rel <- files(repo),
        source?(rel),
        not suppressed?(repo, rel, "4.1.1"),
        # The tag is ASCII, so a file that is not UTF-8 is still judged on its bytes.
        bytes = File.read!(Path.join(repo, rel)),
        lines = head(bytes, 10),
        not Enum.any?(lines, &Regex.match?(@spdx_tag, &1)),
        not Enum.any?(lines, &allows?(&1, "4.1.1")),
        do: {rel, 1, "no SPDX-License-Identifier in the first 10 lines"}
  end

  # ── 4.1.4 https-only ────────────────────────────────────────────────

  # Written as http:// URLs but never fetched, or unable to leave the
  # host. Exemptions are judged on the parsed host (and, for two
  # identifier paths, the path), never on the URL prefix: in
  # `http://user:password@downloads.vendor.org/` the authority starts
  # with credentials, and a prefix pattern mistook `user:` for a
  # single-label host and exempted a plaintext download.
  @identifier_hosts ~w(www.w3.org purl.org json-schema.org ns.adobe.com localhost 0.0.0.0 ::1)

  # A host starts with a letter or digit, or is a bracketed IPv6 address, so a
  # regular expression that names `http://` (`http://[^l`) is not a URL.
  @http_url ~r/(?<![A-Za-z0-9\/])http:\/\/(?:[A-Za-z0-9]|\[[0-9A-Fa-f:.]+\])[^\s"'<>)\]}`|\\]*/

  defp find_4_1_4(repo) do
    pick = &(not test_tree?(&1) and not licence_text?(&1))

    line_scan(repo, "4.1.4", pick, fn line ->
      @http_url
      |> Regex.scan(line, return: :index)
      |> Enum.map(fn [{start, len}] -> {start, binary_part(line, start, len)} end)
      |> Enum.reject(fn {start, url} -> identifier_url?(line, start, url) end)
      |> case do
        [] -> nil
        [{_, url} | _] -> "plaintext URL #{url}"
      end
    end)
  end

  # Exempt the individual URL, never the whole line: a namespace
  # declaration or an archive link must not hide a plaintext download
  # beside it on the same (possibly minified) line.
  defp identifier_url?(line, start, url) do
    uri = URI.parse(url)
    host = String.downcase(uri.host || "")
    path = uri.path || ""

    identifier_host?(host) or
      (host == "www.apple.com" and String.starts_with?(path, "/DTDs/")) or
      (host == "www.freedesktop.org" and String.starts_with?(path, "/standards/")) or
      (host == "web.archive.org" and String.starts_with?(path, "/web/")) or
      Regex.match?(~r/xmlns(:[A-Za-z0-9_-]+)?\s*=\s*["']\z/, binary_part(line, 0, start))
  end

  defp identifier_host?(host) do
    # A name with no dot is not a public internet host: a container
    # service (`http://api:8080`) or a placeholder (`http://host:9090`).
    # That exemption is for hostnames only — a public IPv6 literal also
    # has no dots, and only the loopback `::1` above is exempt.
    host in @identifier_hosts or
      Regex.match?(~r/\A127\.\d+\.\d+\.\d+\z/, host) or
      Regex.match?(~r/\Aschemas\.(xmlsoap|microsoft|openxmlformats|android)\./, host) or
      String.starts_with?(host, "xmlns.") or
      Regex.match?(~r/\.(localhost|local|test|example|invalid|internal|home\.arpa)\.?\z/, host) or
      Regex.match?(~r/\A([A-Za-z0-9-]+\.)*example\.(com|org|net)\z/, host) or
      Regex.match?(~r/\A[A-Za-z0-9_-]+\z/, host)
  end

  # ── 4.1.5 no-weak-hash ──────────────────────────────────────────────

  @weak_hash [
    ~r/\b(md5sum|sha1sum)\b/,
    # shasum defaults to SHA-1; only an explicitly strong algorithm is
    # exempt, wherever its option sits among the other flags.
    ~r/\bshasum\b(?!(?:\s+--?[A-Za-z][\w-]*)*\s+(?:-a\s*|--algorithm[=\s]\s*|-\w*a)(?:512224|512256|224|256|384|512)\b)/,
    ~r/\bopenssl\s+(dgst\s+)?-?(md5|sha1)\b/i,
    ~r/:crypto\.hash\(\s*:(md5|sha)\s*,/,
    ~r/:crypto\.(hash_init|mac)\(\s*:(hmac,\s*)?:?(md5|sha)\b/,
    ~r/createHash\(\s*["'](md5|sha1)["']/i,
    ~r/\b(Md5|Sha1)::(new|digest)\b/,
    ~r/\bstd\.crypto\.hash\.(Md5|Sha1)\b/,
    ~r/crypto\.subtle\.digest\(\s*["']SHA-1["']/i
  ]

  defp find_4_1_5(repo) do
    pick = &((source?(&1) or workflow?(&1)) and not test_tree?(&1))

    line_scan(repo, "4.1.5", pick, fn rel, line ->
      code = strip_trailing_comment(line, rel)

      case not mention?(line, rel) and Enum.find(@weak_hash, &Regex.match?(&1, code)) do
        re when is_struct(re, Regex) -> "weak hash call (#{Regex.source(re)})"
        _ -> nil
      end
    end)
  end

  # A comment names a hash; it computes none. A line that only prints
  # text does too, but `printf x | sha1sum`, `echo "$(sha1sum f)"` and
  # `echo done; sha1sum f` execute one, so a pipeline, command
  # substitution or command separator cancels the print exemption.
  # Comment markers are judged by the file's language: a leading `;`
  # is a comment in Scheme but an executable empty statement in
  # JavaScript, and `%` comments in Erlang, not everywhere.
  @slash_comment_exts ~w(.rs .zig .gleam .js .mjs .cjs .res .resi .c .h .cc .cpp .hpp
                         .dats .sats .hats)
  @dash_comment_exts ~w(.hs .idr .agda .lean .lua .adb .ads)

  defp mention?(line, rel) do
    ext = Path.extname(rel)
    trimmed = String.trim_leading(line)

    cond do
      String.starts_with?(trimmed, "#") ->
        true

      ext in @slash_comment_exts and String.starts_with?(trimmed, ["//", "/*", "*"]) ->
        true

      ext in @dash_comment_exts and String.starts_with?(trimmed, "--") ->
        true

      ext in ~w(.hs .agda .idr) and String.starts_with?(trimmed, "{-") ->
        true

      ext in ~w(.ml .mli .v) and String.starts_with?(trimmed, "(*") ->
        true

      ext == ".scm" and String.starts_with?(trimmed, ";") ->
        true

      ext in ~w(.erl .hrl) and String.starts_with?(trimmed, "%") ->
        true

      Regex.match?(~r/\A\s*(echo|printf)\b/, line) ->
        not Regex.match?(~r/(\||;|&&|`|\$\()/, line)

      true ->
        false
    end
  end

  # `sha256sum f # replaces sha1sum` and `createHash("sha256"); //
  # previously createHash("md5")` document a migration; the comment
  # computes nothing. Strip a trailing comment outside quotes, in the
  # file's comment syntax (`#` everywhere here, `//` only where the
  # language has slash comments, so a shell path is not a comment).
  defp strip_trailing_comment(line, rel \\ nil) do
    slash? = Path.extname(rel || "") in @slash_comment_exts

    line
    |> String.graphemes()
    |> strip_comment([], nil, nil, slash?)
    |> Enum.reverse()
    |> Enum.join()
  end

  defp strip_comment([], acc, _quote, _prev, _slash?), do: acc

  defp strip_comment(["#" | _], acc, nil, prev, _slash?) when prev in [" ", "\t"], do: acc

  defp strip_comment(["/", "/" | _], acc, nil, prev, true) when prev in [" ", "\t"], do: acc

  defp strip_comment([ch | rest], acc, nil, _prev, slash?) when ch in ["\"", "'"],
    do: strip_comment(rest, [ch | acc], ch, ch, slash?)

  defp strip_comment([ch | rest], acc, quote, _prev, slash?) when ch == quote,
    do: strip_comment(rest, [ch | acc], nil, ch, slash?)

  defp strip_comment([ch | rest], acc, quote, _prev, slash?),
    do: strip_comment(rest, [ch | acc], quote, ch, slash?)

  # ── 6.1.4 workflow-hardened ─────────────────────────────────────────

  @hardening ~w(WH001 WH002 WH003 WH008 WH009 WH012)

  defp find_6_1_4(repo) do
    # Same tracked-only scope as every other detector: hand the scanner
    # the scoped workflow inventory instead of letting it discover
    # whatever happens to be in the working tree.
    tracked = repo |> files() |> Enum.filter(&workflow?/1)
    %{findings: fs} = Hypatia.Rules.WorkflowHardening.scan(repo, workflow_files: tracked)
    tracked_set = MapSet.new(tracked)

    for f <- fs,
        f.rule in @hardening,
        not Map.get(f, :advisory, false),
        file = to_string(Map.get(f, :file, "")),
        rel = Path.relative_to(file, repo),
        MapSet.member?(tracked_set, rel),
        not suppressed?(repo, rel, "6.1.4"),
        not ScannerSuppression.suppressed?(file, "workflow_hardening", f.rule, repo_path: repo),
        line = get_in(f, [:detail, :line]) || Map.get(f, :line) || 1,
        not workflow_line_allowed?(repo, rel, line),
        do: {rel, line, "#{f.rule}: #{f.reason}"}
  end

  defp workflow_line_allowed?(repo, rel, line) do
    case read(repo, rel) do
      nil ->
        false

      text ->
        lines = String.split(text, "\n")

        allows?(Enum.at(lines, line - 1, ""), "6.1.4") or
          (line > 1 and allows?(Enum.at(lines, line - 2, ""), "6.1.4"))
    end
  end

  # ── 6.1.5 no-silent-skip ────────────────────────────────────────────

  @silent [
    ~r/\|\|\s*(echo|printf)\b[^\n|&;]*\b(skip|skipping|skipped|not installed|not available|unavailable|not found)\b/i,
    ~r/\|\|\s*exit\s+0\b/
  ]

  # Recipes that report the environment rather than build or test it. A
  # failure they print is their output, not a masked step.
  @diagnostic ~w(doctor diagnose diagnostics status info help about version env)

  defp find_6_1_5(repo) do
    for rel <- files(repo),
        just_recipe?(rel) or must_recipe?(rel),
        not suppressed?(repo, rel, "6.1.5"),
        text = read(repo, rel),
        text != nil,
        rows = with_recipe(rel, text),
        {{{line, n}, {above, _}, recipe}, idx} <- Enum.with_index(rows),
        recipe not in @diagnostic,
        not comment_line?(line),
        not allows?(line, "6.1.5"),
        not allows?(above, "6.1.5"),
        shell = must_shell(rel, line),
        Enum.any?(@silent, &Regex.match?(&1, strip_trailing_comment(shell))),
        fallback_outside_quotes?(shell),
        not loud_failure?(shell, rows, idx, recipe),
        do:
          {rel, n,
           "failure turned into success: #{line |> String.trim() |> String.slice(0, 120)}"}
  end

  defp comment_line?(line), do: Regex.match?(~r/\A\s*#/, line)

  # A Mustfile `run:` value is a YAML scalar: its surrounding quotes
  # are YAML, not shell, so decode them before quote analysis or
  # `run: "false || echo skipped"` hides an executable fallback.
  defp must_shell(rel, line) do
    if must_recipe?(rel) do
      case Regex.run(~r/\A\s*-?\s*run:\s*(.*)\z/, line) do
        [_, value] -> yaml_scalar(String.trim(value))
        _ -> line
      end
    else
      line
    end
  end

  defp yaml_scalar(<<?", rest::binary>>) do
    rest
    |> String.replace_suffix("\"", "")
    |> String.replace("\\\"", "\"")
    |> String.replace("\\\\", "\\")
  end

  defp yaml_scalar(<<?', rest::binary>>) do
    rest
    |> String.replace_suffix("'", "")
    |> String.replace("''", "'")
  end

  defp yaml_scalar(value), do: value

  # The `||` of a silent skip must be a shell operator, not printed
  # text: `@echo "Running: cargo build || exit 0"` logs a command.
  # A fallback inside a command substitution, or in a `bash -c`
  # script argument, still executes and still counts.
  defp fallback_outside_quotes?(line) do
    Regex.match?(~r/\b(?:bash|sh)\s+-c\b/, line) or
      scan_operators(String.graphemes(line), nil, [])
  end

  defp scan_operators([], _quote, _stack), do: false
  defp scan_operators(["|", "|" | _], nil, _stack), do: true

  defp scan_operators(["\\", _escaped | rest], quote, stack) when quote != "'",
    do: scan_operators(rest, quote, stack)

  defp scan_operators(["$", "(" | rest], quote, stack) when quote != "'",
    do: scan_operators(rest, nil, [quote | stack])

  defp scan_operators([")" | rest], nil, [quote | stack]),
    do: scan_operators(rest, quote, stack)

  defp scan_operators([ch | rest], nil, stack) when ch in ["\"", "'"],
    do: scan_operators(rest, ch, stack)

  defp scan_operators([ch | rest], quote, stack) when ch == quote,
    do: scan_operators(rest, nil, stack)

  defp scan_operators([_ch | rest], quote, stack),
    do: scan_operators(rest, quote, stack)

  # `cmd || echo "not found"; exit 1`, or the same with `exit 1` as the
  # next step of the recipe, cannot produce silent green: the fallback
  # message is followed by a loud failure.
  defp loud_failure?(line, rows, idx, recipe) do
    # Only executable shell counts: an exit named in a trailing comment
    # (`# should use ; exit 1`) or inside a quoted message runs nothing.
    code =
      line
      |> strip_trailing_comment()
      |> String.replace(~r/"[^"]*"|'[^']*'/, "")

    # `cmd || exit 0; exit 1` never reaches the loud exit when cmd fails.
    not Regex.match?(~r/\|\|\s*exit\s+0\b/, code) and
      (Regex.match?(~r/;\s*(exit\s+[1-9]\d*|false)\b/, code) or
         case Enum.at(rows, idx + 1) do
           {{next, _}, _, ^recipe} ->
             Regex.match?(~r/\A\s*@?(exit\s+[1-9]\d*|false)\s*(#.*)?\z/, next)

           _ ->
             false
         end)
  end

  defp with_recipe(rel, text) do
    header =
      if must_recipe?(rel),
        do: ~r/^\s*-\s*name:\s*["']?([A-Za-z0-9_.-]+)/,
        else: ~r/^@?([A-Za-z0-9_-]+)(?:\s[^:\n]*)?:(?!=)/

    text
    |> with_previous()
    |> Enum.map_reduce(nil, fn {{line, _}, _} = pair, current ->
      current =
        case Regex.run(header, line) do
          [_, name] -> name
          _ -> current
        end

      {{elem(pair, 0), elem(pair, 1), current}, current}
    end)
    |> elem(0)
  end

  # ── 7.1.3 spdx-audit ────────────────────────────────────────────────

  # Comment closers, emphasis and string ends after the expression.
  @closers ~r/(\s*(\*\)|\*\/|-->|-\}|\|\#|\#\}|\*+|"\s*,?|'\s*,?|,))+\s*\z/
  # Prose after the expression on the same line.
  @separator ~r/(\s+(—|–|--|\/\/|\|)(\s.*)?|(?<=[A-Za-z0-9+)])[.;,](\s.*)?)\z/
  @templates ~w(.tmpl .template .mustache .hbs .j2 .jinja .eex)
  @spdx_id ~r/\A[A-Za-z0-9][A-Za-z0-9.\-]*\+?\z/
  @operators ~w(AND OR WITH)

  defp find_7_1_3(repo) do
    # From the same tracked regular-file inventory as the headers: an
    # untracked LICENSES/ file, or a directory wearing a licence name,
    # must not make a clean checkout pass.
    texts =
      repo
      |> files()
      |> Enum.filter(&String.starts_with?(&1, "LICENSES/"))
      |> Enum.map(&(&1 |> Path.basename() |> Path.rootname()))
      |> MapSet.new()

    for rel <- files(repo),
        Path.extname(rel) not in @templates,
        not suppressed?(repo, rel, "7.1.3"),
        text = read(repo, rel),
        text != nil,
        lines = head(text, 10),
        not Enum.any?(lines, &allows?(&1, "7.1.3")),
        {line, n} <- Enum.with_index(lines, 1),
        [_, raw] <- [Regex.run(@spdx_tag, line)],
        detail = raw |> spdx_expression() |> spdx_problem(texts),
        detail != nil,
        do: {rel, n, detail}
  end

  @doc false
  def spdx_expression(raw),
    do:
      raw
      |> String.replace(@closers, "")
      |> String.replace(@separator, "")
      |> String.replace(@closers, "")
      |> String.trim()

  @doc false
  # nil when `expr` is a well-formed SPDX expression whose licences and
  # exceptions all have a text in LICENSES/; else what is wrong with it.
  def spdx_problem(expr, texts) do
    case spdx_ids(expr) do
      {:error, why} ->
        "malformed SPDX expression #{inspect(expr)}: #{why}"

      {:ok, ids} ->
        # Roles are preserved from the parse: a licence id after WITH
        # (`MIT WITH Apache-2.0`) is not an exception, and an exception
        # id in licence position is not a licence, however well known
        # each is in its own list.
        scrambled_licences =
          for {:licence, id} <- ids, not known_licence_id?(id), do: id

        scrambled_exceptions =
          for {:exception, id} <- ids, not known_exception_id?(id), do: id

        cond do
          scrambled_licences != [] ->
            "not an SPDX licence or exception id: #{Enum.join(scrambled_licences, ", ")}"

          scrambled_exceptions != [] ->
            "not an SPDX exception id: #{Enum.join(scrambled_exceptions, ", ")} " <>
              "(WITH takes an exception, not a licence)"

          true ->
            # `GPL-3.0+` is itself a (deprecated) licence id with its
            # own LICENSES/GPL-3.0+.txt; `MPL-2.0+` is the or-later
            # operator over MPL-2.0. Either text satisfies the header.
            case Enum.reject(ids, fn {_role, id} ->
                   MapSet.member?(texts, id) or
                     MapSet.member?(texts, String.trim_trailing(id, "+"))
                 end) do
              [] -> nil
              missing -> "no LICENSES/ text for #{Enum.map_join(missing, ", ", &elem(&1, 1))}"
            end
        end
    end
  end

  # A matching LICENSES/ filename does not validate a scrambled id:
  # CC-SA-BY-4.0 with LICENSES/CC-SA-BY-4.0.txt is still not SPDX.
  # LicenseRef-* custom licences and WITH exceptions are retained.
  defp known_licence_id?(id) do
    String.starts_with?(id, "LicenseRef-") or
      (Code.ensure_loaded?(Hypatia.SPDX) and
         function_exported?(Hypatia.SPDX, :licence_id?, 1) and
         (Hypatia.SPDX.licence_id?(id) or
            Hypatia.SPDX.licence_id?(String.trim_trailing(id, "+")))) or
      not Code.ensure_loaded?(Hypatia.SPDX)
  end

  defp known_exception_id?(id) do
    (Code.ensure_loaded?(Hypatia.SPDX) and
       function_exported?(Hypatia.SPDX, :exception_id?, 1) and
       Hypatia.SPDX.exception_id?(id)) or
      not Code.ensure_loaded?(Hypatia.SPDX)
  end

  @doc false
  # `{:ok, [{:licence | :exception, id}]}` — operand roles preserved so
  # each id is validated against its own list (see `spdx_problem/2`).
  def spdx_ids(expr) do
    tokens = expr |> String.replace(~r/([()])/, " \\1 ") |> String.split(~r/\s+/, trim: true)

    case tokens do
      [] ->
        {:error, "empty"}

      _ ->
        case parse_or(tokens) do
          {:ok, ids, []} ->
            # Ids keep their original spelling, `+` included: it is
            # part of deprecated ids such as GPL-3.0+ and of the
            # or-later operator, and licence-text lookup needs it.
            # An exception carrying one fails validation as unknown.
            {:ok, ids}

          {:ok, _, [t | _]} ->
            {:error, "unexpected #{inspect(t)}"}

          {:error, _} = e ->
            e
        end
    end
  end

  # SPDX license expression grammar (SPDX 2.3 Annex D), precedence WITH > AND > OR:
  #   or-expr   = and-expr *("OR" and-expr)
  #   and-expr  = with-expr *("AND" with-expr)
  #   with-expr = atom ["WITH" exception-id]
  #   atom      = license-id | "(" or-expr ")"
  defp parse_or(ts), do: parse_chain(ts, "OR", &parse_and/1)
  defp parse_and(ts), do: parse_chain(ts, "AND", &parse_with/1)

  defp parse_chain(ts, op, sub) do
    with {:ok, ids, rest} <- sub.(ts) do
      case rest do
        [^op | more] ->
          with {:ok, more_ids, rest2} <- parse_chain(more, op, sub),
               do: {:ok, ids ++ more_ids, rest2}

        _ ->
          {:ok, ids, rest}
      end
    end
  end

  # WITH binds to a simple licence expression only (Annex D): after a
  # parenthesised compound it is left unconsumed and so rejected.
  defp parse_with(["(" | _] = ts), do: parse_atom(ts)

  defp parse_with(ts) do
    with {:ok, ids, rest} <- parse_atom(ts) do
      case rest do
        ["WITH", exc | rest2] ->
          if id?(exc),
            do: {:ok, ids ++ [{:exception, exc}], rest2},
            else: {:error, "#{inspect(exc)} is not an exception id"}

        ["WITH"] ->
          {:error, "WITH needs an exception id"}

        _ ->
          {:ok, ids, rest}
      end
    end
  end

  defp parse_atom(["(" | rest]) do
    with {:ok, ids, rest2} <- parse_or(rest) do
      case rest2 do
        [")" | rest3] -> {:ok, ids, rest3}
        _ -> {:error, "unbalanced parentheses"}
      end
    end
  end

  defp parse_atom([t | rest]) do
    if id?(t),
      do: {:ok, [{:licence, t}], rest},
      else: {:error, "#{inspect(t)} is not a licence id"}
  end

  defp parse_atom([]), do: {:error, "an operator needs a licence after it"}

  defp id?(t), do: t not in ["(", ")" | @operators] and t =~ @spdx_id

  # ── 8.1.2 pinned-deps ───────────────────────────────────────────────

  # manifest basename => {lockfiles, how to tell it declares dependencies}
  @manifests %{
    "Cargo.toml" => {~w(Cargo.lock), :cargo},
    "package.json" => {~w(bun.lock bun.lockb deno.lock pnpm-lock.yaml), :npm},
    "mix.exs" => {~w(mix.lock), :mix},
    "deno.json" => {~w(deno.lock), :deno},
    "deno.jsonc" => {~w(deno.lock), :deno},
    "gleam.toml" => {~w(manifest.toml), :gleam},
    "Project.toml" => {["Manifest.toml", ~r/\AManifest-v\d+\.\d+\.toml\z/], :julia}
  }

  defp find_8_1_2(repo) do
    files = files(repo)
    present = MapSet.new(files)

    for rel <- files,
        {:ok, {locks, kind}} <- [Map.fetch(@manifests, Path.basename(rel))],
        not suppressed?(repo, rel, "8.1.2"),
        text = read(repo, rel),
        text != nil,
        declares_deps?(kind, text),
        not deps_allowed?(kind, text),
        not locked?(repo, rel, locks, present, kind, text),
        lock_names = if(kind == :mix, do: [mix_lockfile(text)], else: locks),
        do:
          {rel, 1,
           "dependencies declared, no #{lock_names |> Enum.map(&lock_name/1) |> Enum.join(" / ")} here or above"}
  end

  # A regex lockfile alternative (Julia's versioned manifest) has no
  # String.Chars implementation; render it as the file it stands for
  # instead of raising while constructing the finding.
  defp lock_name(%Regex{}), do: "Manifest-v<version>.toml"
  defp lock_name(lock), do: lock

  defp locked?(repo, rel, locks, present, kind, text) do
    # A Cargo manifest declaring its own [workspace] is its own
    # workspace root (this repo's scripts/ci-tools/Cargo.toml is one):
    # an ancestor Cargo.lock does not govern it, however near. A
    # member manifest without [workspace] may use the root lockfile.
    # A Mix project likewise owns its lockfile: an ancestor mix.lock
    # governs it only as an umbrella root (apps_path declared there,
    # this project under its apps/).
    # Each directory with the lockfile names that govern there: a Mix
    # project's configured `lockfile:` name, not always mix.lock, and
    # an umbrella root's configured name for its children.
    dir_locks =
      cond do
        kind == :cargo and Regex.match?(~r/^\[workspace\]\s*(?:#[^\n]*)?$/m, text) ->
          [{Path.dirname(rel), locks}]

        kind == :mix ->
          [{Path.dirname(rel), [mix_lockfile(text)]}] ++
            for dir <- umbrella_ancestors(repo, rel, present) do
              manifest = if dir == ".", do: "mix.exs", else: dir <> "/mix.exs"
              {dir, [mix_lockfile(read(repo, manifest) || "")]}
            end

        true ->
          for dir <- rel |> Path.dirname() |> ancestors(), do: {dir, locks}
      end

    dir_locks
    |> Enum.any?(fn {dir, locks} ->
      Enum.any?(locks, fn
        %Regex{} = re ->
          Enum.any?(present, fn f ->
            Path.dirname(f) == dir and Regex.match?(re, Path.basename(f))
          end)

        lock ->
          # A configured lockfile may name a parent (`../deps.lock`);
          # resolve it against its project directory and normalize
          # back to the inventory's repository-relative form.
          path = if dir == ".", do: lock, else: Path.join(dir, lock)
          MapSet.member?(present, normalize_rel(path))
      end)
    end)
  end

  defp umbrella_ancestors(repo, rel, present) do
    rel
    |> Path.dirname()
    |> ancestors()
    |> Enum.filter(fn dir ->
      manifest = if dir == ".", do: "mix.exs", else: dir <> "/mix.exs"

      # Child membership follows the configured apps_path, not a
      # hard-coded apps/: an umbrella may keep children elsewhere,
      # and an unrelated project under apps/ is not a child.
      with true <- MapSet.member?(present, manifest),
           text when is_binary(text) <- read(repo, manifest),
           apps_path when is_binary(apps_path) <- mix_config_literal(text, :apps_path) do
        prefix =
          normalize_rel(if(dir == ".", do: apps_path, else: Path.join(dir, apps_path))) <> "/"

        String.starts_with?(rel, prefix)
      else
        _ -> false
      end
    end)
  end

  # The literal `lockfile: "deps.lock"` a Mix project configures, or
  # the default.
  defp mix_lockfile(text), do: mix_config_literal(text, :lockfile) || "mix.lock"

  # A literal string config value (`lockfile:`, `apps_path:`),
  # extracted from the AST where the file parses, never by evaluating
  # it; a computed value yields nil.
  defp mix_config_literal(text, key) do
    case Code.string_to_quoted(text) do
      {:ok, ast} ->
        {_ast, value} =
          Macro.prewalk(ast, nil, fn
            {^key, value} = node, acc when is_binary(value) -> {node, acc || value}
            node, acc -> {node, acc}
          end)

        value

      _ ->
        case Regex.run(~r/#{key}:\s*"([^"]+)"/, text) do
          [_, value] -> value
          _ -> nil
        end
    end
  end

  defp normalize_rel(path) do
    path
    |> Path.split()
    |> Enum.reduce([], fn
      ".", acc -> acc
      "..", [head | tail] when head != ".." -> tail
      segment, acc -> [segment | acc]
    end)
    |> Enum.reverse()
    |> Path.join()
  end

  defp ancestors("."), do: ["."]
  defp ancestors(dir), do: [dir | ancestors(Path.dirname(dir))]

  # A justified `hypatia: allow rsr/8.1.2 -- reason` on the dependency
  # declaration line, or the line above it, exempts the manifest.
  defp deps_allowed?(kind, text) do
    lines = String.split(text, "\n")

    case Enum.find_index(lines, &declaration_line?(kind, &1)) do
      nil ->
        false

      idx ->
        allows?(Enum.at(lines, idx), "8.1.2") or
          (idx > 0 and allows?(Enum.at(lines, idx - 1), "8.1.2"))
    end
  end

  defp declaration_line?(:cargo, line),
    do: Regex.match?(~r/^\[(workspace\.|target\.)?[^\]]*dependencies(\.[^\]]+)?\]/, line)

  defp declaration_line?(:mix, line),
    do: Regex.match?(~r/(?:defp?\s+deps\b|deps:\s*\[)/, line)

  defp declaration_line?(:npm, line),
    do: Regex.match?(~r/"(dev|optional|peer)?[Dd]ependencies"\s*:/, line)

  defp declaration_line?(:deno, line), do: Regex.match?(~r/"imports"\s*:/, line)
  defp declaration_line?(:gleam, line), do: Regex.match?(~r/^\[(dev-)?dependencies\]/, line)
  defp declaration_line?(:julia, line), do: Regex.match?(~r/^\[deps\]/, line)

  # Target-specific tables: [target.x86_64-unknown-linux-gnu.dependencies],
  # [target.'cfg(unix)'.dependencies] and their per-dependency subtables.
  defp declares_deps?(:cargo, text),
    do:
      Regex.match?(
        ~r/^\[(workspace\.)?(dev-|build-)?dependencies\]\s*(?:#[^\n]*)?\n(\s*#[^\n]*\n)*\s*(?:[A-Za-z0-9_-]+|\"[^\"\n]+\"|'[^'\n]+')\s*=/m,
        text
      ) or
        Regex.match?(
          ~r/^\[(workspace\.)?(dev-|build-)?dependencies\.[^\]]+\]\s*(?:#[^\n]*)?$/m,
          text
        ) or
        Regex.match?(
          ~r/^\[target\.(?:'[^']+'|"[^"]+"|[^\].]+)\.(dev-|build-)?dependencies\]\s*(?:#[^\n]*)?\n(\s*#[^\n]*\n)*\s*(?:[A-Za-z0-9_-]+|\"[^\"\n]+\"|'[^'\n]+')\s*=/m,
          text
        ) or
        Regex.match?(
          ~r/^\[target\.(?:'[^']+'|"[^"]+"|[^\].]+)\.(dev-|build-)?dependencies\.[^\]]+\]\s*(?:#[^\n]*)?$/m,
          text
        )

  defp declares_deps?(:npm, text) do
    case Jason.decode(text) do
      {:ok, %{} = map} ->
        Enum.any?(~w(dependencies devDependencies optionalDependencies peerDependencies), fn k ->
          match?(%{} = m when map_size(m) > 0, Map.get(map, k))
        end)

      _ ->
        true
    end
  end

  # `defp deps do [{:jason, "~> 1.4"}] end`, the keyword-body form
  # `defp deps, do: [{:jason, "~> 1.4"}]`, a public `def deps`, the
  # list written inline in project/0, and any number of comment lines
  # before the first tuple all declare dependencies; an empty list
  # does not. The AST is inspected where the file parses (parsed,
  # never evaluated), so documentation between `defp deps do` and its
  # list cannot hide the dependencies; the regexes remain for files
  # that do not parse.
  defp declares_deps?(:mix, text) do
    case mix_ast_deps?(text) do
      # A successful parse is authoritative: comments and strings in a
      # dependency-free project must not invent a declaration.
      {:ok, found} ->
        found

      :error ->
        Regex.match?(
          ~r/defp?\s+deps\b[^\n]*(?:\n\s*(?:#[^\n]*)?)*?\[\s*(?:#[^\n]*\n\s*)*\{/,
          text
        ) or
          Regex.match?(~r/deps:\s*\[\s*(?:#[^\n]*\n\s*)*\{/, text)
    end
  end

  defp declares_deps?(:deno, text) do
    # Dependencies may be declared only through scoped mappings
    # (`"scopes": {"./": {"@std/assert": "jsr:..."}}`), with no
    # top-level imports object.
    Regex.match?(
      ~r/"imports"\s*:\s*\{\s*(?:\/\/[^\n]*\n\s*|\/\*.*?\*\/\s*)*"/s,
      text
    ) or
      Regex.match?(~r/"scopes"\s*:\s*\{[^}]*\{[^}]*"/s, text)
  end

  defp declares_deps?(:gleam, text),
    do:
      Regex.match?(
        ~r/^\[(dev-)?dependencies\]\s*(?:#[^\n]*)?\n(\s*#[^\n]*\n)*\s*(?:[a-z_]+|\"[^\"\n]+\"|'[^'\n]+')\s*=/m,
        text
      )

  defp declares_deps?(:julia, text),
    do:
      Regex.match?(
        ~r/^\[deps\]\s*(?:#[^\n]*)?\n(\s*#[^\n]*\n)*\s*(?:\w+|\"[^\"\n]+\"|'[^'\n]+')\s*=/m,
        text
      )

  defp mix_ast_deps?(text) do
    case Code.string_to_quoted(text) do
      {:ok, ast} ->
        # Literal module attributes (`@deps [{:jason, "~> 1.4"}]`
        # returned as `deps: @deps`) resolve without evaluating the
        # manifest.
        {_ast, attrs} =
          Macro.prewalk(ast, %{}, fn
            {:@, _, [{name, _, [value]}]} = node, acc when is_atom(name) ->
              {node, Map.put(acc, name, value)}

            node, acc ->
              {node, acc}
          end)

        {_ast, found} =
          Macro.prewalk(ast, false, fn
            {kind, _, [{:deps, _, _}, [do: body]]} = node, acc
            when kind in [:def, :defp] ->
              {node, acc or dep_list?(body, attrs)}

            {:deps, deps} = node, acc ->
              {node, acc or dep_list?(deps, attrs)}

            node, acc ->
              {node, acc}
          end)

        {:ok, found}

      _ ->
        :error
    end
  end

  # A dependency list declares lockable dependencies when any entry
  # needs a lock entry. Purely local path (or in_umbrella) deps are
  # not locked by Mix, so a project with only those needs no
  # lockfile; its local children are judged as manifests themselves.
  # Concatenated lists are inspected operand by operand, conditional
  # branches without evaluating the manifest, and literal module
  # attributes by resolving the reference (once, so a self-reference
  # cannot loop).
  defp dep_list?(deps, attrs) when is_list(deps),
    do: Enum.any?(deps, &lockable_dep?(&1, attrs))

  defp dep_list?({:++, _, [left, right]}, attrs),
    do: dep_list?(left, attrs) or dep_list?(right, attrs)

  defp dep_list?({:__block__, _, exprs}, attrs) do
    # Literal local bindings (`base = [{:jason, "~> 1.4"}]; base`)
    # resolve like module attributes, without evaluating the manifest.
    attrs =
      Enum.reduce(exprs, attrs, fn
        {:=, _, [{name, _, context}, value]}, acc when is_atom(name) and is_atom(context) ->
          Map.put(acc, {:local, name}, value)

        _expr, acc ->
          acc
      end)

    dep_list?(List.last(exprs), attrs)
  end

  defp dep_list?({name, _, context}, attrs) when is_atom(name) and is_atom(context) do
    case Map.pop(attrs, {:local, name}) do
      {nil, _attrs} -> false
      {value, rest} -> dep_list?(value, rest)
    end
  end

  defp dep_list?({kind, _, [_condition, branches]}, attrs)
       when kind in [:if, :unless] and is_list(branches) do
    Enum.any?(branches, fn
      {_key, body} -> dep_list?(body, attrs)
      _ -> false
    end)
  end

  defp dep_list?({:case, _, [_expr, [do: clauses]]}, attrs),
    do: Enum.any?(clauses, &dep_list?(&1, attrs))

  defp dep_list?({:cond, _, [[do: clauses]]}, attrs),
    do: Enum.any?(clauses, &dep_list?(&1, attrs))

  defp dep_list?({:->, _, [_patterns, body]}, attrs), do: dep_list?(body, attrs)

  defp dep_list?({:@, _, [{name, _, context}]}, attrs)
       when is_atom(name) and is_atom(context) do
    case Map.pop(attrs, name) do
      {nil, _attrs} -> false
      {value, rest} -> dep_list?(value, rest)
    end
  end

  defp dep_list?(_, _attrs), do: false

  defp lockable_dep?({:|, _, [head, _tail]}, attrs), do: lockable_dep?(head, attrs)

  defp lockable_dep?({name, opts}, _attrs) when is_atom(name) and is_list(opts),
    do: Keyword.keyword?(opts) and not local_dep?(opts)

  defp lockable_dep?({name, version}, _attrs) when is_atom(name) and is_binary(version),
    do: true

  # A requirement held in a literal module attribute or local binding
  # (`{:jason, @jason_version}`) still needs its lock entry.
  defp lockable_dep?({name, {:@, _, [{attr, _, context}]}}, attrs)
       when is_atom(name) and is_atom(attr) and is_atom(context),
       do: is_binary(Map.get(attrs, attr))

  defp lockable_dep?({name, {var, _, context}}, attrs)
       when is_atom(name) and is_atom(var) and is_atom(context),
       do: is_binary(Map.get(attrs, {:local, var}))

  defp lockable_dep?({:{}, _, [name, _version, opts]}, _attrs)
       when is_atom(name) and is_list(opts),
       do: not local_dep?(opts)

  defp lockable_dep?(_, _attrs), do: false

  defp local_dep?(opts) do
    Keyword.keyword?(opts) and
      (Keyword.has_key?(opts, :path) or Keyword.has_key?(opts, :in_umbrella))
  end
end
