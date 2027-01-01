# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.RsrContent do
  @moduledoc """
  Content detectors for the RSR oracle: criteria a scan of the tracked files can
  decide. Each returns `{verdict, evidence}`, where evidence is a list of short
  strings naming what decided it.

  The rule for every detector: `:pass` needs a completed scan that found nothing,
  `:fail` needs a breach that is unambiguous, and anything else is `:unverified`.

    * 4.1.1 every tracked source file carries an SPDX header. A `REUSE.toml` can
      supply one from outside the file and is not read, so it turns a miss into
      `:unverified`.
    * 4.1.4 no `http://` URL in code or configuration, IP-literal hosts
      included. Prose is the scanner's `content_patterns/http_in_docs`, which
      the caller passes in; only findings in tracked, in-scope files count.
    * 4.1.5 no MD5 or SHA-1 use. Whether a use is "for security purposes" is a
      judgement, so a hit is `:unverified`, never `:fail`, until its line says
      why it is not one.
    * 6.1.5 no `|| echo … skip` in a just recipe or a workflow. A handler that
      goes on to fail (`exit 1`, `false`) is not a skip, on whichever line of
      the handler the failure sits; an unclosed handler is `:unverified`.
    * 7.1.3 every SPDX header names licences on the SPDX list, or ones whose text
      the repository ships in `LICENSES/`. A `.license` sidecar's header is
      judged too, since 4.1.1 accepts the sidecar in place of a header.
    * 8.1.2 every manifest that declares dependencies has a tracked lockfile
      beside or above it. An empty dependency table declares none. A manifest
      of a kind not handled here is `:unverified`.

  A line is exempted by the scanner's own inline directive, under the module name
  `rsr_content`: `# hypatia: allow rsr_content/weak_hash -- <reason>`. The types
  are `http_url`, `weak_hash` and `silent_skip`. There is none for a licence.

  Files come from `git ls-files`, so the result describes the repository and not
  whatever is lying in the checkout. A path that is not the root of a checkout
  gives `:unverified` throughout. Vendored code and frozen history are left out.
  """

  alias Hypatia.ScannerSuppression

  @type verdict :: :pass | :fail | :unverified
  @ids ~w(4.1.1 4.1.4 4.1.5 6.1.5 7.1.3 8.1.2)

  # Source in the languages a tracked tree may hold, not only the estate's own:
  # a file this list misses is a file no detector reads, and a clean scan over
  # the rest must not pass for it.
  @source_exts ~w(.sh .bash .zsh .fish .ps1 .bat .cmd .awk .tcl .rs .js .mjs .cjs .jsx
                  .ts .mts .cts .tsx .vue .svelte .ex .exs .erl .hrl .zig .idr .lidr
                  .agda .lagda .adb .ads .ats .sats .dats .ml .mli .re .rei .hs .lhs
                  .purs .elm .jl .gleam .lean .affine .ncl .v .sv .svh .vhd .vhdl .thy
                  .res .resi .c .h .cc .cpp .cxx .c++ .hh .hpp .hxx .cs .fs .fsx .vb
                  .java .kt .kts .scala .sc .groovy .clj .cljs .cljc .rkt .scm .ss
                  .py .pyi .rb .rake .php .pl .pm .lua .r .swift .m .mm .go .dart
                  .nim .cr .d .pas .f90 .f95 .for .asm .s .sql .hx .sol .move .proto
                  .graphql .odin .bqn .apl .smt2 .kdb .q)
  @config_exts ~w(.yml .yaml .toml .json .deed .just .dhall .cfg .ini .conf)
  @config_names ~w(Justfile justfile Mustfile Containerfile Dockerfile)
  # Compiler output, which carries no header of its own.
  @generated ~w(.res.js .bs.js .min.js)

  @vendored ~w(deps node_modules target _build .lake vendor .deno)
  @test_dirs ~w(test tests fixtures test-fixtures)
  # Fixtures are inputs, often broken on purpose; a test itself is source.
  @fixture_dirs ~w(fixtures test-fixtures)

  @header_lines 20
  @spdx_tag ~r/SPDX-License-Identifier:[ \t]*([^\r\n]*)/
  @spdx_header ~r/^[^A-Za-z0-9]{0,12}SPDX-License-Identifier:[ \t]*([^\r\n]*)/

  # Names that are identifiers rather than addresses (XML namespaces, DOCTYPEs),
  # loopback and private addresses, and the hosts RFC 2606 and 6761 reserve.
  # The host may be a name, an IPv4 literal or a bracketed IPv6 literal; the
  # exemptions need a host boundary, so `127.0.0.1.evil.example` is a name.
  @http_url ~r/\bhttp:\/\/(?!(?:localhost|127(?:\.\d{1,3}){3}|0\.0\.0\.0|10(?:\.\d{1,3}){3}|192\.168(?:\.\d{1,3}){2}|172\.(?:1[6-9]|2\d|3[01])(?:\.\d{1,3}){2}|169\.254(?:\.\d{1,3}){2})(?![\w.-])|www\.w3\.org\/|www\.apple\.com\/DTDs\/|www\.freedesktop\.org\/standards\/|json-schema\.org\/|(?:[\w-]+\.)*example(?:\.(?:com|org|net))?(?![\w.-])|[\w.-]+\.(?:test|invalid|localhost|local|internal)(?![\w.-]))(?:[A-Za-z0-9-]+\.[A-Za-z0-9.-]*[A-Za-z]|\d{1,3}(?:\.\d{1,3}){3}(?![\w.-])|\[(?!::1\]|fe[89ab][0-9a-f]*:|f[cd][0-9a-f]{2}:)[0-9a-f]*:[0-9a-f:]+\])/i

  @weak_hash ~r/(?<!command -v )\b(?:md5|sha1)sum\b|(?<!command -v )\bshasum(?:\s+(?!-a\s*(?:224|256|384|512)|or\b)["$.\/\w-]|\s*(?:[|)`]|$))|\bopenssl\s+(?:dgst\s+(?:-\S+\s+)*-)?(?:md5|sha1)\b|:erlang\.md5\b|:crypto\.hash(?:_init)?\(\s*:(?:md5|sha)\b|createHash\(\s*["'](?:md5|sha-?1)["']|\bhashlib\.(?:md5|sha1)\b|\bhashlib\.new\(\s*["'](?:md5|sha1)["']|digest\(\s*["']SHA-1["']|\b(?:Md5|Sha1)::|\bhash\.crypto\.(?:legacy\.)?(?:Md5|Sha1)\b|\bcrypto\.hash\.(?:Md5|Sha1)\b/i

  @silent_skip ~r/\|\|\s*(?:\{\s*)?(?:echo|printf)\b[^\n]*\bskip(?:s|ped|ping)?\b/i
  @echo_skip ~r/\b(?:echo|printf)\b[^\n]*\bskip(?:s|ped|ping)?\b/i
  @handler_open ~r/\|\|\s*\{\s*(?:#.*)?$/
  @handler_close ~r/(?:^|[;\s])\}(?:\s|;|$)/
  @still_fails ~r/\bexit\s+[1-9]|(?:^|[;|&{]\s*)false\b/

  # Words inside a quoted skip message are not failure commands:
  # `echo "SKIP: tests returned false"` succeeds.
  defp still_fails?(line) do
    line
    |> String.replace(~r/"[^"]*"|'[^']*'/, "")
    |> String.match?(@still_fails)
  end

  @lockfiles %{
    "Cargo.toml" => ~w(Cargo.lock),
    "package.json" =>
      ~w(bun.lock deno.lock pnpm-lock.yaml package-lock.json npm-shrinkwrap.json yarn.lock),
    "mix.exs" => ~w(mix.lock),
    "gleam.toml" => ~w(manifest.toml)
  }
  # `build.zig.zon` is absent on purpose: it holds each dependency's hash itself.
  @unhandled_manifests ~w(rebar.config Project.toml Gemfile go.mod pyproject.toml
                          requirements.txt opam alire.toml pack.toml composer.json lakefile.toml
                          lakefile.lean stack.yaml cabal.project deno.json)

  @doc "The criteria this module decides."
  def ids, do: @ids

  @doc """
  Assess `repo`. `http_docs` is the scanner's `http_in_docs` findings, as
  repo-relative paths, or `:unavailable` when that scan did not complete.
  """
  @spec assess(Path.t(), [String.t()] | :unavailable) ::
          %{String.t() => {verdict(), [String.t()]}}
  def assess(repo, http_docs) do
    case tracked(repo) do
      {:ok, paths} ->
        files = Enum.reject(paths, &out_of_scope?/1)
        texts = read(repo, Enum.filter(files, &text_wanted?/1))

        %{
          "4.1.1" => spdx_present(files, texts),
          "4.1.4" => https_only(files, texts, http_docs),
          "4.1.5" => no_weak_hash(texts),
          "6.1.5" => no_silent_skip(texts),
          "7.1.3" => spdx_resolves(files, texts),
          "8.1.2" => deps_locked(files, texts)
        }

      :unavailable ->
        Map.new(@ids, &{&1, {:unverified, ["not the root of a git checkout"]}})
    end
  end

  # --- files -----------------------------------------------------------------

  # Mode 100644 and 100755 only: a symlink's target is read under its own name,
  # and a submodule is another repository.
  defp tracked(repo) do
    with true <- File.dir?(repo),
         {"\n", 0} <- git(repo, ["rev-parse", "--show-prefix"]),
         {listing, 0} <- git(repo, ["ls-files", "--stage", "-z"]),
         [_ | _] = entries <- String.split(listing, <<0>>, trim: true) do
      {:ok, for("100" <> rest <- entries, [_, path] = :binary.split(rest, "\t"), do: path)}
    else
      _ -> :unavailable
    end
  rescue
    ErlangError -> :unavailable
  end

  defp git(repo, args), do: System.cmd("git", args, cd: repo, stderr_to_stdout: true)

  defp out_of_scope?(path) do
    Enum.any?(Path.split(Path.dirname(path)), &(&1 in @vendored)) or
      String.starts_with?(path, ScannerSuppression.frozen_history_prefixes())
  end

  # A `.license` sidecar is read so 7.1.3 can judge the identifier 4.1.1
  # accepts it for; it is neither source nor configuration for the rest.
  defp text_wanted?(path),
    do: source?(path) or config?(path) or prose?(path) or String.ends_with?(path, ".license")

  defp source?(path),
    do:
      String.downcase(Path.extname(path)) in @source_exts and
        not String.ends_with?(path, @generated)

  defp config?(path),
    do: Path.extname(path) in @config_exts or Path.basename(path) in @config_names

  defp prose?(path), do: Path.extname(path) in ~w(.adoc .md)

  defp test_file?(path), do: under?(path, @test_dirs)
  defp fixture?(path), do: under?(path, @fixture_dirs)
  defp under?(path, dirs), do: Enum.any?(Path.split(Path.dirname(path)), &(&1 in dirs))

  defp recipe?(path) do
    Path.basename(path) in ~w(Justfile justfile) or Path.extname(path) == ".just" or
      (Path.dirname(path) == ".github/workflows" and Path.extname(path) in ~w(.yml .yaml))
  end

  defp read(repo, paths) do
    Map.new(paths, fn path ->
      case File.read(Path.join(repo, path)) do
        {:ok, text} -> {path, text}
        {:error, _} -> {path, :unreadable}
      end
    end)
  end

  # A scan that could not read a file it needed has not established a pass.
  defp conclude(verdict, hits, texts) do
    unread = for {path, :unreadable} <- texts, do: "unreadable: " <> path

    cond do
      hits != [] -> {verdict, Enum.sort(hits)}
      unread != [] -> {:unverified, Enum.sort(unread)}
      true -> {:pass, []}
    end
  end

  defp only(texts, keep?), do: Map.filter(texts, fn {path, _} -> keep?.(path) end)

  # --- 4.1.1 and 7.1.3 ---------------------------------------------------------

  defp spdx_present(files, texts) do
    sources = only(texts, &(source?(&1) and not fixture?(&1)))

    missing =
      for {path, text} <- sources,
          is_binary(text),
          not Regex.match?(@spdx_tag, head(text)),
          not sidecar_covers?(path, files, texts),
          do: path

    case {missing, reuse_toml?(files)} do
      {[_ | _], true} -> {:unverified, ["REUSE.toml is not read" | Enum.sort(missing)]}
      _ -> conclude(:fail, missing, sources)
    end
  end

  # An empty sidecar covers nothing: it must be readable and carry an
  # SPDX header itself.
  defp sidecar_covers?(path, files, texts) do
    sidecar = path <> ".license"

    sidecar in files and is_binary(texts[sidecar]) and
      Regex.match?(@spdx_tag, head(texts[sidecar]))
  end

  defp reuse_toml?(files), do: Enum.any?(files, &(Path.basename(&1) == "REUSE.toml"))

  defp spdx_resolves(files, texts) do
    shipped =
      for "LICENSES/" <> name <- files, into: MapSet.new(), do: Path.rootname(name, ".txt")

    scanned = only(texts, &(not fixture?(&1)))

    headers =
      for {path, text} <- scanned,
          is_binary(text),
          expression <- header(text),
          not placeholder?(expression),
          do: {path, expression}

    unresolved =
      for {path, expression} <- headers,
          bad <- unresolved_ids(expression, shipped),
          do: "#{path}: #{bad}"

    if headers == [] and unresolved == [],
      do: {:unverified, ["no SPDX header to check"]},
      else: conclude(:fail, unresolved, scanned)
  end

  # The file's own header is the first tag that opens a comment line; a later
  # one is text about SPDX.
  defp header(text) do
    text
    |> head()
    |> String.split("\n")
    |> Enum.find_value([], fn line ->
      case Regex.run(@spdx_header, line) do
        [_, rest] -> [expression(rest)]
        nil -> nil
      end
    end)
  end

  # What follows the expression on the line: a closing comment mark, the next tag
  # on a line that carries two, or the end of emphasis in a prose file.
  defp expression(rest) do
    rest
    |> String.split(~r{\s*(?:-->|\*/|-\}|--\s*$|//|\*\)|\|#)}, parts: 2)
    |> hd()
    |> String.trim()
    |> String.trim_trailing("*")
  end

  defp placeholder?(expression), do: Regex.match?(~r/\{\{|\A__\w+__\z/, expression)

  defp unresolved_ids("", _shipped), do: ["(empty)"]

  defp unresolved_ids(expression, shipped) do
    expression
    |> String.replace(["(", ")"], " ")
    |> String.split()
    |> licence_tokens()
    |> Enum.reject(fn token ->
      id = String.trim_trailing(token, "+")

      if String.starts_with?(id, "LicenseRef-") do
        MapSet.member?(shipped, id)
      else
        Hypatia.SPDX.licence_id?(id) or MapSet.member?(shipped, id)
      end
    end)
  end

  # `WITH` takes an exception, which is not a licence and is not judged here.
  defp licence_tokens(["WITH", _exception | rest]), do: licence_tokens(rest)
  defp licence_tokens([op | rest]) when op in ~w(AND OR), do: licence_tokens(rest)
  defp licence_tokens([id | rest]), do: [id | licence_tokens(rest)]
  defp licence_tokens([]), do: []

  defp head(text),
    do:
      text
      |> String.split("\n", parts: @header_lines + 1)
      |> Enum.take(@header_lines)
      |> Enum.join("\n")

  # --- 4.1.4, 4.1.5 and 6.1.5 --------------------------------------------------

  defp https_only(_files, _texts, :unavailable),
    do: {:unverified, ["the prose scan did not complete"]}

  defp https_only(files, texts, http_docs) do
    scanned = only(texts, &((source?(&1) or config?(&1)) and not test_file?(&1)))

    # The prose scanner walks the checkout, not git, so its findings are held
    # to the same tracked, in-scope files as every other detector: an untracked
    # scratch file is not the repository's. Findings arrive as "path:line".
    tracked = MapSet.new(files)

    prose =
      Enum.filter(http_docs, fn finding ->
        path = String.replace(finding, ~r/:\d+$/, "")
        MapSet.member?(tracked, path) and not test_file?(path)
      end)

    conclude(:fail, prose ++ line_hits(scanned, "http_url", &(&1 =~ @http_url)), scanned)
  end

  defp no_weak_hash(texts) do
    scanned = only(texts, &((source?(&1) or recipe?(&1)) and not test_file?(&1)))
    conclude(:unverified, line_hits(scanned, "weak_hash", &(&1 =~ @weak_hash), true), scanned)
  end

  defp no_silent_skip(texts) do
    scanned = only(texts, &recipe?/1)
    {fails, unresolved} = silent_skip_hits(scanned)

    cond do
      fails != [] -> {:fail, Enum.sort(fails)}
      unresolved != [] -> {:unverified, Enum.sort(unresolved)}
      true -> conclude(:fail, [], scanned)
    end
  end

  # A skip is judged with its whole handler: `|| { echo "cannot skip"` followed
  # by `exit 1` before the closing brace propagates the failure, so it passes.
  # A handler that never closes cannot be judged and is `:unverified`, as is a
  # handler opened on one line whose echo sits on a later one.
  defp silent_skip_hits(texts) do
    Enum.reduce(texts, {[], []}, fn
      {_path, :unreadable}, acc ->
        acc

      {path, text}, acc ->
        lines = String.split(text, "\n")
        numbered = Enum.zip([lines, 1..length(lines), [nil | lines]])

        Enum.reduce(numbered, acc, fn {line, number, previous}, {fails, unresolved} ->
          cond do
            exempt?(line, number, previous) ->
              {fails, unresolved}

            line =~ @silent_skip and not still_fails?(line) ->
              case handler(lines, number) do
                :still_fails -> {fails, unresolved}
                :closed -> {["#{path}:#{number}" | fails], unresolved}
                :unclosed -> {fails, ["#{path}:#{number}" | unresolved]}
                :single -> {["#{path}:#{number}" | fails], unresolved}
              end

            line =~ @handler_open ->
              case handler_echo(lines, number) do
                {:skip, echo_number} -> {["#{path}:#{echo_number}" | fails], unresolved}
                {:unclosed, echo_number} -> {fails, ["#{path}:#{echo_number}" | unresolved]}
                :none -> {fails, unresolved}
              end

            true ->
              {fails, unresolved}
          end
        end)
    end)
  end

  defp exempt?(line, number, previous) do
    ScannerSuppression.whole_line_comment?(line, number) or
      ScannerSuppression.inline_allowed?(line, previous, "rsr_content", "silent_skip")
  end

  # What follows a `|| echo … skip` line: `:single` when no brace group opens
  # on it, else whether the group still fails, closes clean, or never closes.
  defp handler(lines, number) do
    opening = Enum.at(lines, number - 1)

    if opening =~ ~r/\|\|\s*\{/ and not (opening =~ @handler_close) do
      rest = Enum.drop(lines, number)
      closing = Enum.find_index(rest, &(&1 =~ @handler_close))
      body = if closing, do: Enum.take(rest, closing + 1), else: rest

      cond do
        is_nil(closing) -> :unclosed
        Enum.any?(body, &still_fails?/1) -> :still_fails
        true -> :closed
      end
    else
      :single
    end
  end

  # The echo inside a handler opened as `|| {` on its own line, unless the
  # handler still fails. The echo's own line carries any exemption directive.
  defp handler_echo(lines, number) do
    rest = Enum.drop(lines, number)
    closing = Enum.find_index(rest, &(&1 =~ @handler_close))
    body = if closing, do: Enum.take(rest, closing + 1), else: rest

    echo =
      body
      |> Enum.with_index(number + 1)
      |> Enum.find(fn {line, echo_number} ->
        line =~ @echo_skip and not exempt?(line, echo_number, Enum.at(lines, echo_number - 2))
      end)

    cond do
      is_nil(echo) -> :none
      is_nil(closing) -> {:unclosed, elem(echo, 1)}
      Enum.any?(body, &still_fails?/1) -> :none
      true -> {:skip, elem(echo, 1)}
    end
  end

  defp line_hits(texts, type, hit?, code_only? \\ false) do
    for {path, text} <- texts,
        is_binary(text),
        lines = String.split(text, "\n"),
        {line, number, previous} <- Enum.zip([lines, 1..length(lines), [nil | lines]]),
        hit?.(line),
        not (code_only? and ScannerSuppression.whole_line_comment?(line, number)),
        not ScannerSuppression.inline_allowed?(line, previous, "rsr_content", type),
        do: "#{path}:#{number}"
  end

  # --- 8.1.2 -------------------------------------------------------------------

  defp deps_locked(files, texts) do
    files = Enum.reject(files, &test_file?/1)
    present = MapSet.new(files)
    manifests = Enum.filter(files, &is_map_key(@lockfiles, Path.basename(&1)))

    unlocked =
      for path <- manifests,
          declares_deps?(Path.basename(path), Map.get(texts, path)),
          not locked?(path, present, texts),
          do: path

    unhandled = Enum.filter(files, &(Path.basename(&1) in @unhandled_manifests))

    if unlocked == [] and unhandled != [],
      do: {:unverified, Enum.map(Enum.sort(unhandled), &("not handled: " <> &1))},
      else: conclude(:fail, unlocked, Map.take(texts, manifests))
  end

  # An ancestor lockfile counts only for a workspace that actually
  # shares it; an unrelated parent project's lock conceals nothing.
  defp locked?(manifest, present, texts) do
    names = Map.fetch!(@lockfiles, Path.basename(manifest))
    dir = Path.dirname(manifest)

    Enum.any?(names, &MapSet.member?(present, join(dir, &1))) or
      Enum.any?(ancestors(dir) -- [dir], fn anc ->
        Enum.any?(names, &MapSet.member?(present, join(anc, &1))) and
          workspace?(Path.basename(manifest), texts[join(anc, Path.basename(manifest))])
      end)
  end

  defp workspace?("Cargo.toml", text) when is_binary(text),
    do: Regex.match?(~r/^\[workspace\]/m, text)

  defp workspace?("package.json", text) when is_binary(text),
    do: String.contains?(text, "\"workspaces\"")

  defp workspace?("mix.exs", text) when is_binary(text),
    do: String.contains?(text, "apps_path")

  defp workspace?(_, _), do: false

  defp ancestors("."), do: ["."]
  defp ancestors(dir), do: [dir | ancestors(Path.dirname(dir))]

  defp join(".", name), do: name
  defp join(dir, name), do: Path.join(dir, name)

  # An unreadable manifest is dealt with by `conclude/3`.
  defp declares_deps?("package.json", text) when is_binary(text) do
    case Jason.decode(text) do
      {:ok, %{} = json} ->
        Enum.any?(
          ~w(dependencies devDependencies optionalDependencies peerDependencies),
          &(is_map(json[&1]) and json[&1] != %{})
        )

      _ ->
        true
    end
  end

  defp declares_deps?("Cargo.toml", text) when is_binary(text),
    do: toml_deps?(text, ~w(dependencies dev-dependencies build-dependencies))

  defp declares_deps?("gleam.toml", text) when is_binary(text),
    do: toml_deps?(text, ~w(dependencies dev-dependencies))

  # A dependency table declares dependencies only when it holds an entry: an
  # empty `[dependencies]` has no versions to pin. A sub-table such as
  # `[dependencies.serde]` is itself an entry, as is one under a target or the
  # workspace. Comments and blank lines are not entries.
  defp toml_deps?(text, tables) do
    {_in_table, found} =
      text
      |> String.split("\n")
      |> Enum.reduce({false, false}, fn line, {in_table, found} ->
        trimmed = String.trim(line)
        header = toml_header(trimmed)

        cond do
          found ->
            {in_table, true}

          not is_nil(header) ->
            {header in tables or List.last(String.split(header, ".")) in tables,
             dep_subtable?(header, tables)}

          in_table and trimmed != "" and not String.starts_with?(trimmed, "#") ->
            {in_table, true}

          true ->
            {in_table, false}
        end
      end)

    found
  end

  defp toml_header("[" <> rest) do
    case String.split(rest, "]", parts: 2) do
      [name, _] -> name |> String.trim() |> String.trim_leading("[") |> String.trim()
      _ -> nil
    end
  end

  defp toml_header(_line), do: nil

  defp dep_subtable?(header, tables) do
    segments = String.split(header, ".")

    hd(segments) in ["workspace", "target" | tables] and
      segments |> Enum.drop(-1) |> Enum.any?(&(&1 in tables))
  end

  defp declares_deps?("mix.exs", text) when is_binary(text), do: text =~ ~r/\{\s*:\w+\s*,/
  defp declares_deps?(_, _), do: false
end
