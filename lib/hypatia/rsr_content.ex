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
    * 4.1.4 no `http://` URL in code or configuration. Prose is the scanner's
      `content_patterns/http_in_docs`, which the caller passes in.
    * 4.1.5 no MD5 or SHA-1 use. Whether a use is "for security purposes" is a
      judgement, so a hit is `:unverified`, never `:fail`, until its line says
      why it is not one.
    * 6.1.5 no `|| echo … skip` in a just recipe or a workflow.
    * 7.1.3 every SPDX header names licences on the SPDX list, or ones whose text
      the repository ships in `LICENSES/`.
    * 8.1.2 every manifest that declares dependencies has a tracked lockfile
      beside or above it. A manifest of a kind not handled here is `:unverified`.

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

  @source_exts ~w(.sh .bash .rs .js .mjs .cjs .ex .exs .erl .zig .idr .agda .adb .ads
                  .ats .sats .dats .ml .mli .hs .jl .gleam .lean .affine .ncl .v .res .resi .ts)
  @config_exts ~w(.yml .yaml .toml .json .scm .deed .just .dhall .cfg .ini .conf)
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
  # loopback, and the hosts RFC 2606 and 6761 reserve.
  @http_url ~r/\bhttp:\/\/(?!localhost(?![\w.-])|127\.0\.0\.1|0\.0\.0\.0|www\.w3\.org\/|www\.apple\.com\/DTDs\/|www\.freedesktop\.org\/standards\/|json-schema\.org\/|(?:[\w-]+\.)*example(?:\.(?:com|org|net))?(?![\w.-])|[\w.-]+\.(?:test|invalid|localhost|local|internal)(?![\w.-]))[A-Za-z0-9-]+\.[A-Za-z0-9.-]*[A-Za-z]/

  @weak_hash ~r/(?<!command -v )\b(?:md5|sha1)sum\b|(?<!command -v )\bshasum(?:\s+(?!-a\s*(?:224|256|384|512)|or\b)["$.\/\w-]|\s*(?:[|)`]|$))|\bopenssl\s+(?:dgst\s+(?:-\S+\s+)*-)?(?:md5|sha1)\b|:erlang\.md5\b|:crypto\.hash(?:_init)?\(\s*:(?:md5|sha)\b|createHash\(\s*["'](?:md5|sha-?1)["']|digest\(\s*["']SHA-1["']|\b(?:Md5|Sha1)::|\bhash\.crypto\.(?:legacy\.)?(?:Md5|Sha1)\b|\bcrypto\.hash\.(?:Md5|Sha1)\b/i

  @silent_skip ~r/\|\|\s*(?:\{\s*)?(?:echo|printf)\b[^\n]*\bskip(?:s|ped|ping)?\b/i
  @still_fails ~r/\bexit\s+[1-9]|\bfalse\b/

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
          "4.1.4" => https_only(texts, http_docs),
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

  defp text_wanted?(path), do: source?(path) or config?(path) or prose?(path)

  defp source?(path),
    do: Path.extname(path) in @source_exts and not String.ends_with?(path, @generated)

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
          (path <> ".license") not in files,
          do: path

    case {missing, reuse_toml?(files)} do
      {[_ | _], true} -> {:unverified, ["REUSE.toml is not read" | Enum.sort(missing)]}
      _ -> conclude(:fail, missing, sources)
    end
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
      Hypatia.SPDX.licence_id?(id) or MapSet.member?(shipped, id)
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

  defp https_only(_texts, :unavailable), do: {:unverified, ["the prose scan did not complete"]}

  defp https_only(texts, http_docs) do
    scanned = only(texts, &((source?(&1) or config?(&1)) and not test_file?(&1)))
    conclude(:fail, http_docs ++ line_hits(scanned, "http_url", &(&1 =~ @http_url)), scanned)
  end

  defp no_weak_hash(texts) do
    scanned = only(texts, &((source?(&1) or recipe?(&1)) and not test_file?(&1)))
    conclude(:unverified, line_hits(scanned, "weak_hash", &(&1 =~ @weak_hash), true), scanned)
  end

  defp no_silent_skip(texts) do
    scanned = only(texts, &recipe?/1)
    skips? = &(&1 =~ @silent_skip and not (&1 =~ @still_fails))
    conclude(:fail, line_hits(scanned, "silent_skip", skips?, true), scanned)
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
          not locked?(path, present),
          do: path

    unhandled = Enum.filter(files, &(Path.basename(&1) in @unhandled_manifests))

    if unlocked == [] and unhandled != [],
      do: {:unverified, Enum.map(Enum.sort(unhandled), &("not handled: " <> &1))},
      else: conclude(:fail, unlocked, Map.take(texts, manifests))
  end

  defp locked?(manifest, present) do
    names = Map.fetch!(@lockfiles, Path.basename(manifest))

    manifest
    |> Path.dirname()
    |> ancestors()
    |> Enum.any?(fn dir -> Enum.any?(names, &MapSet.member?(present, join(dir, &1))) end)
  end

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
    do: text =~ ~r/^\s*\[(?:.+\.)?(?:dev-|build-)?dependencies(?:\..+)?\]/m

  defp declares_deps?("gleam.toml", text) when is_binary(text),
    do: text =~ ~r/^\s*\[(?:dev-)?dependencies\]/m

  defp declares_deps?("mix.exs", text) when is_binary(text), do: text =~ ~r/\{\s*:\w+\s*,/
  defp declares_deps?(_, _), do: false
end
