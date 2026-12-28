# SPDX-License-Identifier: MPL-2.0

defmodule Hypatia.Walk do
  @moduledoc """
  Directory listing for scanned repositories that loses no file.

  A file name is bytes, and need not be UTF-8. With UTF-8 name encoding (any
  UTF-8 locale, and the escript's `+fnu`) `File.ls/1` and `Path.wildcard/2`
  leave such a name out and only log a warning, so a rule reports nothing
  about the file. `ls/1` and `wildcard/2` return it, as a binary holding the
  bytes on disk, which every `File` function accepts.

  Such a name must not reach output as it is: `printable/1` is the one step
  that makes findings safe to encode.
  """

  @doc "`File.ls/1`, including names that are not valid UTF-8."
  @spec ls(Path.t()) :: {:ok, [binary()]} | {:error, File.posix()}
  def ls(dir) do
    with {:ok, names} <- :file.list_dir_all(IO.chardata_to_string(dir)) do
      {:ok, Enum.map(names, &to_bytes/1)}
    end
  end

  @doc "`File.ls!/1`, including names that are not valid UTF-8."
  @spec ls!(Path.t()) :: [binary()]
  def ls!(dir) do
    case ls(dir) do
      {:ok, names} -> names
      {:error, reason} -> raise File.Error, reason: reason, action: "list directory", path: dir
    end
  end

  # `list_dir_all` gives a charlist for a name it could decode and the raw
  # binary for one it could not.
  defp to_bytes(name) when is_binary(name), do: name

  defp to_bytes(name),
    do: :unicode.characters_to_binary(name, :unicode, :file.native_name_encoding())

  @doc """
  `Path.wildcard/2` for the syntax the rules use: `*`, `?`, `{a,b}`, `**` and
  `match_dot:`. Results are sorted.
  """
  @spec wildcard(binary(), keyword()) :: [binary()]
  def wildcard(pattern, opts \\ []) do
    {literal, globs} = pattern |> Path.split() |> Enum.split_while(&(not glob?(&1)))
    base = if literal == [], do: nil, else: Path.join(literal)

    case globs do
      [] ->
        if File.exists?(pattern), do: [pattern], else: []

      _ ->
        base
        |> expand(globs, Keyword.get(opts, :match_dot, false))
        |> Enum.uniq()
        |> Enum.sort()
    end
  end

  defp glob?(segment), do: String.contains?(segment, ["*", "?", "{"])

  defp expand(path, [], _dot?), do: [path]

  defp expand(dir, ["**" | rest] = globs, dot?) do
    below =
      for name <- entries(dir),
          dot? or not hidden?(name),
          child = join(dir, name),
          File.dir?(child),
          match <- expand(child, globs, dot?),
          do: match

    expand(dir, rest, dot?) ++ below
  end

  defp expand(dir, [segment | rest], dot?) do
    if glob?(segment) do
      regex = segment_regex(segment)

      for name <- entries(dir),
          dot? or hidden?(segment) or not hidden?(name),
          Regex.match?(regex, name),
          match <- expand(join(dir, name), rest, dot?),
          do: match
    else
      child = join(dir, segment)
      if File.exists?(child), do: expand(child, rest, dot?), else: []
    end
  end

  defp entries(dir) do
    case ls(dir || ".") do
      {:ok, names} -> names
      {:error, _} -> []
    end
  end

  defp join(nil, name), do: name
  defp join(dir, name), do: Path.join(dir, name)

  defp hidden?(name), do: String.starts_with?(name, ".")

  # No `u` flag: the match is over bytes, so a name that is not UTF-8 matches.
  defp segment_regex(segment) do
    source =
      segment
      |> Regex.escape()
      |> String.replace("\\*", ".*")
      |> String.replace("\\?", ".")
      |> String.replace(~r/\\\{(.*?)\\\}/, fn group ->
        "(?:" <> (group |> String.slice(2..-3//1) |> String.replace(",", "|")) <> ")"
      end)

    Regex.compile!("\\A" <> source <> "\\z", "s")
  end

  @doc """
  `term` with every binary that is not valid UTF-8 made printable: each byte
  outside ASCII becomes `%XX`, the form SARIF uses in a URI. Valid strings are
  returned unchanged.
  """
  @spec printable(term()) :: term()
  def printable(term) when is_binary(term) do
    if String.valid?(term) do
      term
    else
      for <<byte <- term>>, into: "" do
        if byte < 128, do: <<byte>>, else: "%" <> Base.encode16(<<byte>>)
      end
    end
  end

  def printable(term) when is_list(term), do: Enum.map(term, &printable/1)
  def printable(%_{} = struct), do: struct

  def printable(term) when is_map(term),
    do: Map.new(term, fn {key, value} -> {printable(key), printable(value)} end)

  def printable(term) when is_tuple(term),
    do: term |> Tuple.to_list() |> printable() |> List.to_tuple()

  def printable(term), do: term
end
