# SPDX-License-Identifier: MPL-2.0

defmodule Hypatia.PathEscape do
  @moduledoc """
  Writes file names that are arbitrary bytes into UTF-8 output.

  A file name on Linux is a byte string. Rules read files by those bytes, so
  findings keep them raw and only the output boundary encodes them.

    * `path/1` (json, text, github): a name is unchanged unless it is not
      valid UTF-8 or already contains `\\xHH`. Otherwise each byte that is
      not UTF-8 becomes `\\xHH` and each backslash is doubled.
    * `uri/1` (SARIF): the same names, percent-encoded as URIs require:
      `%HH` for a bad byte and for every ASCII character other than `/`
      and the RFC 3986 unreserved ones, so `#`, `?` and `%` stay part of
      the path. Other characters that are valid UTF-8 are kept.

  Encoding the names that merely look encoded is what makes both functions
  injective: two different names never render the same. The proof is
  `src/Hypatia/ABI/PathEscape.idr`.
  """

  @backslash_escape ~r/\\x[0-9A-F]{2}/
  @percent_escape ~r/%[0-9A-F]{2}/
  @path_keys [:file, :files, :path, "file", "files", "path"]

  @doc "Encode a file name for json, text and github output."
  @spec path(binary()) :: String.t()
  def path(name) when is_binary(name) do
    if String.valid?(name) and not Regex.match?(@backslash_escape, name),
      do: name,
      else: backslash(name)
  end

  @doc "Encode a file name for a SARIF `artifactLocation.uri`."
  @spec uri(binary()) :: String.t()
  def uri(name) when is_binary(name) do
    if String.valid?(name) and not Regex.match?(@percent_escape, name),
      do: name,
      else: encode(name, &percent_char/1, &("%" <> hex(&1)), [])
  end

  @doc """
  Make free text (a reason, an error message) valid UTF-8. Valid text is
  returned unchanged, whatever backslashes it holds.
  """
  @spec text(binary()) :: String.t()
  def text(value) when is_binary(value) do
    if String.valid?(value), do: value, else: backslash(value)
  end

  @doc """
  Encode every string in a finding. A finding whose `:file` changed is marked
  `file_escaped: true`.
  """
  @spec finding(map()) :: map()
  def finding(finding) when is_map(finding) do
    encoded = value(finding)

    if Map.get(encoded, :file) == Map.get(finding, :file),
      do: encoded,
      else: Map.put(encoded, :file_escaped, true)
  end

  defp value(%_{} = struct), do: struct

  defp value(map) when is_map(map) do
    Map.new(map, fn
      {key, v} when key in @path_keys and is_binary(v) -> {key, path(v)}
      {key, v} -> {value(key), value(v)}
    end)
  end

  defp value(list) when is_list(list), do: Enum.map(list, &value/1)
  defp value(string) when is_binary(string), do: text(string)
  defp value(other), do: other

  defp backslash(name), do: encode(name, &backslash_char/1, &("\\x" <> hex(&1)), [])

  defp backslash_char(?\\), do: "\\\\"
  defp backslash_char(char), do: <<char::utf8>>

  # A backslash is encoded too, or SARIF's `\` to `/` normalisation would merge
  # an encoded name with one that has a directory separator there.
  defp percent_char(char) when char > 0x7F or char == ?/, do: <<char::utf8>>

  defp percent_char(char),
    do: if(URI.char_unreserved?(char), do: <<char>>, else: "%" <> hex(char))

  defp encode(<<>>, _char, _byte, acc), do: acc |> Enum.reverse() |> IO.iodata_to_binary()

  defp encode(<<c::utf8, rest::binary>>, char, byte, acc),
    do: encode(rest, char, byte, [char.(c) | acc])

  defp encode(<<b, rest::binary>>, char, byte, acc),
    do: encode(rest, char, byte, [byte.(b) | acc])

  defp hex(byte), do: Base.encode16(<<byte>>)
end
