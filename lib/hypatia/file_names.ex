# SPDX-License-Identifier: MPL-2.0

defmodule Hypatia.FileNames do
  @moduledoc """
  Directory listing that returns every entry, as its bytes on disk.

  `File.ls/1` and `Path.wildcard/2` drop a name that is not valid UTF-8, with
  only a logger warning, so a scanner built on them silently skips the file.
  Use these to list anything inside a scanned repository.
  """

  @doc "Like `File.ls/1`, but no name is dropped."
  @spec ls(Path.t()) :: {:ok, [binary()]} | {:error, File.posix()}
  def ls(dir) do
    case :file.list_dir_all(IO.chardata_to_string(dir)) do
      {:ok, names} -> {:ok, Enum.map(names, &to_bytes/1)}
      {:error, reason} -> {:error, reason}
    end
  end

  @doc "Like `File.ls!/1`, but no name is dropped."
  @spec ls!(Path.t()) :: [binary()]
  def ls!(dir) do
    case ls(dir) do
      {:ok, names} ->
        names

      {:error, reason} ->
        raise File.Error, reason: reason, action: "list directory", path: dir
    end
  end

  @doc """
  Sorted paths of the entries of `dir` that end with one of `suffixes`, hidden
  entries excluded: `Path.wildcard(dir <> "/*.{yml,yaml}")` without the drop.
  """
  @spec with_suffix(Path.t(), [String.t()]) :: [binary()]
  def with_suffix(dir, suffixes) do
    case ls(dir) do
      {:ok, names} ->
        names
        |> Enum.filter(&(String.ends_with?(&1, suffixes) and not String.starts_with?(&1, ".")))
        |> Enum.sort()
        |> Enum.map(&Path.join(dir, &1))

      {:error, _} ->
        []
    end
  end

  # A name the VM could decode arrives as a charlist, any other as a binary.
  # Under a latin1 native encoding each character of the list is one byte.
  defp to_bytes(name) when is_binary(name), do: name

  defp to_bytes(name) do
    case :file.native_name_encoding() do
      :latin1 -> :erlang.list_to_binary(name)
      :utf8 -> List.to_string(name)
    end
  end
end
