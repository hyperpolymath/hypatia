# SPDX-License-Identifier: MPL-2.0
defmodule Hypatia.StandardsPages do
  @moduledoc "Live evidence for the standards repository's three published records."
  @records ~w(security.txt humans.txt ai.txt)
  @origin "github.com/metadatastician/standards"
  @site "https://metadatastician.github.io/standards/.well-known/"

  def verify(repo, revision) when is_binary(revision) do
    with true <- Regex.match?(~r/\A[0-9a-f]{40}\z/, revision),
         {head, 0} <- git(repo, ["rev-parse", "HEAD"]),
         true <- String.trim(head) == revision,
         {"\n", 0} <- git(repo, ["rev-parse", "--show-prefix"]),
         {origin, 0} <-
           git(repo, ["config", "--local", "--no-includes", "--get-all", "remote.origin.url"]),
         true <-
           String.trim_trailing(String.trim(origin), ".git") in [
             "https://" <> @origin,
             "git@github.com:metadatastician/standards",
             "ssh://git@" <> @origin
           ] do
      results = Enum.map(@records, &check_record(repo, revision, &1))

      cond do
        :fail in results -> :fail
        :unverified in results -> :unverified
        true -> :pass
      end
    else
      _ -> :unverified
    end
  rescue
    ErlangError -> :unverified
  end

  def verify(_, _), do: :unverified

  defp git(repo, args), do: System.cmd("git", args, cd: repo, stderr_to_stdout: true)

  defp check_record(repo, revision, name) do
    path = "www/.well-known/" <> name

    with {"100644 blob " <> _, 0} <- git(repo, ["ls-tree", revision, "--", path]),
         {expected, 0} when byte_size(expected) > 0 <-
           git(repo, ["show", revision <> ":" <> path]),
         {response, 0} <-
           System.cmd("curl", [
             "--disable",
             "--silent",
             "--proto",
             "=https",
             "--max-time",
             "20",
             "--max-filesize",
             "1048576",
             "--write-out",
             "\n%{http_code}",
             @site <> name
           ]) do
      compare_record(expected, response)
    else
      _ -> :unverified
    end
  end

  @doc false
  def compare_record(expected, response) do
    case :binary.split(response, "\n", [:global]) |> List.last() do
      "200" -> if response == expected <> "\n200", do: :pass, else: :fail
      code when code in ["404", "410"] -> :fail
      _ -> :unverified
    end
  end
end
