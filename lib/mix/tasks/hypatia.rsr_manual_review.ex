# SPDX-License-Identifier: MPL-2.0
defmodule Mix.Tasks.Hypatia.RsrManualReview do
  use Mix.Task
  alias Hypatia.RsrManualAssessment

  @shortdoc "Verify a revision-bound human assessment against independently supplied context"
  @moduledoc """
  mix hypatia.rsr_manual_review RECEIPT SIGNATURE --repository SLUG --source-commit SHA
    --criteria-sha256 HASH --policy-sha256 HASH --evidence-sha256 HASH
    --reviewer ID --public-key HEX

  Supply the raw detached signature file and the authorized Ed25519 public key.
  Obtain the key and reviewer from an independent authority, and hash the actual
  catalogue, policy and evidence files. A successful command reports a verified
  pass for this preview only. A signed failure and invalid evidence both fail
  the command with distinct messages. The scorecard does not consume this output.
  """
  @options [
    repository: :string,
    source_commit: :string,
    criteria_sha256: :string,
    policy_sha256: :string,
    evidence_sha256: :string,
    reviewer: :string,
    public_key: :string
  ]

  @impl true
  def run(args) do
    {opts, paths} = OptionParser.parse!(args, strict: @options)

    unless length(opts) == length(@options) and
             Enum.sort(Keyword.keys(opts)) == Enum.sort(Keyword.keys(@options)) and
             length(paths) == 2 do
      Mix.raise("Supply a receipt, a detached signature and every required verification option")
    end

    [receipt, signature] = paths

    expected =
      Map.new(opts, fn {key, value} ->
        {key |> Atom.to_string() |> String.replace("_", "-"), value}
      end)

    with {:ok, key} <- Base.decode16(opts[:public_key], case: :mixed),
         {:ok, bytes} <- read(receipt, RsrManualAssessment.max_size()),
         {:ok, sig} <- read(signature, 64),
         {:ok, verdict} <- RsrManualAssessment.verify(bytes, sig, key, expected) do
      case verdict do
        "pass" -> Mix.shell().info("Verified human assessment for 7.1.1: pass (preview)")
        "fail" -> Mix.raise("Verified human assessment for 7.1.1: fail (preview)")
      end
    else
      :error -> Mix.raise("Invalid public key encoding")
      {:error, reason} -> Mix.raise("Invalid assessment: #{inspect(reason)}")
    end
  end

  defp read(path, limit) do
    case File.open(path, [:read, :binary], &IO.binread(&1, limit + 1)) do
      {:ok, data} when is_binary(data) and byte_size(data) <= limit -> {:ok, data}
      {:error, reason} -> {:error, reason}
      _ -> {:error, "empty, oversized or unreadable input"}
    end
  end
end
