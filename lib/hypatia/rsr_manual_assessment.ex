# SPDX-License-Identifier: MPL-2.0
defmodule Hypatia.RsrManualAssessment do
  @moduledoc """
  Preview verifier for a human licence assessment. The caller supplies the review
  authority and the revision, policy, catalogue and evidence digests independently.
  Verification does not change the RSR score or establish the reviewer's authority.
  """
  alias Hypatia.Deed

  @domain "hyperpolymath:rsr-manual-assessment:v1\0"
  @max_size 32_768
  @context ~w(repository source-commit criteria-sha256 policy-sha256 evidence-sha256 reviewer)
  @fields @context ++ ~w(criterion-id verdict reason issued-at expires-at)

  def max_size, do: @max_size

  def verify(receipt, signature, public_key, expected, now \\ DateTime.utc_now())

  def verify(receipt, signature, public_key, expected, %DateTime{} = now)
      when is_binary(receipt) and byte_size(receipt) <= @max_size and
             is_binary(signature) and byte_size(signature) == 64 and
             is_binary(public_key) and byte_size(public_key) == 32 and is_map(expected) do
    with true <-
           :crypto.verify(:eddsa, :none, @domain <> receipt, signature, [public_key, :ed25519]),
         {:ok, {"praxis-deed", items}} <- Deed.parse(receipt),
         {[{:clause, "assessment", contents}], meta} <-
           Enum.split_with(items, &match?({:clause, _, _}, &1)),
         {:ok, %{"schema-version" => "1.0.0", "canonical-name" => "rsr-manual-assessment"}} <-
           strings(meta, ~w(schema-version canonical-name)),
         {:ok, fields} <- strings(contents, @fields),
         :ok <- validate(fields, expected, now) do
      {:ok, fields["verdict"]}
    else
      {:error, _} = err -> err
      false -> {:error, "invalid signature"}
      _ -> {:error, "invalid assessment profile"}
    end
  end

  def verify(_, _, _, _, _), do: {:error, "invalid input size or type"}

  defp strings(items, names) do
    pairs = for {:field, name, {:string, value}} <- items, do: {name, value}
    fields = Map.new(pairs)

    if length(items) == length(names) and Enum.sort(Map.keys(fields)) == Enum.sort(names),
      do: {:ok, fields},
      else: {:error, "missing, repeated or unsupported field"}
  end

  defp validate(f, expected, now) do
    cond do
      !Enum.all?(@context, &(Map.fetch!(f, &1) == Map.get(expected, &1))) ->
        {:error, "assessment does not match the supplied context"}

      f["criterion-id"] != "7.1.1" or f["verdict"] not in ["pass", "fail"] ->
        {:error, "unsupported criterion or verdict"}

      !Regex.match?(~r/\A[a-z0-9][a-z0-9-]*\/[a-z0-9._-]+\z/, f["repository"]) or
        !Regex.match?(~r/\A[0-9a-f]{40}\z/, f["source-commit"]) or
          f["source-commit"] == String.duplicate("0", 40) ->
        {:error, "invalid repository or source commit"}

      !Enum.all?(
        ~w(criteria-sha256 policy-sha256 evidence-sha256),
        &Regex.match?(~r/\A[0-9a-f]{64}\z/, f[&1])
      ) ->
        {:error, "invalid SHA-256 digest"}

      Enum.any?(~w(reason reviewer), &(String.trim(f[&1]) == "")) ->
        {:error, "empty reviewer or reason"}

      true ->
        validity(f["issued-at"], f["expires-at"], now)
    end
  end

  defp validity(first, last, now) do
    with true <- String.ends_with?(first, "Z") and String.ends_with?(last, "Z"),
         {:ok, issued, 0} <- DateTime.from_iso8601(first),
         {:ok, expires, 0} <- DateTime.from_iso8601(last),
         true <-
           DateTime.compare(issued, now) in [:lt, :eq] and DateTime.compare(now, expires) == :lt do
      :ok
    else
      _ -> {:error, "invalid or inactive assessment interval"}
    end
  end
end
