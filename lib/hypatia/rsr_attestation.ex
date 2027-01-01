# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.RsrAttestation do
  @moduledoc """
  Owner attestations for RSR criteria that no detector can decide.

  Some criteria are judgements: `detect = "manual"` in the catalogue, or the
  flag-only licence classification `7.1.1` (RSR-SPEC-v2 Appendix A: detection
  only, never automated into an edit). For those, and only those, an
  attestation deed can supply the verdict the oracle could not reach:

      (praxis-deed :schema-version "1.0.0" :canonical-name "rsr-attestations"
        (attestation
          :criterion-id "7.1.1" :verdict "pass"
          :repository "owner/repo" :reviewer "login"
          :criterion-sha256 "<64 hex>" :evidence-sha256 "<64 hex>"
          :reason "What was reviewed and why it holds."
          :issued-at "2026-12-31T00:00:00Z" :expires-at "2027-06-30T00:00:00Z"))

  An attestation counts only when ALL of these hold; otherwise it is ignored
  and the reason is reported, and the criterion stays `:unverified`:

    * the caller supplies the `:repository` and `:reviewer` independently
      (the authority, for example a gate that checked who committed the deed);
      an attestation naming anyone else is ignored. With no authority supplied,
      nothing counts, and attestations are only reported;
    * the criterion is attestable (`manual` or flag-only), applicable, and its
      detector returned `:unverified`. A detector, once it exists, always wins,
      so an attestation retires itself when automation arrives;
    * `:criterion-sha256` matches the criterion's own catalogue record, and
      `:evidence-sha256` matches the evidence files in the scored tree now
      (`evidence_digest/2`), so a changed criterion or changed evidence lapses
      the attestation. The evidence is every supported location for the
      criterion's document (`evidence_paths/1`), not only the catalogue
      `template_ref`: a DCO policy at `.github/CONTRIBUTING.md` is bound just
      as one at `CONTRIBUTING.md` is;
    * the interval is active and at most #{366} days long, and the criterion
      is attested at most once in the deed.

  An attestation is recorded on the result as `basis: :attested`. It is never
  folded silently into a detected verdict.
  """

  alias Hypatia.Deed
  alias Hypatia.Rules.RsrCriteria.Criterion

  @max_size 65_536
  @max_days 366
  @fields ~w(criterion-id verdict repository reviewer criterion-sha256 evidence-sha256
             reason issued-at expires-at)

  # Flag-only criteria: decided by a person, never by a rule. Their evidence is
  # named here because their catalogue template_ref is a single file.
  @flag_only %{"7.1.1" => ["LICENSE", "LICENSES"]}

  # Supported alternative locations for a criterion's evidence, beyond the
  # catalogue template_ref: the places RsrConformance's detectors already
  # accept for the same document. 2.1.5 accepts .github/CONTRIBUTING.md, so
  # 7.2.1's DCO policy may live there too; binding only the template_ref
  # would hash an absent root file while the real policy changed underneath
  # a still-accepted attestation. Every location is bound, present or
  # absent, so adding, removing or editing any of them lapses it.
  @evidence_alternatives %{
    "1.2.2" => ["ci/.pre-commit-config.yaml"],
    "2.1.9" => [".github/FUNDING.yml"],
    "7.2.1" => [".github/CONTRIBUTING.md"],
    "8.1.1" => ["CHANGELOG.adoc"],
    "10.1.1" => ["docs/GOVERNANCE.adoc", ".github/GOVERNANCE.md", "0-canon/GOVERNANCE.adoc"],
    "10.1.2" => ["docs/MAINTAINERS.adoc", "3-practice/MAINTAINERS.adoc"],
    "10.1.3" => ["docs/AFFIRMATION.adoc"],
    "11.1.1" => ["docs/AUDIT.adoc"]
  }

  def max_size, do: @max_size

  @doc "True when the criterion may be decided by attestation."
  def attestable?(%Criterion{id: id, detect: detect}),
    do: Map.has_key?(@flag_only, id) or detect == "manual"

  @doc """
  The repository paths whose content an attestation for this criterion is
  bound to: the flag-only table, else the catalogue `template_ref`, plus
  every supported alternative location for the same document. `[]` when the
  criterion names no evidence (`template_ref = "-"`), and then it cannot be
  attested; alternatives only extend named evidence, never create it.
  """
  def evidence_paths(%Criterion{id: id, template_ref: ref}) do
    base =
      case Map.fetch(@flag_only, id) do
        {:ok, paths} -> paths
        :error -> template_paths(ref)
      end

    case base do
      [] -> []
      _ -> Enum.uniq(base ++ Map.get(@evidence_alternatives, id, []))
    end
  end

  # template_ref names one path, or several separated by "|" or ","
  # (2.1.10: ".gitignore, .gitattributes"); "-" names none.
  defp template_paths(ref) when ref in [nil, ""], do: []

  defp template_paths(ref) do
    ref
    |> String.split(["|", ","], trim: true)
    |> Enum.map(&String.trim/1)
    |> Enum.reject(&(&1 in ["", "-"]))
  end

  @doc """
  SHA-256 over the criterion's catalogue record: id, name, desc, tier, gate,
  detect and template_ref, NUL-separated. Lower-case hex.
  """
  def criterion_digest(%Criterion{} = c) do
    [c.id, c.name, c.desc, c.tier, c.gate, c.detect, c.template_ref]
    |> Enum.map_join("\0", &to_string/1)
    |> sha256()
  end

  @doc """
  SHA-256 over the evidence files for the criterion in `repo`: one line per
  regular file under each evidence path, sorted, `"<relative path>\\0<sha256 of
  its bytes>\\n"`, and `"<path>\\0absent\\n"` for a path that does not exist.
  Symlinks are not followed. Lower-case hex.
  """
  def evidence_digest(%Criterion{} = c, repo) do
    c
    |> evidence_paths()
    |> Enum.flat_map(&evidence_lines(repo, &1))
    |> Enum.sort()
    |> Enum.join()
    |> sha256()
  end

  defp evidence_lines(repo, rel) do
    rel = String.trim_trailing(rel, "/")
    path = Path.join(repo, rel)

    case File.lstat(path) do
      {:ok, %File.Stat{type: :regular}} ->
        [rel <> "\0" <> sha256(File.read!(path)) <> "\n"]

      {:ok, %File.Stat{type: :directory}} ->
        path
        |> File.ls!()
        |> Enum.flat_map(&evidence_lines(repo, Path.join(rel, &1)))

      {:ok, _other} ->
        [rel <> "\0unsupported\n"]

      {:error, _} ->
        [rel <> "\0absent\n"]
    end
  end

  @doc """
  Read an attestation deed. Returns `{:ok, [attestation]}` where each is a map
  of the nine string fields, or `{:error, reason}` when the file is unreadable,
  oversized, not the `rsr-attestations` profile, or any attestation is
  malformed. One malformed attestation rejects the file: a deed that says more
  than it can prove is not read in part.
  """
  def load(path) do
    with {:ok, bytes} <- read(path),
         {:ok, {"praxis-deed", items}} <- Deed.parse(bytes),
         {clauses, meta} <- Enum.split_with(items, &match?({:clause, _, _}, &1)),
         :ok <- profile(meta),
         {:ok, list} <- attestations(clauses) do
      {:ok, list}
    else
      {:ok, {other, _}} -> {:error, "not a praxis-deed: #{other}"}
      {:error, _} = err -> err
    end
  end

  defp read(path) do
    case File.open(path, [:read, :binary], &IO.binread(&1, @max_size + 1)) do
      {:ok, data} when is_binary(data) and byte_size(data) <= @max_size -> {:ok, data}
      {:ok, _} -> {:error, "empty or oversized attestation deed"}
      {:error, reason} -> {:error, "cannot read attestation deed: #{inspect(reason)}"}
    end
  end

  defp profile(meta) do
    pairs = for {:field, k, {:string, v}} <- meta, do: {k, v}

    if length(pairs) == length(meta) and
         Enum.sort(pairs) ==
           Enum.sort([{"schema-version", "1.0.0"}, {"canonical-name", "rsr-attestations"}]),
       do: :ok,
       else: {:error, "not the rsr-attestations profile (schema 1.0.0)"}
  end

  defp attestations(clauses) do
    clauses
    |> Enum.reduce_while({:ok, []}, fn
      {:clause, "attestation", contents}, {:ok, acc} ->
        case fields(contents) do
          {:ok, f} -> {:cont, {:ok, [f | acc]}}
          {:error, _} = err -> {:halt, err}
        end

      {:clause, other, _}, _ ->
        {:halt, {:error, "unexpected clause (#{other})"}}
    end)
    |> case do
      {:ok, list} -> {:ok, Enum.reverse(list)}
      err -> err
    end
  end

  defp fields(contents) do
    pairs = for {:field, k, {:string, v}} <- contents, do: {k, v}
    map = Map.new(pairs)

    cond do
      length(pairs) != length(contents) or map_size(map) != length(pairs) or
          Enum.sort(Map.keys(map)) != Enum.sort(@fields) ->
        {:error, "an attestation has a missing, repeated or unsupported field"}

      map["verdict"] not in ["pass", "fail"] ->
        {:error, "an attestation verdict is not pass or fail"}

      !Enum.all?(
        ~w(criterion-sha256 evidence-sha256),
        &Regex.match?(~r/\A[0-9a-f]{64}\z/, map[&1])
      ) ->
        {:error, "an attestation digest is not lower-case SHA-256 hex"}

      Enum.any?(~w(reason reviewer repository), &(String.trim(map[&1]) == "")) ->
        {:error, "an attestation has an empty reason, reviewer or repository"}

      true ->
        {:ok, map}
    end
  end

  @doc """
  Decide which attestations count. `attestations` from `load/1`; `criteria`
  the catalogue's; `detected` maps criterion id to the verdict the detectors
  reached (`:na` when not applicable); `authority` is `%{repository: _,
  reviewer: _}` or `nil`. Returns `{accepted, ignored}`: `accepted` maps
  criterion id to `:pass` or `:fail`; `ignored` is a list of `{id, reason}`.
  """
  def decide(attestations, criteria, detected, repo, authority, now \\ DateTime.utc_now()) do
    by_id = Map.new(criteria, &{&1.id, &1})
    counts = Enum.frequencies_by(attestations, & &1["criterion-id"])

    Enum.reduce(attestations, {%{}, []}, fn a, {ok, ignored} ->
      id = a["criterion-id"]

      case check(a, Map.get(by_id, id), Map.get(detected, id), counts[id], repo, authority, now) do
        :ok -> {Map.put(ok, id, String.to_existing_atom(a["verdict"])), ignored}
        {:ignore, why} -> {ok, ignored ++ [{id, why}]}
      end
    end)
  end

  defp check(a, c, verdict, count, repo, authority, now) do
    cond do
      c == nil -> {:ignore, "no such criterion in the catalogue"}
      count > 1 -> {:ignore, "attested more than once"}
      !attestable?(c) -> {:ignore, "not attestable (it has a detector, or is not manual)"}
      verdict == :na -> {:ignore, "not applicable to this repository"}
      verdict != :unverified -> {:ignore, "a detector decided it (#{verdict}); the detector wins"}
      evidence_paths(c) == [] -> {:ignore, "the criterion names no evidence to bind to"}
      authority == nil -> {:ignore, "no attestation authority supplied (reported only)"}
      a["repository"] != authority[:repository] -> {:ignore, "attests another repository"}
      a["reviewer"] != authority[:reviewer] -> {:ignore, "reviewer is not the supplied authority"}
      a["criterion-sha256"] != criterion_digest(c) -> {:ignore, "the criterion has changed"}
      a["evidence-sha256"] != evidence_digest(c, repo) -> {:ignore, "the evidence has changed"}
      true -> interval(a["issued-at"], a["expires-at"], now)
    end
  end

  defp interval(first, last, now) do
    with true <- String.ends_with?(first, "Z") and String.ends_with?(last, "Z"),
         {:ok, issued, 0} <- DateTime.from_iso8601(first),
         {:ok, expires, 0} <- DateTime.from_iso8601(last),
         true <- DateTime.compare(issued, expires) == :lt,
         # An exact deadline, not DateTime.diff/3 in days: that truncates a
         # partial day, so 366 days and 23:59:59 would pass as 366.
         true <-
           DateTime.compare(expires, DateTime.add(issued, @max_days * 86_400, :second)) != :gt do
      cond do
        DateTime.compare(now, issued) == :lt -> {:ignore, "not yet valid"}
        DateTime.compare(now, expires) != :lt -> {:ignore, "expired"}
        true -> :ok
      end
    else
      _ ->
        {:ignore,
         "invalid interval (UTC Z times, issued before expiry, at most #{@max_days} days)"}
    end
  end

  defp sha256(bytes), do: :crypto.hash(:sha256, bytes) |> Base.encode16(case: :lower)
end
