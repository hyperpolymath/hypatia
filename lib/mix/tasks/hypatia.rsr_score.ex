# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Mix.Tasks.Hypatia.RsrScore do
  @shortdoc "Score a repository against the RSR v2.0 criteria (the rsr-conformance oracle)"
  @moduledoc """
  Runs the RSR v2.0 conformance oracle (`Hypatia.Rules.RsrConformance`) against a
  repository tree and reports its capability-gated score, tier, and — crucially —
  its automatable coverage and provisional flag.

      mix hypatia.rsr_score REPO_PATH [--ssot PATH] [--write [--source-commit SHA]] [--fail-under TIER]

  Options:

    * `--ssot PATH`   the RSR v2.0 criteria SSOT (default:
      `0-canon/rsr/rsr-criteria-v2.a2ml` under `--standards` (post-reorg home; the pre-reorg path was moved in the September 2026 reorg),
      else the bundled test fixture)
    * `--standards P` root of a checked-out `hyperpolymath/standards` (for the SSOT)
    * `--write`       write `REPO/.machine_readable/scorecards/rsr-scorecard_praxis.deed`,
      the RSR scorecard deed (standards `clauses/rsr-scorecard.abnf` v0.2.0; owner
      ruling 2026-11-14), stamped with `:assessor` and `:assessed-at` (UTC). It
      replaced `rsr.scorecard.a2ml`: A2ML is retired, so the oracle no longer
      writes one, and leaves any already in the repo alone (its
      removal is the repo's own migration PR)
    * `--source-commit SHA` record the scored commit (40 lowercase hex) in the
      written scorecard or bind an OpenSSF lookup to the actual checkout
    * `--openssf-repository OWNER/REPO` fetch the public OpenSSF aggregate over
      HTTPS for 4.2.1 and 4.2.2. Supply `--source-commit` as well. The remote,
      clean checkout and published revision must match. The default is offline.
    * `--standards-secret-scan`  verify the completed full-history GitHub Actions scan for the assessed standards revision.
    * `--standards-pages` fetch and compare the published standards records for criterion 9.1.4. Requires `--source-commit`.
    * `--attestations PATH` an `rsr-attestations` praxis deed of owner verdicts for
      criteria no detector can decide (`Hypatia.RsrAttestation`). Read and
      reported; an attestation COUNTS only with both of the next two options, which
      the caller must establish independently (for example, a gate that checked who
      committed the deed). Detectors always win over an attestation.
    * `--attestation-repository OWNER/REPO` and `--attestation-reviewer LOGIN` the
      authority an attestation must name.
    * `--fail-under T` exit non-zero unless tier >= T (`bronze|silver|gold|rhodium`)
      AND coverage is firm through T: every applicable criterion whose own tier is
      at or below T has a verdict, detected or attested. An unverified criterion
      of a higher tier does not block a lower claim (an unverified rhodium-tier
      criterion does not block Gold); any unverified criterion at or below T does.
      The dogfood gate uses `--fail-under gold`.

  This is the CLI the template dogfood gate and estate corpus run both call.
  """
  use Mix.Task

  alias Hypatia.Rules.RsrConformance
  alias Hypatia.Rules.RsrCriteria

  @tier_rank %{"none" => 0, "bronze" => 1, "silver" => 2, "gold" => 3, "rhodium" => 4}

  @impl Mix.Task
  def run(argv) do
    {opts, args, _} =
      OptionParser.parse(argv,
        strict: [
          ssot: :string,
          standards: :string,
          write: :boolean,
          source_commit: :string,
          openssf_repository: :string,
          standards_pages: :boolean,
          standards_secret_scan: :boolean,
          attestations: :string,
          attestation_repository: :string,
          attestation_reviewer: :string,
          fail_under: :string
        ]
      )

    repo = List.first(args) || File.cwd!()
    ssot = resolve_ssot(opts)

    if opts[:openssf_repository] && !opts[:source_commit],
      do: Mix.raise("--openssf-repository requires --source-commit")

    if opts[:standards_pages] && !opts[:source_commit],
      do: Mix.raise("--standards-pages requires --source-commit")

    if opts[:standards_secret_scan] && !opts[:source_commit],
      do: Mix.raise("--standards-secret-scan requires --source-commit")

    authority = attestation_authority(opts)

    with {:ok, catalogue} <- RsrCriteria.load(ssot),
         {:ok, attestations} <- load_attestations(opts[:attestations]),
         {:ok, sc} <-
           RsrConformance.score(
             catalogue,
             repo,
             Keyword.take(opts, [
               :openssf_repository,
               :source_commit,
               :standards_pages,
               :standards_secret_scan
             ]) ++ [attestations: attestations, attestation_authority: authority]
           ) do
      report(sc)
      if opts[:write], do: write_scorecard(repo, sc, opts[:source_commit])
      enforce(sc, opts[:fail_under])
    else
      {:error, reason} ->
        Mix.shell().error("rsr_score: #{inspect(reason)} (ssot=#{ssot})")
        exit({:shutdown, 1})
    end
  end

  defp attestation_authority(opts) do
    case {opts[:attestation_repository], opts[:attestation_reviewer]} do
      {nil, nil} ->
        nil

      {repo, reviewer} when is_binary(repo) and is_binary(reviewer) ->
        if opts[:attestations] == nil,
          do: Mix.raise("--attestation-repository/--attestation-reviewer need --attestations")

        %{repository: repo, reviewer: reviewer}

      _ ->
        Mix.raise("--attestation-repository and --attestation-reviewer go together")
    end
  end

  defp load_attestations(nil), do: {:ok, []}

  defp load_attestations(path) do
    case Hypatia.RsrAttestation.load(path) do
      {:ok, list} -> {:ok, list}
      {:error, reason} -> {:error, "attestations #{path}: #{reason}"}
    end
  end

  # Resolve the SSOT from candidates that exist on disk (#695). The old
  # default computed `_build/<env>/lib/hypatia/priv/../test/fixtures/…`
  # from `:code.priv_dir/1`, which lands INSIDE `_build` — the bare command
  # (the one the template dogfood gate and estate corpus run) failed with
  # `:enoent` unless `--ssot` was passed. Candidates are tried in order:
  # source-tree `priv/` (release-shaped home), the current dogfood home
  # under `test/fixtures/a2ml/`, then the built app's `priv/` (escript/
  # release). First existing file wins; if none exist, the dogfood path is
  # returned so the error message names the location it expected.
  defp resolve_ssot(opts) do
    cond do
      opts[:ssot] ->
        opts[:ssot]

      opts[:standards] ->
        Path.join(opts[:standards], "0-canon/rsr/rsr-criteria-v2.a2ml")

      true ->
        source_tree_root = Path.expand("../../..", __DIR__)

        candidates = [
          Path.join(source_tree_root, "priv/a2ml/rsr-criteria-v2.a2ml"),
          Path.join(source_tree_root, "test/fixtures/a2ml/rsr-criteria-v2.a2ml"),
          built_priv_candidate()
        ]

        Enum.find(candidates, List.last(candidates), &File.regular?/1)
    end
  end

  defp built_priv_candidate do
    case :code.priv_dir(:hypatia) do
      dir when is_list(dir) -> Path.join(to_string(dir), "a2ml/rsr-criteria-v2.a2ml")
      _ -> "/nonexistent/rsr-criteria-v2.a2ml"
    end
  end

  defp report(sc) do
    shell = Mix.shell()
    shell.info("RSR v2.0 scorecard — #{sc.repo}  (spec #{sc.spec_version})")

    shell.info(
      "  tier=#{sc.tier}  score=#{sc.score}%  coverage=#{round(sc.automatable_coverage * 100)}%" <>
        "  provisional=#{sc.provisional}  firm-through=#{sc.firm_through}  profile=#{sc.profile_present}"
    )

    tally = Enum.frequencies_by(sc.results, & &1.verdict)

    shell.info(
      "  verdicts: " <>
        Enum.map_join([:pass, :partial, :fail, :unverified, :na], "  ", fn v ->
          "#{v}=#{Map.get(tally, v, 0)}"
        end)
    )

    fails = Enum.filter(sc.results, &(&1.verdict == :fail))

    unless fails == [] do
      shell.info("  failing (applicable): " <> Enum.map_join(fails, ", ", & &1.id))
    end

    unverified = Enum.filter(sc.results, &(&1.verdict == :unverified))

    unless unverified == [] do
      shell.info("  unverified (applicable): " <> Enum.map_join(unverified, ", ", & &1.id))
    end

    attested = Enum.filter(sc.results, &(&1.basis == :attested))

    unless attested == [] do
      shell.info(
        "  attested (by owner, not detected): " <>
          Enum.map_join(attested, ", ", &"#{&1.id}=#{&1.verdict}")
      )
    end

    for {id, why} <- sc.attestations_ignored do
      shell.info("  attestation ignored: #{id}: #{why}")
    end
  end

  @scorecard_file "rsr-scorecard_praxis.deed"
  @legacy_scorecard_file "rsr.scorecard.a2ml"

  defp write_scorecard(repo, sc, commit) do
    if commit != nil and not Regex.match?(~r/\A[0-9a-f]{40}\z/, commit) do
      Mix.shell().error("rsr_score: --source-commit must be a full 40-character lowercase SHA")
      exit({:shutdown, 1})
    end

    dir = Path.join([repo, ".machine_readable", "scorecards"])
    File.mkdir_p!(dir)
    path = Path.join(dir, @scorecard_file)
    opts = RsrConformance.deed_context(repo) ++ if(commit, do: [source_commit: commit], else: [])
    File.write!(path, RsrConformance.to_deed(sc, opts))
    Mix.shell().info("  wrote #{path}")

    legacy = Path.join(dir, @legacy_scorecard_file)

    if File.exists?(legacy) do
      Mix.shell().info(
        "  note: #{legacy} is a legacy A2ML scorecard; it is no longer written or " <>
          "updated, and is left for the repo's own migration to remove"
      )
    end
  end

  defp enforce(_sc, nil), do: :ok

  defp enforce(sc, tier) do
    want = Map.get(@tier_rank, tier, 99)
    got = Map.get(@tier_rank, sc.tier, 0)

    cond do
      Map.get(@tier_rank, sc.firm_through, 0) < want ->
        Mix.shell().error(
          "FAIL: coverage is firm only through #{sc.firm_through} — an applicable criterion " <>
            "at or below #{tier} is unverified, so no firm #{tier} claim; " <>
            "cannot satisfy --fail-under #{tier}"
        )

        exit({:shutdown, 1})

      got >= want ->
        Mix.shell().info("PASS: tier #{sc.tier} >= #{tier}")

      true ->
        Mix.shell().error("FAIL: tier #{sc.tier} < required #{tier}")
        exit({:shutdown, 1})
    end
  end
end
