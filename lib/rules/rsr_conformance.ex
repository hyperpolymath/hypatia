# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.Rules.RsrConformance do
  @moduledoc """
  The RSR v2.0 conformance **oracle** (increment 3 of the HYP-S family):
  scores a repository tree against the criteria catalogue loaded by
  `Hypatia.Rules.RsrCriteria`, per `RSR-SPEC-v2.adoc` §5 (capability-gated
  scoring) and §7 (published automatable coverage).

  ## What this increment does — and does not — claim

  RSR v2.0 names hypatia's `rsr-conformance` family as the ONE normative
  oracle. This module implements the **scoring engine** faithfully:

    * applicable set = universal criteria ∪ criteria whose `gate` capability
      the repo declares in its deed's `(rsr-profile …)` clause. A2ML is
      fully retired (13/12/2026): a legacy `rsr-profile.a2ml` declares
      nothing and is not read;
      non-applicable criteria are `:na` and excluded from the denominator;
    * verdicts `:pass` / `:partial` (half weight) / `:fail`;
    * score = passed weight / applicable **verified** weight;
    * tier from the catalogue's thresholds.

  Detection is layered:

    1. **Delegated** — criteria whose detection is *authoritative* only via a
       live scanner run once per score (`delegated_index/1` →
       `Hypatia.CLI.collect_findings/2`): the language bans (carve-out-aware,
       via `cicd_rules/banned_language_file`) and SHA-pinning (via
       `workflow_audit/{unpinned_action,invalid_actions_lock,actions_lock_stale}`). Mapping is keyed on
       *observed* `(module,type)` finding keys, which deliberately do NOT match
       the SSOT's aspirational `detect` strings.
    2. **File-presence/parse tranche** — a built-in table for community-health
       files, the descriptile substrate, workflows, REUSE dir, guix stub.
    3. Everything else — `detect = "manual"`, intrinsically external criteria
       (OpenSSF Scorecard `4.2.x`), and flag-only licence (`7.1.1`) — is
       returned `:unverified`, counted in `automatable_coverage`, and **never**
       silently passed.

  Because some criteria are intrinsically external or flag-only, coverage < 100%
  is expected, so a scorecard usually carries `provisional = true` (overall
  coverage below 1). A firm tier claim is narrower: `firm_through` is the highest
  tier T for which every applicable criterion of tier T or below has a verdict,
  and `mix hypatia.rsr_score --fail-under T` requires it. A judgement criterion
  (`manual`, or flag-only `7.1.1`) can get its verdict from an owner attestation
  (`Hypatia.RsrAttestation`), recorded as `basis: :attested`, never as a
  detected pass; a detector, once one exists, always wins.

  ## Weight interpretation

  The SSOT assigns weights per **category**; the spec's scoring model sums
  weights per **criterion**. This oracle distributes each category's weight
  equally across its criteria (documented interpretation; flagged as a spec
  clarification for RSR v2.0.x).
  """

  alias Hypatia.Rules.RsrCriteria.Criterion

  defmodule Scorecard do
    @moduledoc "Result of scoring one repository against the RSR catalogue."
    defstruct repo: nil,
              spec_version: nil,
              capabilities: [],
              profile_present: false,
              results: [],
              applicable_weight: 0.0,
              verified_weight: 0.0,
              passed_weight: 0.0,
              score: 0.0,
              automatable_coverage: 0.0,
              tier: "none",
              provisional: true,
              firm_through: "none",
              attestations_ignored: []

    @type t :: %__MODULE__{}
  end

  @doc """
  Score the repository at `repo_path` against a catalogue from
  `RsrCriteria.load/1`. Returns `{:ok, %Scorecard{}}`; never raises on a
  missing or sparse tree (absent files are findings, not crashes).
  """
  @spec score(map(), String.t()) :: {:ok, Scorecard.t()}
  def score(catalogue, repo_path), do: score(catalogue, repo_path, [])

  def score(%{criteria: criteria} = catalogue, repo_path, options) do
    caps = declared_capabilities(repo_path)
    weights = criterion_weights(catalogue)
    delegated = delegated_index(repo_path)

    openssf =
      case Keyword.fetch(options, :openssf_repository) do
        {:ok, slug} ->
          Hypatia.ScorecardIngestor.published_aggregate(repo_path, slug, options[:source_commit])

        :error ->
          :unverified
      end

    results =
      Enum.map(criteria, fn %Criterion{} = c ->
        verdict =
          cond do
            c.id == "4.1.2" and applicable?(c, caps) and options[:standards_secret_scan] == true ->
              Hypatia.StandardsSecretScan.verify(repo_path, options[:source_commit])

            c.id == "9.1.4" and applicable?(c, caps) and options[:standards_pages] == true ->
              Hypatia.StandardsPages.verify(repo_path, options[:source_commit])

            true ->
              evaluate(c, repo_path, caps, delegated, openssf)
          end

        %{
          id: c.id,
          name: c.name,
          tier: c.tier,
          gate: c.gate,
          detect: c.detect,
          weight: Map.get(weights, c.id, 0.0),
          verdict: verdict,
          basis: :detected
        }
      end)

    {results, ignored} = apply_attestations(results, criteria, repo_path, options)

    applicable = Enum.reject(results, &(&1.verdict == :na))
    verified = Enum.filter(applicable, &(&1.verdict in [:pass, :partial, :fail]))

    applicable_w = weight_sum(applicable)
    verified_w = weight_sum(verified)

    passed_w =
      Enum.reduce(verified, 0.0, fn r, acc ->
        case r.verdict do
          :pass -> acc + r.weight
          :partial -> acc + r.weight / 2
          _ -> acc
        end
      end)

    score = if verified_w > 0.0, do: passed_w / verified_w * 100.0, else: 0.0
    coverage = if applicable_w > 0.0, do: verified_w / applicable_w, else: 0.0
    provisional = coverage < 1.0

    {:ok,
     %Scorecard{
       repo: Path.basename(Path.expand(repo_path)),
       spec_version: Map.get(catalogue, :version),
       capabilities: caps,
       profile_present: caps != :none,
       results: results,
       applicable_weight: Float.round(applicable_w, 4),
       verified_weight: Float.round(verified_w, 4),
       passed_weight: Float.round(passed_w, 4),
       score: Float.round(score, 2),
       automatable_coverage: Float.round(coverage, 4),
       tier: tier_for(score, provisional, results, Map.get(catalogue, :tiers, %{})),
       provisional: provisional,
       firm_through: firm_through(results),
       attestations_ignored: ignored
     }}
  end

  # Attestations (Hypatia.RsrAttestation) decide only criteria the detectors
  # left :unverified; an accepted one keeps its verdict but is marked
  # `basis: :attested`. Ignored ones are returned for the report.
  defp apply_attestations(results, criteria, repo_path, options) do
    case Keyword.get(options, :attestations, []) do
      [] ->
        {results, []}

      attestations ->
        detected = Map.new(results, &{&1.id, &1.verdict})
        authority = Keyword.get(options, :attestation_authority)

        {accepted, ignored} =
          Hypatia.RsrAttestation.decide(
            attestations,
            criteria,
            detected,
            repo_path,
            authority,
            Keyword.get_lazy(options, :now, &DateTime.utc_now/0)
          )

        results =
          Enum.map(results, fn r ->
            case Map.fetch(accepted, r.id) do
              {:ok, verdict} -> %{r | verdict: verdict, basis: :attested}
              :error -> r
            end
          end)

        {results, ignored}
    end
  end

  @tier_order ~w(bronze silver gold rhodium)

  # The highest tier T such that every applicable criterion whose own tier is
  # at or below T has a verdict (detected or attested). A Gold claim needs
  # firm coverage through gold; an unverified rhodium-tier criterion does not
  # make a Gold claim provisional, because Gold does not depend on it
  # (RSR-SPEC-v2 section 5.1). "none" when even a bronze criterion is unverified.
  defp firm_through(results) do
    @tier_order
    |> Enum.take_while(fn tier ->
      results
      |> Enum.filter(&(&1.tier in Enum.take(@tier_order, tier_index(tier) + 1)))
      |> Enum.all?(&(&1.verdict != :unverified))
    end)
    |> List.last()
    |> Kernel.||("none")
  end

  defp tier_index(tier), do: Enum.find_index(@tier_order, &(&1 == tier))

  # The assessor written into every scorecard: this tool and hypatia's version
  # from mix.exs, fixed at compile time (as Hypatia.Verdict does).
  @assessor "hypatia rsr_score #{Mix.Project.config()[:version]}"

  @doc "The `:assessor` `to_deed/2` writes: `\"hypatia rsr_score <version>\"`."
  @spec assessor() :: String.t()
  def assessor, do: @assessor

  @doc """
  Serialize a scorecard as an RSR scorecard deed: the one `(rsr-scorecard …)`
  clause of a `praxis-deed` with `:profile rsr-scorecard` (standards
  `1-formats/deed/spec/abnf/clauses/rsr-scorecard.abnf` v0.2.0; owner ruling
  2026-11-14, ratified the same day with `:assessor` and `:assessed-at`). It
  replaces the A2ML `rsr.scorecard.a2ml`: A2ML is retired, and the oracle no
  longer produces it.

  Always written: `:assessor`, hypatia's name and version (`assessor/0`), and
  `:assessed-at`, the run time as an RFC 3339 UTC timestamp with whole seconds
  (`"2026-11-14T19:33:12Z"`), the one spelling the standards checker accepts.

  Options, all optional:

    * `:repo` — the scored repo's name (default: `sc.repo`, the directory
      name). `deed_context/1` gives the chora deed's `:canonical-name`.
    * `:beholding_chora` — the scored repo's estate chora, as a deed literal
      (`#uuid"…"` or `#u8"…"`), copied from its chora deed.
    * `:source_commit` — the scored commit, 40 lowercase hex characters.
    * `:assessed_at` — the run time as a `DateTime` (default
      `DateTime.utc_now/0`). Any offset is converted to UTC and the fraction
      dropped; inject a fixed one for a deterministic file.

  Every criterion is written, `na` included, so a reader can recompute the
  score and coverage from the criteria, which the standards checker does.
  Decimals are strings (the deed grammar has no decimal literal), never in
  exponent form.
  """
  @spec to_deed(Scorecard.t(), keyword()) :: String.t()
  def to_deed(%Scorecard{} = sc, opts \\ []) do
    repo = Keyword.get(opts, :repo) || sc.repo
    beholding = Keyword.get(opts, :beholding_chora)
    commit = Keyword.get(opts, :source_commit)
    assessed_at = deed_timestamp(Keyword.get_lazy(opts, :assessed_at, &DateTime.utc_now/0))

    header = [
      ";; SPDX-License-Identifier: MPL-2.0\n",
      ";; GENERATED by Hypatia.Rules.RsrConformance (mix hypatia.rsr_score --write).\n",
      ";; Do not edit: rescore instead. A provisional scorecard MUST NOT be cited as\n",
      ";; a firm tier claim (RSR-SPEC-v2 section 10).\n",
      "(praxis-deed\n",
      "  :schema-version \"1.0.0\"\n",
      "  :canonical-name \"rsr-scorecard\"\n",
      "  :profile rsr-scorecard\n",
      if(beholding, do: "  :beholding-chora #{beholding}\n", else: ""),
      "  (rsr-scorecard\n",
      "    :repo #{deed_string(repo)}\n",
      "    :spec rsr-criteria-v2\n",
      "    :spec-version #{deed_string(sc.spec_version || "unknown")}\n",
      "    :assessor #{deed_string(@assessor)}\n",
      "    :assessed-at #{deed_string(assessed_at)}\n",
      "    :tier #{sc.tier}\n",
      "    :score #{deed_decimal(sc.score, 2)}\n",
      "    :provisional #{deed_bool(sc.provisional)}\n",
      "    :automatable-coverage #{deed_decimal(sc.automatable_coverage, 4)}\n",
      "    :applicable-weight #{deed_decimal(sc.applicable_weight, 4)}\n",
      "    :verified-weight #{deed_decimal(sc.verified_weight, 4)}\n",
      "    :profile-present #{deed_bool(sc.profile_present)}",
      if(commit, do: "\n    :source-commit #{deed_string(commit)}", else: "")
    ]

    criteria =
      Enum.map(sc.results, fn r ->
        "\n    (criterion :id #{deed_string(r.id)} :name #{deed_string(r.name)}" <>
          " :tier #{r.tier} :gate #{deed_string(r.gate)}" <>
          " :weight #{deed_decimal(r.weight, 4)} :verdict #{r.verdict}" <>
          if(Map.get(r, :basis) == :attested, do: " :basis attested)", else: ")")
      end)

    IO.iodata_to_binary([header, criteria, "))\n"])
  end

  @doc """
  What `to_deed/2` takes from the scored repo's own chora deed: `:repo`, its
  `:canonical-name`, and `:beholding_chora`, its estate chora as a literal
  (a `#u5` is an error in an identity field, owner ruling Q2, so it is not
  copied). An empty list when the repo has no chora deed that parses.
  """
  @spec deed_context(String.t()) :: keyword()
  def deed_context(repo_path) do
    with {:ok, path} <- Hypatia.Deed.repo_deed_path(repo_path),
         {:ok, text} <- File.read(path),
         {:ok, {"repo-deed", items}} <- Hypatia.Deed.parse(text) do
      fields = for {:field, k, v} <- items, into: %{}, do: {k, v}

      name =
        case fields["canonical-name"] do
          {:string, n} when n != "" -> [repo: n]
          _ -> []
        end

      chora =
        case fields["beholding-chora"] do
          {:uuid, id} -> [beholding_chora: ~s(#uuid"#{id}")]
          {:uuid8, body} -> [beholding_chora: "#u8" <> deed_string(body)]
          _ -> []
        end

      name ++ chora
    else
      _ -> []
    end
  end

  # sc-timestamp: RFC 3339 in UTC, whole seconds, "Z". Going through Unix
  # seconds converts any offset without a time-zone database.
  defp deed_timestamp(%DateTime{} = dt) do
    dt
    |> DateTime.to_unix()
    |> DateTime.from_unix!()
    |> DateTime.to_iso8601()
  end

  # A deed string: the four escapes the grammar allows, and nothing else.
  defp deed_string(s) do
    body =
      s
      |> to_string()
      |> String.replace("\\", "\\\\")
      |> String.replace("\"", "\\\"")
      |> String.replace("\n", "\\n")
      |> String.replace("\t", "\\t")

    ~s("#{body}")
  end

  defp deed_bool(true), do: "#t"
  defp deed_bool(_), do: "#f"

  # A decimal string ("84.08", "1"), never "1.0e-4".
  defp deed_decimal(n, places) do
    ~s("#{:erlang.float_to_binary(n * 1.0, [{:decimals, places}, :compact])}")
  end

  # --- applicability ---------------------------------------------------------

  # The profile is read only from the repo deed's top-level
  # `(rsr-profile …)` clause. A2ML is fully retired (13/12/2026), so the
  # legacy `<machine tree>/rsr-profile.a2ml` is not consulted: a repo
  # that still declares its profile there declares nothing here, only
  # universal criteria are applicable, and criterion 3.2.2 fails, which
  # is exactly the intended signal. Returns `:none` when the deed has no
  # such clause, carries it more than once, or carries it without a
  # capabilities list.
  defp declared_capabilities(repo_path) do
    case deed_profile_capabilities(repo_path) do
      :absent -> :none
      caps -> caps
    end
  end

  # `:absent` when the repo deed carries no top-level (rsr-profile …) clause
  # (or there is no parseable deed). One clause: its `:capabilities` list,
  # strings and symbols alike. Two or more, or a clause without the list:
  # `:none`.
  defp deed_profile_capabilities(repo_path) do
    with {:ok, path} <- Hypatia.Deed.repo_deed_path(repo_path),
         {:ok, text} <- File.read(path),
         {:ok, {"repo-deed", items}} <- Hypatia.Deed.parse(text) do
      case for({:clause, "rsr-profile", body} <- items, do: body) do
        [] -> :absent
        [body] -> clause_capabilities(body)
        _ -> :none
      end
    else
      _ -> :absent
    end
  end

  defp clause_capabilities(body) do
    case for({:field, "capabilities", {:list, vs}} <- body, do: vs) do
      [vs | _] -> for {kind, s} <- vs, kind in [:string, :symbol], do: s
      [] -> :none
    end
  end

  defp applicable?(%Criterion{gate: "universal"}, _caps), do: true
  defp applicable?(%Criterion{}, :none), do: false
  defp applicable?(%Criterion{gate: gate}, caps), do: gate in caps

  defp criterion_weights(%{categories: categories}) do
    Enum.reduce(categories, %{}, fn cat, acc ->
      weight = Map.get(cat, "weight", 0)
      criteria = Map.get(cat, "criteria", [])
      n = max(length(criteria), 1)
      per = weight / n

      Enum.reduce(criteria, acc, fn c, inner ->
        Map.put(inner, Map.get(c, "id"), per)
      end)
    end)
  end

  defp weight_sum(results), do: Enum.reduce(results, 0.0, &(&1.weight + &2))

  # --- tiering ---------------------------------------------------------------

  # Thresholds come from the catalogue's [tiers] block. Rhodium additionally
  # requires every applicable rhodium-tier criterion to pass — and, like any
  # firm claim, full coverage; a provisional run therefore caps at gold.
  defp tier_for(score, provisional, results, tiers) do
    bronze = threshold(tiers, "bronze", 75)
    silver = threshold(tiers, "silver", 90)
    gold = threshold(tiers, "gold", 100)

    rhodium_ok =
      not provisional and
        results
        |> Enum.filter(&(&1.tier == "rhodium" and &1.verdict != :na))
        |> Enum.all?(&(&1.verdict == :pass))

    cond do
      score >= gold and rhodium_ok -> "rhodium"
      score >= gold -> "gold"
      score >= silver -> "silver"
      score >= bronze -> "bronze"
      true -> "none"
    end
  end

  defp threshold(tiers, key, default) do
    case Map.get(tiers, key) do
      n when is_integer(n) or is_float(n) -> n
      _ -> default
    end
  end

  # --- evaluation ------------------------------------------------------------

  defp evaluate(%Criterion{id: id} = c, _repo, caps, _delegated, {:ok, score})
       when id in ["4.2.1", "4.2.2"] do
    threshold = if id == "4.2.1", do: 7.0, else: 9.0

    cond do
      !applicable?(c, caps) -> :na
      score >= threshold -> :pass
      true -> :fail
    end
  end

  defp evaluate(%Criterion{} = c, repo, caps, delegated, _openssf) do
    if applicable?(c, caps) do
      # Criteria whose detection is DELEGATED to a live scanner take priority
      # over the file-presence tranche (they are authoritative — e.g. the
      # language bans respect the estate carve-outs, which a raw extension
      # check cannot). `:skip` falls through to the built-in detector table,
      # then to :unverified.
      case delegated_verdict(c.id, delegated) do
        :skip ->
          # A detector of arity 2 also takes the capability set `score/2` read
          # once, so it judges the same profile the scorecard reports.
          case Map.fetch(detectors(), c.id) do
            {:ok, fun} when is_function(fun, 2) -> fun.(repo, caps)
            {:ok, fun} -> fun.(repo)
            :error -> :unverified
          end

        verdict ->
          verdict
      end
    else
      :na
    end
  end

  # --- delegation to live scanner rules --------------------------------------

  # Run the offline content-scanners ONCE per score and index the findings the
  # oracle can map to a criterion. Observed (module,type) keys — not the SSOT's
  # aspirational `detect` strings — drive the mapping (the two disagree):
  #   * language bans  -> cicd_rules/banned_language_file, keyed by file ext,
  #     already carve-out-filtered by the scanner;
  #   * SHA pinning    -> workflow_audit/{unpinned_action,invalid_actions_lock,actions_lock_stale}.
  # An unavailable scan cannot establish a clean result.
  defp delegated_index(repo) do
    if File.dir?(repo) do
      repo
      |> Hypatia.CLI.collect_findings([:cicd_rules, :workflow_audit])
      |> index_findings()
    else
      :unavailable
    end
  rescue
    _ -> :unavailable
  catch
    _, _ -> :unavailable
  end

  defp index_findings(findings) do
    banned_exts =
      for f <- findings,
          f.rule_module == "cicd_rules",
          f.type == "banned_language_file",
          into: MapSet.new(),
          do: f.file |> to_string() |> Path.extname()

    unpinned? =
      Enum.any?(findings, fn f ->
        f.rule_module == "workflow_audit" and
          f.type in [
            "unpinned_action",
            "invalid_actions_lock",
            "actions_lock_stale"
          ]
      end)

    %{banned_exts: banned_exts, unpinned: unpinned?}
  end

  # Verdict for a delegated criterion, or `:skip` if this criterion is not
  # delegated. A language ban PASSES iff the scanner emitted no
  # banned_language_file finding for that extension (no such file, or every
  # such file is inside an approved carve-out — both are compliant).
  defp delegated_verdict(id, :unavailable) when id in ~w(4.1.3 5.1.1 5.1.2 5.1.3 5.1.5),
    do: :unverified

  defp delegated_verdict("5.1.1", d), do: ban_verdict(d, [".py"])
  defp delegated_verdict("5.1.2", d), do: ban_verdict(d, [".ts", ".tsx"])
  defp delegated_verdict("5.1.3", d), do: ban_verdict(d, [".res", ".resi"])
  defp delegated_verdict("5.1.5", d), do: ban_verdict(d, [".go"])
  defp delegated_verdict("4.1.3", %{unpinned: true}), do: :fail
  defp delegated_verdict("4.1.3", %{unpinned: false}), do: :pass
  defp delegated_verdict(_, _), do: :skip

  defp ban_verdict(%{banned_exts: exts}, wanted) do
    if Enum.any?(wanted, &MapSet.member?(exts, &1)), do: :fail, else: :pass
  end

  # Built-in detector tranche: file-presence and record-dialect-parse checks,
  # keyed by criterion id from the SSOT. Criteria not listed here are
  # :unverified — reported, never assumed. Extending this table (or delegating
  # to live scanner rules named in `detect`) raises automatable_coverage,
  # which is the published path from provisional to firm scorecards.
  defp detectors do
    governance = [
      "GOVERNANCE.adoc",
      "docs/GOVERNANCE.adoc",
      ".github/GOVERNANCE.md",
      "0-canon/GOVERNANCE.adoc"
    ]

    %{
      "1.1.1" => &primary_forge/1,
      "1.1.2" => any_of(["Justfile", "justfile"]),
      "1.1.3" => absent("Makefile"),
      "1.1.4" => present(".editorconfig"),
      "1.2.2" => any_of([".pre-commit-config.yaml", "ci/.pre-commit-config.yaml"]),
      "1.2.4" => present(".tool-versions"),
      "2.1.1" => present("README.adoc"),
      "2.1.2" => all_graded(["LICENSE", "LICENSES"]),
      "2.1.3" => any_of(["SECURITY.md", ".github/SECURITY.md"]),
      "2.1.4" => any_of(["CODE_OF_CONDUCT.md", ".github/CODE_OF_CONDUCT.md"]),
      "2.1.5" => any_of(["CONTRIBUTING.md", ".github/CONTRIBUTING.md"]),
      "2.1.6" => any_of(["CHANGELOG.adoc", "CHANGELOG.md"]),
      "2.1.7" =>
        any_of(["MAINTAINERS.adoc", "docs/MAINTAINERS.adoc", "3-practice/MAINTAINERS.adoc"]),
      "2.1.8" => any_of(governance),
      "2.1.9" => any_of(["FUNDING.yml", ".github/FUNDING.yml"]),
      "2.1.10" => all_graded([".gitignore", ".gitattributes"]),
      "2.2.1" => &wellknown_core/1,
      "2.3.1" => any_of(["0-AI-MANIFEST.deed"]),
      "3.1.1" => descriptile_carrier(),
      "3.1.2" => descriptile("STATE", "status"),
      "3.1.3" => descriptile("META", "meta"),
      "3.1.4" => descriptile("ECOSYSTEM", "ecosystem"),
      "3.1.5" => descriptile("AGENTIC", "agentic"),
      "3.1.6" => descriptile("NEUROSYM", "neurosym"),
      "3.1.7" => descriptile("PLAYBOOK", "playbook"),
      "3.1.8" => anchor_present(),
      "3.1.9" => descriptile("CLADE", "clade"),
      "3.2.1" => &descriptiles_parse/1,
      "3.2.2" => profile_present(),
      "6.1.1" => &workflows_present/1,
      "6.1.2" => present(".github/workflows/hypatia-scan.yml"),
      "6.1.3" => present(".github/workflows/governance.yml"),
      "6.1.6" => &dependabot_valid/1,
      "6.2.1" => present(".github/workflows/dogfood-gate.yml"),
      # Language bans 5.1.1/5.1.2/5.1.3/5.1.5 and SHA-pinning 4.1.3 are handled
      # by delegated_verdict/2 (live scanner, carve-out-aware) — not here.
      # v.mod / package-lock.json have no carve-out subtlety, so a file-presence
      # check is authoritative for them.
      "1.2.1" => any_of(["guix.scm", "build/guix.scm"]),
      "5.1.4" => no_file_named("v.mod"),
      "5.1.6" => no_file_named("package-lock.json"),
      "7.1.2" => present("LICENSES"),
      "8.1.4" => &guix_not_stub/1,
      "10.1.1" => any_of(governance),
      "10.1.3" => any_of(["AFFIRMATION.adoc", "docs/AFFIRMATION.adoc"]),
      "11.1.1" => any_of(["AUDIT.adoc", "docs/AUDIT.adoc"])
    }
    |> Map.merge(Map.new(Hypatia.Rules.RsrDetectors.ids(), &{&1, tree_detector(&1)}))
  end

  # Whole-tree detectors (Hypatia.Rules.RsrDetectors). One that cannot finish
  # has established nothing, so it reports :unverified, never a pass.
  defp tree_detector(id) do
    fn repo ->
      try do
        Hypatia.Rules.RsrDetectors.verdict(id, repo)
      rescue
        _ -> :unverified
      end
    end
  end

  defp present(rel), do: fn repo -> if exists?(repo, rel), do: :pass, else: :fail end

  # A local checkout of a mirror is insufficient evidence. Require agreement
  # between the unique primary-forge declaration, its coordinates and origin.
  defp primary_forge(repo) do
    with {:ok, path} <- Hypatia.Deed.repo_deed_path(repo),
         {:ok, text} <- File.read(path),
         {:ok, {"repo-deed", items}} <- Hypatia.Deed.parse(text),
         [identity] <- for({:clause, "identity", v} <- items, do: v),
         [{:symbol, forge}] <- for({:field, "primary-forge", v} <- identity, do: v) do
      if forge == "github", do: github_origin(repo, items), else: :fail
    else
      _ -> :unverified
    end
  end

  defp github_origin(repo, items) do
    with [forges] <- for({:clause, "forges", v} <- items, do: v),
         [{:string, slug}] <- for({:field, "github", v} <- forges, do: v),
         true <- Regex.match?(~r/\A[\w.-]+\/[\w.-]+\z/, slug),
         true <- File.exists?(Path.join(repo, ".git")),
         {url, 0} <-
           System.cmd(
             "git",
             ["config", "--local", "--no-includes", "--get-all", "remote.origin.url"],
             cd: repo,
             stderr_to_stdout: true
           ) do
      remote = url |> String.trim() |> String.trim_trailing(".git") |> String.downcase()
      id = String.downcase(slug)

      if remote in [
           "https://github.com/#{id}",
           "git@github.com:#{id}",
           "ssh://git@github.com/#{id}"
         ], do: :pass, else: :unverified
    else
      _ -> :unverified
    end
  rescue
    ErlangError -> :unverified
  end

  # Each publishing root must stand on its own. Two incomplete sites cannot
  # combine their files to earn full credit.
  defp wellknown_core(repo) do
    count =
      for root <- [".well-known", "www/.well-known"] do
        Enum.count(~w(security.txt ai.txt humans.txt), fn name ->
          File.regular?(Path.join([repo, root, name]))
        end)
      end

    case Enum.max(count) do
      3 -> :pass
      0 -> :fail
      _ -> :partial
    end
  end

  # Presence of a path INSIDE the repo's machine tree. The directory is named
  # `machine-readable/` canonically and `.machine_readable/` in the legacy
  # layout; this resolves per repo at check time so the oracle can score both
  # while the estate migrates. Hardcoding either name made whichever half had
  # not migrated unscoreable.
  defp present_mr(rel) do
    fn repo ->
      if exists?(repo, Path.join(Hypatia.Paths.machine_tree(repo), rel)), do: :pass, else: :fail
    end
  end

  defp absent(rel), do: fn repo -> if exists?(repo, rel), do: :fail, else: :pass end

  defp any_of(rels) do
    fn repo -> if Enum.any?(rels, &exists?(repo, &1)), do: :pass, else: :fail end
  end

  # All present -> :pass, some -> :partial, none -> :fail.
  defp all_graded(rels) do
    fn repo ->
      case Enum.count(rels, &exists?(repo, &1)) do
        n when n == length(rels) -> :pass
        0 -> :fail
        _ -> :partial
      end
    end
  end

  # A descriptile family is satisfied by its clause at the top level of
  # the repo's one `<repo>_chora.deed`, or by its descriptile deed
  # `.machine_readable/descriptiles/<NAME>.deed` (standards A7 7.1/J14).
  # The families and their clauses:
  #
  #   AGENTIC / NEUROSYM / PLAYBOOK -> (agentic) (neurosym) (playbook), and
  #   CLADE -> (clade), the estate clade the chora deed carries (ruled
  #   2026-10-27); META / ECOSYSTEM -> (meta) (ecosystem)
  #   (meta-ecosystem-to-repo-deed.adoc); STATE -> (status)
  #   (state-v1-decision.adoc, option B, ruled 2026-11-10: the one lifecycle
  #   claim is the (status) clause, and the journal is not translated).
  #
  # A2ML is fully retired (13/12/2026): the legacy
  # `descriptiles/<NAME>.a2ml` no longer satisfies any of these, and
  # 2.3.1 likewise accepts only `0-AI-MANIFEST.deed`. The chora deed must
  # parse (Hypatia.Deed is the reader that agrees with the standards
  # gate): a deed that does not parse declares nothing, and a clause
  # nested inside another clause is not the descriptile.
  defp descriptile(name, clause) do
    deed_file = present_mr(Path.join(["descriptiles", name <> ".deed"]))

    fn repo ->
      if deed_clause?(repo, clause), do: :pass, else: deed_file.(repo)
    end
  end

  # The top-level chora-deed clauses that carry a descriptile family, one per
  # criterion 3.1.2-3.1.9 (the mapping specs above; (anchor) by A7 ruling S1).
  @descriptile_clauses ~w(status meta ecosystem agentic neurosym playbook anchor clade)

  # 3.1.1: the descriptile substrate. It is the chora deed carrying at
  # least one top-level descriptile clause, or a descriptile deed under
  # `.machine_readable/descriptiles/` (where standards A7 7.1 puts the
  # ALL-CAPS descriptile deeds). A directory holding only retired `.a2ml`
  # files is not the substrate, and nothing at all is :fail.
  defp descriptile_carrier do
    fn repo ->
      cond do
        Enum.any?(@descriptile_clauses, &deed_clause?(repo, &1)) ->
          :pass

        Hypatia.Walk.wildcard(Hypatia.Paths.machine_tree_join(repo, ["descriptiles", "*.deed"])) !=
            [] ->
          :pass

        true ->
          :fail
      end
    end
  end

  # 3.2.2: the repo declares a profile. It passes exactly when the capability
  # set `score/2` read (once, via the reader above) is not `:none`, so 3.2.2
  # and the scorecard's `profile_present` (`caps != :none`) judge the same
  # value and agree by construction, even if the profile changes mid-scan
  # (src/Hypatia/ABI/RsrProfile.idr, `profilePresentAgrees`, which models
  # that single read). Only the deed's top-level (rsr-profile …) clause
  # declares a profile: a duplicated or list-less clause fails, and a
  # legacy rsr-profile.a2ml beside it is not read at all.
  defp profile_present do
    fn _repo, caps -> if caps == :none, do: :fail, else: :pass end
  end

  # 3.1.8: the anchor. Its carrier is the (anchor …) clause at the top
  # level of the chora deed (standards A7 ruling S1; grammar
  # clauses/anchor.abnf). There is no ANCHOR.deed file, and the retired
  # ANCHOR.a2ml no longer counts.
  defp anchor_present do
    fn repo -> if deed_clause?(repo, "anchor"), do: :pass, else: :fail end
  end

  # The chora deed's state: :absent (no deed file), :ok (it parses as a
  # repo-deed) or :broken (present but unreadable, unparsable, misnamed or
  # ambiguous).
  defp deed_state(repo) do
    case Hypatia.Deed.repo_deed_path(repo) do
      {:ok, path} ->
        with {:ok, text} <- File.read(path),
             {:ok, {"repo-deed", _items}} <- Hypatia.Deed.parse(text) do
          :ok
        else
          _ -> :broken
        end

      :none ->
        :absent

      _ ->
        :broken
    end
  end

  defp deed_clause?(repo, clause) do
    with {:ok, path} <- Hypatia.Deed.repo_deed_path(repo),
         {:ok, text} <- File.read(path),
         {:ok, {"repo-deed", items}} <- Hypatia.Deed.parse(text) do
      Enum.any?(items, &match?({:clause, ^clause, _}, &1))
    else
      _ -> false
    end
  end

  # 3.2.1: every deed carrier of the descriptile substrate parses. The
  # chora deed, when present, must parse (Hypatia.Deed, the reader that
  # agrees with the standards gate), because a broken deed declares
  # nothing and "all carriers valid" cannot pass over it. Every
  # descriptile deed under `.machine_readable/descriptiles/` must parse
  # as a descriptile-deed too. Retired `.a2ml` files are not carriers:
  # they neither satisfy this criterion nor are validated by it (SD004
  # flags them for conversion). No deed carrier at all is :fail:
  # nothing to validate is not valid.
  defp descriptiles_parse(repo) do
    deed_files =
      Hypatia.Walk.wildcard(Hypatia.Paths.machine_tree_join(repo, ["descriptiles", "*.deed"]))

    deed = deed_state(repo)

    cond do
      deed == :broken ->
        :fail

      deed == :absent and deed_files == [] ->
        :fail

      Enum.all?(deed_files, fn f ->
        match?(
          {:ok, _},
          with({:ok, text} <- File.read(f), do: Hypatia.Deed.parse(text, Path.basename(f)))
        )
      end) ->
        :pass

      true ->
        :fail
    end
  end

  defp dependabot_valid(repo) do
    path = Path.join(repo, ".github/dependabot.yml")

    if File.exists?(path) do
      content = File.read!(path)

      mix_present? = String.match?(content, ~r/package-ecosystem:\s*["']?mix["']?/)
      cargo_present? = String.match?(content, ~r/package-ecosystem:\s*["']?cargo["']?/)
      pip_present? = String.match?(content, ~r/package-ecosystem:\s*["']?pip["']?/)
      nix_present? = String.match?(content, ~r/package-ecosystem:\s*["']?nix["']?/)

      valid_mix = not mix_present? or File.exists?(Path.join(repo, "mix.exs"))
      valid_cargo = not cargo_present? or File.exists?(Path.join(repo, "Cargo.toml"))

      valid_pip =
        not pip_present? or
          (File.exists?(Path.join(repo, "requirements.txt")) or
             File.exists?(Path.join(repo, "pyproject.toml")))

      valid_nix =
        not nix_present? or
          (File.exists?(Path.join(repo, "flake.nix")) or
             File.exists?(Path.join(repo, "default.nix")))

      if valid_mix and valid_cargo and valid_pip and valid_nix do
        :pass
      else
        :fail
      end
    else
      :pass
    end
  end

  defp workflows_present(repo) do
    yml = Hypatia.Walk.wildcard(Path.join([repo, ".github", "workflows", "*.yml"]))
    yaml = Hypatia.Walk.wildcard(Path.join([repo, ".github", "workflows", "*.yaml"]))
    if yml ++ yaml == [], do: :fail, else: :pass
  end

  # :pass iff NO file with exactly `name` exists anywhere in the tree.
  defp no_file_named(name) do
    fn repo -> if tree_hits(repo, [name]) == [], do: :pass, else: :fail end
  end

  # 8.1.4: a present guix.scm must not be a scaffold stub (placeholders / empty
  # inputs / null source). Applicable-but-absent counts as :fail.
  defp guix_not_stub(repo) do
    files =
      [Path.join(repo, "guix.scm"), Path.join(repo, "build/guix.scm")]
      |> Enum.filter(&File.exists?/1)

    cond do
      files == [] ->
        :fail

      Enum.any?(files, fn f ->
        case File.read(f) do
          {:ok, c} ->
            String.contains?(c, "{{") or String.contains?(c, "(inputs (list))") or
                String.contains?(c, "(source #f)")

          _ ->
            true
        end
      end) ->
        :fail

      true ->
        :pass
    end
  end

  # Files matching any of `patterns` (glob basenames) at any depth, excluding
  # .git and vendored/build directories. Globs both root and nested so a
  # root-level `foo.py` is caught as well as `src/foo.py`.
  defp tree_hits(repo, patterns) do
    Enum.flat_map(patterns, fn p ->
      Hypatia.Walk.wildcard(Path.join(repo, "**/" <> p)) ++
        Hypatia.Walk.wildcard(Path.join(repo, p))
    end)
    |> Enum.reject(&excluded_path?/1)
  end

  @excluded_segments ~w(/.git/ /deps/ /_build/ /node_modules/ /target/ /.deno/)
  defp excluded_path?(path), do: Enum.any?(@excluded_segments, &String.contains?(path, &1))

  defp exists?(repo, rel), do: File.exists?(Path.join(repo, rel))
end
