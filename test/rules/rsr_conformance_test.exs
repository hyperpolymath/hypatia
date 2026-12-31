# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.Rules.RsrConformanceTest do
  use ExUnit.Case, async: true

  alias Hypatia.Rules.RsrConformance
  alias Hypatia.Rules.RsrConformance.Scorecard
  alias Hypatia.Rules.RsrCriteria

  @ssot Path.expand("../fixtures/a2ml/rsr-criteria-v2.a2ml", __DIR__)

  # A minimal catalogue whose every criterion has a built-in detector, so the
  # non-provisional path (automatable_coverage == 1.0) is testable — the real
  # 74-criterion SSOT cannot reach it in this increment, by design.
  @synthetic """
  [meta]
  version = "2.0.0-test"
  status = "draft"

  [tiers]
  bronze = 50
  silver = 75
  gold = 100
  rhodium = 100

  [[category]]
  id = 1
  key = "docs"
  name = "Docs"
  weight = 10
  criteria = [
    { id = "2.1.1", name = "readme-adoc", desc = "README.adoc", tier = "bronze", gate = "universal", detect = "root_hygiene/readme", template_ref = "README.adoc" },
    { id = "2.1.3", name = "security-md", desc = "SECURITY.md", tier = "bronze", gate = "universal", detect = "root_hygiene/security", template_ref = "SECURITY.md" },
  ]

  [[category]]
  id = 2
  key = "hygiene"
  name = "Hygiene"
  weight = 20
  criteria = [
    { id = "2.1.10", name = "gitignore", desc = ".gitignore + .gitattributes", tier = "bronze", gate = "universal", detect = "manual", template_ref = "-" },
    { id = "1.2.3", name = "container-rootless", desc = "rootless container", tier = "gold", gate = "container", detect = "manual", template_ref = "container/" },
  ]
  """

  defp mk!(dir, rel, content \\ "x") do
    path = Path.join(dir, rel)
    File.mkdir_p!(Path.dirname(path))
    File.write!(path, content)
  end

  defp synthetic_catalogue do
    {:ok, cat} = RsrCriteria.load_text(@synthetic)
    cat
  end

  describe "scoring against the synthetic (fully-detectable) catalogue" do
    @describetag :tmp_dir

    test "empty repo: universal criteria applicable and failing; gated one :na", %{
      tmp_dir: tmp
    } do
      {:ok, %Scorecard{} = sc} = RsrConformance.score(synthetic_catalogue(), tmp)

      verdicts = Map.new(sc.results, &{&1.id, &1.verdict})
      assert verdicts["2.1.1"] == :fail
      assert verdicts["2.1.3"] == :fail
      assert verdicts["2.1.10"] == :fail
      # container-gated with no rsr-profile declared -> not applicable
      assert verdicts["1.2.3"] == :na

      assert sc.profile_present == false
      assert sc.score == 0.0
      assert sc.tier == "none"
      # every applicable criterion has a detector here -> full coverage
      assert sc.automatable_coverage == 1.0
      assert sc.provisional == false
    end

    test "weights: category weight split per criterion; partial = half", %{tmp_dir: tmp} do
      mk!(tmp, "README.adoc")
      # only one of the .gitignore/.gitattributes pair -> :partial
      mk!(tmp, ".gitignore")

      {:ok, sc} = RsrConformance.score(synthetic_catalogue(), tmp)
      verdicts = Map.new(sc.results, &{&1.id, &1.verdict})
      assert verdicts["2.1.1"] == :pass
      assert verdicts["2.1.10"] == :partial

      # applicable: 2.1.1 (5.0) + 2.1.3 (5.0) + 2.1.10 (10.0) = 20.0
      assert sc.applicable_weight == 20.0
      # passed: 5.0 (pass) + 10.0 / 2 (partial) = 10.0 -> 50%
      assert sc.passed_weight == 10.0
      assert sc.score == 50.0
      # bronze threshold in the synthetic tiers is 50
      assert sc.tier == "bronze"
      assert sc.provisional == false
    end

    # Owner ruling 2026-12-31: Gold counts the rhodium-tier criteria.
    test "a failing or unverified rhodium criterion keeps a repo from a firm gold", %{
      tmp_dir: tmp
    } do
      mk!(tmp, "README.adoc")

      card = fn id ->
        text =
          String.replace(
            @synthetic,
            ~s(id = "2.1.3", name = "security-md"),
            ~s(id = "#{id}", name = "r")
          )

        text =
          String.replace(
            text,
            ~s(desc = "SECURITY.md", tier = "bronze"),
            ~s(desc = "r", tier = "rhodium")
          )

        text = text |> String.split("[[category]]") |> Enum.take(2) |> Enum.join("[[category]]")
        {:ok, catalogue} = RsrCriteria.load_text(text)
        assert [_, %{id: ^id, tier: "rhodium"}] = catalogue.criteria
        {:ok, sc} = RsrConformance.score(catalogue, tmp)
        sc
      end

      # 2.1.3 (SECURITY.md) is absent, so it fails; 99.9.9 has no detector.
      failing = card.("2.1.3")
      assert failing.score == 50.0
      refute failing.tier in ["gold", "rhodium"]

      unverified = card.("99.9.9")
      assert unverified.automatable_coverage == 0.5
      assert unverified.provisional == true
    end

    test "declared capabilities activate gated criteria", %{tmp_dir: tmp} do
      mk!(tmp, "x_chora.deed", """
      ;; SPDX-License-Identifier: MPL-2.0
      (repo-deed
        :schema-version "1.0.0"
        :canonical-name "x"
        :repo-uuid #u8"chora-registry:github.com/o/x"
        :beholding-chora #uuid"00000000-0000-8000-8000-0000000000b1"
        (rsr-profile :version "1.0.0" :capabilities ("container" "rust")))
      """)

      {:ok, sc} = RsrConformance.score(synthetic_catalogue(), tmp)
      verdicts = Map.new(sc.results, &{&1.id, &1.verdict})

      assert sc.profile_present == true
      assert "container" in sc.capabilities
      # now applicable, but no built-in detector for 1.2.3 -> reported, not assumed
      assert verdicts["1.2.3"] == :unverified
      # an unverified applicable criterion lowers coverage -> provisional
      assert sc.automatable_coverage < 1.0
      assert sc.provisional == true
    end

    @profile_deed_head """
    ;; SPDX-License-Identifier: MPL-2.0
    (repo-deed
      :schema-version "1.0.0"
      :canonical-name "x"
      :repo-uuid #u8"chora-registry:github.com/o/x"
      :beholding-chora #uuid"00000000-0000-8000-8000-0000000000b1"
    """

    test "a deed-era repo declares its capabilities in (rsr-profile …)", %{tmp_dir: tmp} do
      mk!(
        tmp,
        "x_chora.deed",
        @profile_deed_head <>
          ~s|  (rsr-profile :version "1.0.0" :capabilities ("container" rust)))\n|
      )

      {:ok, sc} = RsrConformance.score(synthetic_catalogue(), tmp)
      verdicts = Map.new(sc.results, &{&1.id, &1.verdict})

      assert sc.profile_present == true
      assert sc.capabilities == ["container", "rust"]
      assert verdicts["1.2.3"] == :unverified
    end

    test "the deed clause is read and a legacy .a2ml beside it is ignored", %{tmp_dir: tmp} do
      mk!(tmp, ".machine_readable/rsr-profile.a2ml", """
      [rsr-profile]
      capabilities = ["container"]
      """)

      mk!(
        tmp,
        "x_chora.deed",
        @profile_deed_head <> ~s|  (rsr-profile :version "1.0.0" :capabilities ("bash")))\n|
      )

      {:ok, sc} = RsrConformance.score(synthetic_catalogue(), tmp)
      verdicts = Map.new(sc.results, &{&1.id, &1.verdict})

      assert sc.capabilities == ["bash"]
      assert verdicts["1.2.3"] == :na
    end

    test "two (rsr-profile …) clauses, or one nested, declare nothing", %{tmp_dir: tmp} do
      mk!(
        tmp,
        "x_chora.deed",
        @profile_deed_head <>
          ~s|  (rsr-profile :capabilities ("container"))\n  (rsr-profile :capabilities ("rust")))\n|
      )

      {:ok, sc} = RsrConformance.score(synthetic_catalogue(), tmp)
      assert sc.profile_present == false

      File.write!(
        Path.join(tmp, "x_chora.deed"),
        @profile_deed_head <> ~s|  (notes (rsr-profile :capabilities ("container"))))\n|
      )

      {:ok, sc} = RsrConformance.score(synthetic_catalogue(), tmp)
      assert sc.profile_present == false
    end
  end

  describe "scoring against the real RSR v2.0 SSOT" do
    @describetag :tmp_dir

    test "the declared GitHub forge must agree with this checkout", %{tmp_dir: tmp} do
      {:ok, catalogue} = RsrCriteria.load(@ssot)

      verdict = fn ->
        {:ok, score} = RsrConformance.score(catalogue, tmp)
        Enum.find(score.results, &(&1.id == "1.1.1")).verdict
      end

      deed = fn forge ->
        mk!(
          tmp,
          "x_chora.deed",
          @profile_deed_head <> "(identity :primary-forge #{forge}) (forges :github \"owner/x\"))"
        )
      end

      System.cmd("git", ["init", "--quiet"], cd: tmp)
      deed.("github")
      assert verdict.() == :unverified
      System.cmd("git", ["remote", "add", "origin", "https://github.com/owner/x.git"], cd: tmp)
      assert verdict.() == :pass

      System.cmd("git", ["remote", "set-url", "origin", "https://github.com/other/x.git"],
        cd: tmp
      )

      assert verdict.() == :unverified
      deed.("gitlab")
      assert verdict.() == :fail
    end

    test "the canon's governance districts, anchor and publishing roots count", %{tmp_dir: tmp} do
      mk!(tmp, "x_chora.deed", """
      ;; SPDX-License-Identifier: MPL-2.0
      (repo-deed
        :schema-version "1.0.0"
        :canonical-name "x"
        :repo-uuid #u8"chora-registry:github.com/o/x"
        :beholding-chora #uuid"00000000-0000-8000-8000-0000000000b1"
        (rsr-profile :version "1.0.0" :capabilities ("governance-tier"))
        (anchor :schema "hyperpolymath.anchor/2" :authority "upstream-canonical"))
      """)

      for path <-
            ~w(3-practice/MAINTAINERS.adoc 0-canon/GOVERNANCE.adoc
                     www/.well-known/security.txt www/.well-known/humans.txt .well-known/ai.txt) do
        mk!(tmp, path)
      end

      {:ok, catalogue} = RsrCriteria.load(@ssot)

      verdicts = fn ->
        {:ok, score} = RsrConformance.score(catalogue, tmp)
        Map.new(score.results, &{&1.id, &1.verdict})
      end

      result = verdicts.()
      for id <- ~w(2.1.7 2.1.8 3.1.8), do: assert(result[id] == :pass)
      assert result["2.2.1"] == :partial
      mk!(tmp, "www/.well-known/ai.txt")
      assert verdicts.()["2.2.1"] == :pass
    end

    test "an absent scan target cannot establish clean SHA pins or language bans", %{tmp_dir: tmp} do
      {:ok, catalogue} = RsrCriteria.load(@ssot)
      {:ok, score} = RsrConformance.score(catalogue, Path.join(tmp, "missing"))
      result = Map.new(score.results, &{&1.id, &1.verdict})
      assert result["4.1.3"] == :unverified
      assert result["5.1.1"] == :unverified
    end

    test "loads, scores an empty repo, and stays provisional", %{tmp_dir: tmp} do
      {:ok, catalogue} = RsrCriteria.load(@ssot)
      {:ok, %Scorecard{} = sc} = RsrConformance.score(catalogue, tmp)

      assert sc.spec_version == "2.0.0-draft"
      # capability-gated criteria are :na without a profile
      assert Enum.any?(sc.results, &(&1.verdict == :na))
      # detector tranche is partial by design -> provisional, always
      assert sc.provisional == true
      assert sc.tier == "none"
      # not zero: prohibition criteria pass on an empty tree — emptiness
      # satisfies a ban (no Makefile, no Python/Go/V/npm). Everything requiring
      # a file present fails. Score stays well below the bronze floor (75).
      verdicts = Map.new(sc.results, &{&1.id, &1.verdict})
      assert verdicts["1.1.3"] == :pass
      assert verdicts["5.1.1"] == :pass
      assert verdicts["5.1.5"] == :pass
      assert sc.score < 75.0
    end

    test "a well-formed universal tree scores above zero and detects descriptiles", %{
      tmp_dir: tmp
    } do
      for f <-
            ~w(README.adoc SECURITY.md CODE_OF_CONDUCT.md CONTRIBUTING.md CHANGELOG.md MAINTAINERS.adoc GOVERNANCE.adoc LICENSE Justfile .editorconfig .tool-versions .pre-commit-config.yaml .gitignore .gitattributes 0-AI-MANIFEST.deed FUNDING.yml) do
        mk!(tmp, f)
      end

      File.mkdir_p!(Path.join(tmp, "LICENSES"))
      for f <- ~w(security.txt ai.txt humans.txt), do: mk!(tmp, ".well-known/#{f}")
      mk!(tmp, ".github/workflows/governance.yml")
      mk!(tmp, ".github/workflows/hypatia-scan.yml")

      for d <- ~w(STATE META ECOSYSTEM AGENTIC NEUROSYM PLAYBOOK CLADE) do
        mk!(tmp, ".machine_readable/descriptiles/#{d}.deed", """
        ;; SPDX-License-Identifier: MPL-2.0
        (descriptile-deed :schema-version "1.0.0")
        """)
      end

      {:ok, catalogue} = RsrCriteria.load(@ssot)
      {:ok, sc} = RsrConformance.score(catalogue, tmp)
      verdicts = Map.new(sc.results, &{&1.id, &1.verdict})

      assert verdicts["2.1.1"] == :pass
      assert verdicts["3.1.1"] == :pass
      assert verdicts["3.1.2"] == :pass
      # all descriptile deeds parse
      assert verdicts["3.2.1"] == :pass
      # no (rsr-profile …) clause in this tree -> that universal criterion fails
      assert verdicts["3.2.2"] == :fail

      assert sc.score > 50.0
      assert sc.provisional == true
    end

    test "3.2.2 is satisfied by the repo deed's (rsr-profile …) clause", %{tmp_dir: tmp} do
      mk!(tmp, "x_chora.deed", """
      ;; SPDX-License-Identifier: MPL-2.0
      (repo-deed
        :schema-version "1.0.0"
        :canonical-name "x"
        :repo-uuid #u8"chora-registry:github.com/o/x"
        :beholding-chora #uuid"00000000-0000-8000-8000-0000000000b1"
        (rsr-profile :version "1.0.0" :capabilities ("bash")))
      """)

      {:ok, catalogue} = RsrCriteria.load(@ssot)
      {:ok, sc} = RsrConformance.score(catalogue, tmp)
      assert Enum.find(sc.results, &(&1.id == "3.2.2")).verdict == :pass
      assert sc.profile_present == true
    end

    # 3.2.2 must agree with the capability reader: a clause the reader rejects
    # declares nothing, so it neither passes 3.2.2 nor falls back to an .a2ml.
    test "3.2.2 fails on a duplicated or list-less (rsr-profile …) clause", %{tmp_dir: tmp} do
      head = """
      ;; SPDX-License-Identifier: MPL-2.0
      (repo-deed
        :schema-version "1.0.0"
        :canonical-name "x"
        :repo-uuid #u8"chora-registry:github.com/o/x"
        :beholding-chora #uuid"00000000-0000-8000-8000-0000000000b1"
      """

      mk!(tmp, ".machine_readable/rsr-profile.a2ml", """
      [rsr-profile]
      capabilities = ["bash"]
      """)

      {:ok, catalogue} = RsrCriteria.load(@ssot)

      for body <- [
            ~s|  (rsr-profile :capabilities ("bash"))\n  (rsr-profile :capabilities ("rust")))\n|,
            ~s|  (rsr-profile :version "1.0.0"))\n|
          ] do
        File.write!(Path.join(tmp, "x_chora.deed"), head <> body)
        {:ok, sc} = RsrConformance.score(catalogue, tmp)
        assert sc.profile_present == false
        assert Enum.find(sc.results, &(&1.id == "3.2.2")).verdict == :fail
      end
    end

    # A2ML is fully retired: with no deed clause, an rsr-profile.a2ml
    # declares nothing however well-formed, so 3.2.2 fails and the
    # scorecard reports no profile (RsrProfile.idr: `noDeedFails`).
    test "3.2.2 fails on an rsr-profile.a2ml, with or without a list", %{
      tmp_dir: tmp
    } do
      {:ok, catalogue} = RsrCriteria.load(@ssot)
      path = ".machine_readable/rsr-profile.a2ml"

      for {text, want} <- [
            {"[rsr-profile]\ncapabilities = [\"bash\"]\n", {:fail, false}},
            {"[rsr-profile]\nversion = \"1.0.0\"\n", {:fail, false}},
            {"[unrelated]\ncapabilities = [\"bash\"]\n", {:fail, false}},
            {"this is not a record [[[\n", {:fail, false}}
          ] do
        mk!(tmp, path, text)
        {:ok, sc} = RsrConformance.score(catalogue, tmp)
        verdict = Enum.find(sc.results, &(&1.id == "3.2.2")).verdict
        assert {verdict, sc.profile_present} == want, "for #{inspect(text)}"
      end
    end

    test "a malformed descriptile deed fails 3.2.1 (parse gate, not just presence)", %{
      tmp_dir: tmp
    } do
      mk!(tmp, ".machine_readable/descriptiles/STATE.deed", """
      ;; SPDX-License-Identifier: MPL-2.0
      (descriptile-deed :schema-version "1.0.0"
      """)

      {:ok, catalogue} = RsrCriteria.load(@ssot)
      {:ok, sc} = RsrConformance.score(catalogue, tmp)
      verdicts = Map.new(sc.results, &{&1.id, &1.verdict})
      assert verdicts["3.2.1"] == :fail
    end

    test "3.2.1 passes on a descriptile deed and ignores retired .a2ml beside it", %{
      tmp_dir: tmp
    } do
      mk!(tmp, ".machine_readable/descriptiles/STATE.deed", """
      ;; SPDX-License-Identifier: MPL-2.0
      (descriptile-deed :schema-version "1.0.0")
      """)

      # A retired .a2ml is not a carrier: it is neither validated here
      # (SD004 flags it for conversion) nor able to satisfy 3.2.1 alone.
      mk!(tmp, ".machine_readable/descriptiles/META.a2ml", """
      [metadata]
      version = unquoted-bare-scalar
      """)

      {:ok, catalogue} = RsrCriteria.load(@ssot)
      {:ok, sc} = RsrConformance.score(catalogue, tmp)
      verdicts = Map.new(sc.results, &{&1.id, &1.verdict})
      assert verdicts["3.2.1"] == :pass
    end

    test "3.2.1 fails when the only descriptiles are retired .a2ml", %{tmp_dir: tmp} do
      mk!(tmp, ".machine_readable/descriptiles/STATE.a2ml", """
      [metadata]
      version = "0.1.0"
      """)

      {:ok, catalogue} = RsrCriteria.load(@ssot)
      {:ok, sc} = RsrConformance.score(catalogue, tmp)
      verdicts = Map.new(sc.results, &{&1.id, &1.verdict})
      assert verdicts["3.2.1"] == :fail
      assert verdicts["3.1.1"] == :fail
      assert verdicts["3.1.2"] == :fail
    end
  end

  describe "descriptiles carried by the repo deed (3.1.5-3.1.7)" do
    @describetag :tmp_dir

    @deed_head """
    ;; SPDX-License-Identifier: MPL-2.0
    (repo-deed
      :schema-version "1.0.0"
      :canonical-name "x"
      :repo-uuid #u8"chora-registry:github.com/o/x"
      :beholding-chora #uuid"00000000-0000-8000-8000-0000000000b1"
    """

    defp agentic_verdicts(tmp) do
      {:ok, catalogue} = RsrCriteria.load(@ssot)
      {:ok, sc} = RsrConformance.score(catalogue, tmp)
      sc.results |> Map.new(&{&1.id, &1.verdict}) |> Map.take(~w(3.1.5 3.1.6 3.1.7))
    end

    test "top-level (agentic) (neurosym) (playbook) clauses satisfy them with no .a2ml", %{
      tmp_dir: tmp
    } do
      mk!(
        tmp,
        "x_chora.deed",
        @deed_head <>
          """
            (agentic :version "0.1.0")
            (neurosym :version "0.1.0")
            (playbook :version "0.1.0" (deployment)))
          """
      )

      assert agentic_verdicts(tmp) == %{"3.1.5" => :pass, "3.1.6" => :pass, "3.1.7" => :pass}
    end

    test "descriptile deeds satisfy them without a chora deed", %{tmp_dir: tmp} do
      for d <- ~w(AGENTIC NEUROSYM PLAYBOOK) do
        mk!(
          tmp,
          ".machine_readable/descriptiles/#{d}.deed",
          ";; SPDX-License-Identifier: MPL-2.0\n(descriptile-deed :schema-version \"1.0.0\")\n"
        )
      end

      assert agentic_verdicts(tmp) == %{"3.1.5" => :pass, "3.1.6" => :pass, "3.1.7" => :pass}
    end

    test "the retired .a2ml no longer satisfies them", %{tmp_dir: tmp} do
      for d <- ~w(AGENTIC NEUROSYM PLAYBOOK) do
        mk!(tmp, ".machine_readable/descriptiles/#{d}.a2ml", "[metadata]\nversion = \"0.1.0\"\n")
      end

      assert agentic_verdicts(tmp) == %{"3.1.5" => :fail, "3.1.6" => :fail, "3.1.7" => :fail}
    end

    test "a deed without the clauses, or with them nested, does not", %{tmp_dir: tmp} do
      mk!(
        tmp,
        "x_chora.deed",
        @deed_head <>
          """
            (notes (agentic :version "0.1.0") (neurosym) (playbook)))
          """
      )

      assert agentic_verdicts(tmp) == %{"3.1.5" => :fail, "3.1.6" => :fail, "3.1.7" => :fail}
    end

    test "a deed that does not parse declares nothing", %{tmp_dir: tmp} do
      # unbalanced: the closing paren is inside the comment
      mk!(tmp, "x_chora.deed", @deed_head <> "  (agentic) (neurosym) (playbook) ; )\n")

      assert agentic_verdicts(tmp) == %{"3.1.5" => :fail, "3.1.6" => :fail, "3.1.7" => :fail}
    end

    defp deed_era_verdicts(tmp) do
      {:ok, catalogue} = RsrCriteria.load(@ssot)
      {:ok, sc} = RsrConformance.score(catalogue, tmp)
      sc.results |> Map.new(&{&1.id, &1.verdict}) |> Map.take(~w(3.1.2 3.1.3 3.1.4 3.1.8 3.2.1))
    end

    # STATE -> (status) (state-v1-decision option B), META -> (meta),
    # ECOSYSTEM -> (ecosystem) (meta-ecosystem-to-repo-deed), ANCHOR ->
    # (anchor) (A7 ruling S1); with no .a2ml left, 3.2.1 is the deed parsing.
    test "top-level (status) (meta) (ecosystem) (anchor) clauses satisfy 3.1.2-3.1.4, 3.1.8 and 3.2.1",
         %{tmp_dir: tmp} do
      mk!(
        tmp,
        "x_chora.deed",
        @deed_head <>
          """
            (status :phase active)
            (meta :last-updated "2026-11-14")
            (ecosystem :project "x" :ecosystem "hyperpolymath")
            (anchor :schema "hyperpolymath.anchor/2" :authority "upstream-canonical"))
          """
      )

      assert deed_era_verdicts(tmp) == %{
               "3.1.2" => :pass,
               "3.1.3" => :pass,
               "3.1.4" => :pass,
               "3.1.8" => :pass,
               "3.2.1" => :pass
             }
    end

    test "nested clauses do not, and a deed that does not parse fails 3.2.1", %{tmp_dir: tmp} do
      mk!(
        tmp,
        "x_chora.deed",
        @deed_head <> "  (notes (status) (meta) (ecosystem) (anchor)))\n"
      )

      assert deed_era_verdicts(tmp) == %{
               "3.1.2" => :fail,
               "3.1.3" => :fail,
               "3.1.4" => :fail,
               "3.1.8" => :fail,
               "3.2.1" => :pass
             }

      File.write!(Path.join(tmp, "x_chora.deed"), @deed_head <> "  (meta) ; )\n")
      assert deed_era_verdicts(tmp)["3.2.1"] == :fail
    end

    test "with no deed carrier at all, 3.2.1 fails", %{tmp_dir: tmp} do
      assert deed_era_verdicts(tmp)["3.2.1"] == :fail
    end

    # The deed is read first: a broken chora deed fails 3.2.1 even when every
    # descriptile deed parses, and a valid deed does not excuse a malformed
    # descriptile deed.
    test "3.2.1 needs every carrier to parse, the deed first", %{tmp_dir: tmp} do
      mk!(
        tmp,
        ".machine_readable/descriptiles/STATE.deed",
        ";; SPDX-License-Identifier: MPL-2.0\n(descriptile-deed :schema-version \"1.0.0\")\n"
      )

      mk!(tmp, "x_chora.deed", @deed_head <> "  (meta) ; )\n")
      assert deed_era_verdicts(tmp)["3.2.1"] == :fail

      File.write!(Path.join(tmp, "x_chora.deed"), @deed_head <> "  (meta))\n")
      assert deed_era_verdicts(tmp)["3.2.1"] == :pass

      File.write!(
        Path.join(tmp, ".machine_readable/descriptiles/STATE.deed"),
        ";; SPDX-License-Identifier: MPL-2.0\n(descriptile-deed :schema-version \"1.0.0\"\n"
      )

      assert deed_era_verdicts(tmp)["3.2.1"] == :fail
    end

    defp substrate_verdict(tmp) do
      {:ok, catalogue} = RsrCriteria.load(@ssot)
      {:ok, sc} = RsrConformance.score(catalogue, tmp)
      sc.results |> Enum.find(&(&1.id == "3.1.1")) |> Map.fetch!(:verdict)
    end

    # 3.1.1: the substrate is a top-level descriptile clause in the chora
    # deed, or a descriptile deed in the descriptiles/ directory. A
    # directory holding only retired .a2ml is not the substrate.
    test "3.1.1: a chora deed with a top-level descriptile clause is the substrate", %{
      tmp_dir: tmp
    } do
      for clause <- ~w(status meta ecosystem agentic neurosym playbook anchor clade) do
        File.write!(Path.join(tmp, "x_chora.deed"), @deed_head <> "  (#{clause}))\n")
        assert substrate_verdict(tmp) == :pass, "(#{clause}) should carry 3.1.1"
      end
    end

    test "3.1.1: a deed with none, or only nested, fails; a descriptile deed passes", %{
      tmp_dir: tmp
    } do
      mk!(tmp, "x_chora.deed", @deed_head <> "  (identity :owner \"o\"))\n")
      assert substrate_verdict(tmp) == :fail

      File.write!(Path.join(tmp, "x_chora.deed"), @deed_head <> "  (notes (meta) (status)))\n")
      assert substrate_verdict(tmp) == :fail

      File.write!(Path.join(tmp, "x_chora.deed"), @deed_head <> "  (meta) ; )\n")
      assert substrate_verdict(tmp) == :fail

      File.mkdir_p!(Path.join(tmp, ".machine_readable/descriptiles"))
      assert substrate_verdict(tmp) == :fail

      mk!(
        tmp,
        ".machine_readable/descriptiles/STATE.deed",
        ";; SPDX-License-Identifier: MPL-2.0\n(descriptile-deed :schema-version \"1.0.0\")\n"
      )

      assert substrate_verdict(tmp) == :pass
    end

    # 3.1.9 is the ESTATE clade (registers into gv-clade-index), which the
    # chora deed's (clade) clause carries. In-repo clade organisation (the
    # subtrees a repo groups its own content into, e.g. boj-server's
    # cartridges) is a different use of the word and never satisfies it.
    # 3.1.9 is gated on governance-tier, so each case declares it; without a
    # profile the criterion is :na and every assertion would pass vacuously.
    defp clade_verdict(tmp) do
      {:ok, catalogue} = RsrCriteria.load(@ssot)
      {:ok, sc} = RsrConformance.score(catalogue, tmp)
      sc.results |> Enum.find(&(&1.id == "3.1.9")) |> Map.fetch!(:verdict)
    end

    test "a top-level (clade) clause satisfies 3.1.9 with no CLADE.deed", %{tmp_dir: tmp} do
      mk!(
        tmp,
        "x_chora.deed",
        @deed_head <>
          "  (rsr-profile :capabilities (\"governance-tier\")) (clade :primary rm :secondary (gv)))\n"
      )

      assert clade_verdict(tmp) == :pass
    end

    test "a descriptiles/CLADE.deed satisfies 3.1.9; the retired CLADE.a2ml does not", %{
      tmp_dir: tmp
    } do
      mk!(
        tmp,
        "x_chora.deed",
        @deed_head <> "  (rsr-profile :capabilities (\"governance-tier\")))\n"
      )

      mk!(tmp, ".machine_readable/descriptiles/CLADE.a2ml", "[clade]\nprimary = \"rm\"\n")
      assert clade_verdict(tmp) == :fail

      mk!(
        tmp,
        ".machine_readable/descriptiles/CLADE.deed",
        ";; SPDX-License-Identifier: MPL-2.0\n(descriptile-deed :schema-version \"1.0.0\")\n"
      )

      assert clade_verdict(tmp) == :pass
    end

    test "in-repo clade organisation is not the estate clade", %{tmp_dir: tmp} do
      # a nested (clade) clause and a CLADE.deed inside a content subtree
      mk!(
        tmp,
        "x_chora.deed",
        @deed_head <>
          "  (rsr-profile :capabilities (\"governance-tier\")) (notes (clade :primary rm)))\n"
      )

      mk!(
        tmp,
        "cartridges/sample/.machine_readable/descriptiles/CLADE.deed",
        ";; SPDX-License-Identifier: MPL-2.0\n(descriptile-deed :schema-version \"1.0.0\")\n"
      )

      assert clade_verdict(tmp) == :fail
    end
  end

  describe "scorecard serialization" do
    @describetag :tmp_dir

    # The RSR scorecard deed (standards clauses/rsr-scorecard.abnf v0.2.0; owner
    # ruling 2026-11-14), read back with the deed reader that agrees with the
    # standards gate.
    defp card_of(text) do
      assert {:ok, {"praxis-deed", items}} = Hypatia.Deed.parse(text)
      top = for {:field, k, v} <- items, into: %{}, do: {k, v}
      assert [{:clause, "rsr-scorecard", members}] = for({:clause, _, _} = c <- items, do: c)
      fields = for {:field, k, v} <- members, into: %{}, do: {k, v}

      criteria =
        for {:clause, "criterion", cf} <- members,
            do: Map.new(cf, fn {:field, k, v} -> {k, v} end)

      {top, fields, criteria}
    end

    test "writes the scorecard as a praxis-deed the deed reader parses", %{tmp_dir: tmp} do
      mk!(tmp, "README.adoc")
      {:ok, sc} = RsrConformance.score(synthetic_catalogue(), tmp)

      {top, card, criteria} = card_of(RsrConformance.to_deed(sc))
      assert top["profile"] == {:symbol, "rsr-scorecard"}
      refute Map.has_key?(top, "beholding-chora")
      assert card["spec"] == {:symbol, "rsr-criteria-v2"}
      assert card["tier"] == {:symbol, sc.tier}
      assert card["provisional"] == {:boolean, false}
      assert {:string, score} = card["score"]
      assert score =~ ~r/\A[0-9]+(\.[0-9]+)?\z/
      refute Map.has_key?(card, "source-commit")

      # who scored and when: hypatia's version from mix.exs, and the run time
      assert card["assessor"] ==
               {:string, "hypatia rsr_score #{Mix.Project.config()[:version]}"}

      assert card["assessor"] == {:string, RsrConformance.assessor()}
      assert {:string, at} = card["assessed-at"]
      assert at =~ ~r/\A\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}Z\z/

      assert length(criteria) == length(sc.results)

      assert Enum.any?(
               criteria,
               &(&1["id"] == {:string, "2.1.1"} and &1["verdict"] == {:symbol, "pass"})
             )

      # every weight a plain decimal string, never exponent form
      assert Enum.all?(criteria, fn c ->
               match?({:string, w} when is_binary(w), c["weight"]) and
                 elem(c["weight"], 1) =~ ~r/\A[0-9]+(\.[0-9]+)?\z/
             end)
    end

    test "takes the repo's name and estate chora from its chora deed", %{tmp_dir: tmp} do
      mk!(tmp, "x_chora.deed", """
      ;; SPDX-License-Identifier: MPL-2.0
      (repo-deed
        :schema-version "1.0.0"
        :canonical-name "example-game"
        :repo-uuid #u8"chora-registry:github.com/o/example-game"
        :beholding-chora #uuid"00000000-0000-8000-8000-0000000000e1")
      """)

      {:ok, sc} = RsrConformance.score(synthetic_catalogue(), tmp)
      ctx = RsrConformance.deed_context(tmp)
      assert ctx[:repo] == "example-game"

      commit = String.duplicate("0123456789", 4)
      {top, card, _} = card_of(RsrConformance.to_deed(sc, ctx ++ [source_commit: commit]))
      assert top["beholding-chora"] == {:uuid, "00000000-0000-8000-8000-0000000000e1"}
      assert card["repo"] == {:string, "example-game"}
      assert card["source-commit"] == {:string, commit}
    end

    test ":assessed-at takes an injected time, in UTC with whole seconds", %{tmp_dir: tmp} do
      {:ok, sc} = RsrConformance.score(synthetic_catalogue(), tmp)
      fixed = ~U[2026-11-14 19:33:12.654321Z]
      text = RsrConformance.to_deed(sc, assessed_at: fixed)
      {_, card, _} = card_of(text)
      assert card["assessed-at"] == {:string, "2026-11-14T19:33:12Z"}
      # deterministic: the same time gives the same file
      assert RsrConformance.to_deed(sc, assessed_at: fixed) == text

      # an offset is converted to UTC, not copied
      offset = %DateTime{
        year: 2026,
        month: 11,
        day: 15,
        hour: 1,
        minute: 3,
        second: 12,
        microsecond: {0, 0},
        time_zone: "Asia/Kolkata",
        zone_abbr: "IST",
        utc_offset: 19_800,
        std_offset: 0
      }

      {_, card, _} = card_of(RsrConformance.to_deed(sc, assessed_at: offset))
      assert card["assessed-at"] == {:string, "2026-11-14T19:33:12Z"}
    end

    test "a repo with no chora deed gives no context", %{tmp_dir: tmp} do
      assert RsrConformance.deed_context(tmp) == []
    end

    test "names are escaped as deed strings", %{tmp_dir: tmp} do
      {:ok, sc} = RsrConformance.score(synthetic_catalogue(), tmp)
      sc = %{sc | results: [%{hd(sc.results) | name: ~s(a "quoted" \\ name)} | tl(sc.results)]}
      {_, _, [first | _]} = card_of(RsrConformance.to_deed(sc))
      assert first["name"] == {:string, ~s(a "quoted" \\ name)}
    end
  end

  describe "delegation to live scanner rules" do
    @describetag :tmp_dir

    test "a planted .py fails 5.1.1 via the carve-out-aware scanner", %{tmp_dir: tmp} do
      mk!(tmp, "src/bad.py", "print('x')\n")
      {:ok, catalogue} = RsrCriteria.load(@ssot)
      {:ok, sc} = RsrConformance.score(catalogue, tmp)
      verdicts = Map.new(sc.results, &{&1.id, &1.verdict})
      assert verdicts["5.1.1"] == :fail
    end

    test "an unpinned action fails 4.1.3 (sha-pinning delegated to workflow_audit)", %{
      tmp_dir: tmp
    } do
      mk!(tmp, ".github/workflows/w.yml", """
      name: x
      jobs:
        a:
          steps:
            - uses: actions/checkout@v4
      """)

      {:ok, catalogue} = RsrCriteria.load(@ssot)
      {:ok, sc} = RsrConformance.score(catalogue, tmp)
      verdicts = Map.new(sc.results, &{&1.id, &1.verdict})
      assert verdicts["4.1.3"] == :fail
    end

    test "a pinned action outside the estate catalogue satisfies 4.1.3", %{tmp_dir: tmp} do
      mk!(tmp, ".github/workflows/w.yml", """
      name: pinned
      jobs:
        audit:
          runs-on: ubuntu-latest
          steps:
            - uses: ossf/scorecard-action@23f22cd43608bae7a1f1fa2603d7314dee9538a5
      """)

      findings = Hypatia.CLI.collect_findings(tmp, [:workflow_audit])
      assert Enum.any?(findings, &(&1.type == "wrong_sha_pin" and &1.severity == "info"))

      {:ok, catalogue} = RsrCriteria.load(@ssot)
      {:ok, sc} = RsrConformance.score(catalogue, tmp)
      assert Enum.find(sc.results, &(&1.id == "4.1.3")).verdict == :pass
    end

    test "a clean tree passes the delegated language bans", %{tmp_dir: tmp} do
      mk!(tmp, "README.adoc")
      {:ok, catalogue} = RsrCriteria.load(@ssot)
      {:ok, sc} = RsrConformance.score(catalogue, tmp)
      verdicts = Map.new(sc.results, &{&1.id, &1.verdict})
      # no banned files -> the scanner emits nothing -> bans pass
      assert verdicts["5.1.1"] == :pass
      assert verdicts["5.1.2"] == :pass
      assert verdicts["5.1.5"] == :pass
    end
  end

  describe "self-application smoke" do
    test "scoring the hypatia repo itself returns a scorecard without raising" do
      {:ok, catalogue} = RsrCriteria.load(@ssot)
      repo_root = Path.expand("../..", __DIR__)

      assert {:ok, %Scorecard{} = sc} = RsrConformance.score(catalogue, repo_root)
      # hypatia carries its descriptiles as chora-deed clauses (A2ML retired
      # 2026-11-14) and has no descriptiles/ directory, which 3.1.1 still names:
      # the oracle must report that honestly rather than crash or invent a pass.
      verdicts = Map.new(sc.results, &{&1.id, &1.verdict})
      assert verdicts["3.1.1"] == :pass
      assert verdicts["3.2.1"] == :pass
      assert sc.provisional == true
    end
  end
end
