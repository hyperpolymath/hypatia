# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.RsrAttestationTest do
  use ExUnit.Case, async: true

  alias Hypatia.RsrAttestation
  alias Hypatia.Rules.RsrConformance
  alias Hypatia.Rules.RsrCriteria

  @moduletag :tmp_dir

  # 2.1.1 is detected; 7.1.1 is flag-only (its catalogue detect names a rule,
  # but it is decided by a person); 7.2.1 is manual and gold; 10.1.2 is manual
  # and rhodium; 9.9.9 is manual with no evidence to bind to.
  @catalogue """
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
  ]

  [[category]]
  id = 7
  key = "licensing"
  name = "Licensing"
  weight = 10
  criteria = [
    { id = "7.1.1", name = "licence-classified", desc = "Licence classified", tier = "bronze", gate = "universal", detect = "cicd_rules/license_finding", template_ref = "LICENSE" },
    { id = "7.2.1", name = "dco", desc = "DCO or CLA", tier = "gold", gate = "universal", detect = "manual", template_ref = "CONTRIBUTING.md" },
    { id = "10.1.2", name = "succession", desc = "Succession plan", tier = "rhodium", gate = "universal", detect = "manual", template_ref = "GOVERNANCE.adoc" },
    { id = "9.9.9", name = "no-evidence", desc = "Nothing to bind", tier = "rhodium", gate = "universal", detect = "manual", template_ref = "-" },
  ]
  """

  @spdx ";; SPDX-License-Identifier: MPL-2.0\n"

  @authority %{repository: "example/demo", reviewer: "owner"}
  @now ~U[2027-01-15 00:00:00Z]

  defp catalogue do
    {:ok, cat} = RsrCriteria.load_text(@catalogue)
    cat
  end

  defp criterion(id), do: Enum.find(catalogue().criteria, &(&1.id == id))

  defp tree(tmp) do
    File.write!(Path.join(tmp, "README.adoc"), "= Demo\n")
    File.write!(Path.join(tmp, "LICENSE"), "MPL-2.0 text\n")
    File.mkdir_p!(Path.join(tmp, "LICENSES"))
    File.write!(Path.join(tmp, "LICENSES/MPL-2.0.txt"), "full text\n")
    File.mkdir_p!(Path.join(tmp, ".github"))
    File.write!(Path.join(tmp, ".github/CONTRIBUTING.md"), "Sign off with -s.\n")
    tmp
  end

  defp attestation(id, tmp, overrides \\ %{}) do
    c = criterion(id)

    Map.merge(
      %{
        "criterion-id" => id,
        "verdict" => "pass",
        "repository" => "example/demo",
        "reviewer" => "owner",
        "criterion-sha256" => RsrAttestation.criterion_digest(c),
        "evidence-sha256" => RsrAttestation.evidence_digest(c, tmp),
        "reason" => "Reviewed.",
        "issued-at" => "2027-01-01T00:00:00Z",
        "expires-at" => "2027-06-30T00:00:00Z"
      },
      overrides
    )
  end

  defp deed(attestations) do
    body =
      Enum.map_join(attestations, "\n", fn a ->
        "  (attestation " <> Enum.map_join(a, " ", fn {k, v} -> ~s(:#{k} "#{v}") end) <> ")"
      end)

    """
    ;; SPDX-License-Identifier: MPL-2.0
    (praxis-deed :schema-version "1.0.0" :canonical-name "rsr-attestations"
    #{body})
    """
  end

  defp decide(attestations, tmp, authority \\ @authority, now \\ @now) do
    detected = Map.new(catalogue().criteria, &{&1.id, :unverified}) |> Map.put("2.1.1", :pass)
    RsrAttestation.decide(attestations, catalogue().criteria, detected, tmp, authority, now)
  end

  describe "load/1" do
    test "reads every attestation of a well-formed deed", %{tmp_dir: tmp} do
      tree(tmp)
      path = Path.join(tmp, "a.deed")
      File.write!(path, deed([attestation("7.1.1", tmp), attestation("7.2.1", tmp)]))

      assert {:ok, [%{"criterion-id" => "7.1.1"}, %{"criterion-id" => "7.2.1"}]} =
               RsrAttestation.load(path)
    end

    test "one malformed attestation rejects the whole deed", %{tmp_dir: tmp} do
      tree(tmp)
      path = Path.join(tmp, "a.deed")
      good = attestation("7.1.1", tmp)

      for bad <- [
            Map.delete(attestation("7.2.1", tmp), "reason"),
            Map.put(attestation("7.2.1", tmp), "extra", "x"),
            Map.put(attestation("7.2.1", tmp), "verdict", "partial"),
            Map.put(attestation("7.2.1", tmp), "evidence-sha256", "ABC"),
            Map.put(attestation("7.2.1", tmp), "reviewer", " ")
          ] do
        File.write!(path, deed([good, bad]))
        assert {:error, _} = RsrAttestation.load(path)
      end
    end

    test "refuses another profile, a repeated profile field or an oversized file", %{
      tmp_dir: tmp
    } do
      path = Path.join(tmp, "a.deed")

      File.write!(
        path,
        @spdx <> ~s|(praxis-deed :schema-version "1.0.0" :canonical-name "other")|
      )

      assert {:error, _} = RsrAttestation.load(path)

      File.write!(
        path,
        @spdx <>
          ~s|(praxis-deed :schema-version "1.0.0" :canonical-name "rsr-attestations" :canonical-name "rsr-attestations")|
      )

      assert {:error, _} = RsrAttestation.load(path)

      File.write!(path, String.duplicate(" ", RsrAttestation.max_size() + 1))
      assert {:error, _} = RsrAttestation.load(path)
    end
  end

  describe "evidence_paths/1" do
    test "includes supported alternative locations and splits template lists" do
      paths = fn id, ref ->
        RsrAttestation.evidence_paths(%RsrCriteria.Criterion{id: id, template_ref: ref})
      end

      assert paths.("7.2.1", "CONTRIBUTING.md") ==
               ["CONTRIBUTING.md", ".github/CONTRIBUTING.md"]

      assert paths.("10.1.1", "GOVERNANCE.adoc") == [
               "GOVERNANCE.adoc",
               "docs/GOVERNANCE.adoc",
               ".github/GOVERNANCE.md",
               "0-canon/GOVERNANCE.adoc"
             ]

      assert paths.("10.1.2", "MAINTAINERS.adoc") ==
               ["MAINTAINERS.adoc", "docs/MAINTAINERS.adoc", "3-practice/MAINTAINERS.adoc"]

      assert paths.("2.1.9", "FUNDING.yml") == ["FUNDING.yml", ".github/FUNDING.yml"]
      assert paths.("2.1.10", ".gitignore, .gitattributes") == [".gitignore", ".gitattributes"]
      assert paths.("9.9.9", "-") == []
    end
  end

  describe "decide/6" do
    test "accepts a current, bound attestation from the supplied authority", %{tmp_dir: tmp} do
      tree(tmp)

      assert {%{"7.1.1" => :pass, "7.2.1" => :fail}, []} =
               decide(
                 [attestation("7.1.1", tmp), attestation("7.2.1", tmp, %{"verdict" => "fail"})],
                 tmp
               )
    end

    test "without an authority nothing counts, and each is reported", %{tmp_dir: tmp} do
      tree(tmp)
      assert {%{}, [{"7.1.1", why}]} = decide([attestation("7.1.1", tmp)], tmp, nil)
      assert why =~ "no attestation authority"
    end

    test "ignores the wrong repository or reviewer", %{tmp_dir: tmp} do
      tree(tmp)

      for over <- [%{"repository" => "example/other"}, %{"reviewer" => "someone-else"}] do
        assert {%{}, [_]} = decide([attestation("7.1.1", tmp, over)], tmp)
      end
    end

    test "a detected criterion cannot be attested, even by the owner", %{tmp_dir: tmp} do
      tree(tmp)
      assert {%{}, [{"2.1.1", why}]} = decide([attestation("2.1.1", tmp)], tmp)
      assert why =~ "not attestable"
    end

    test "a detector's verdict wins over an attestation", %{tmp_dir: tmp} do
      tree(tmp)
      detected = %{"7.2.1" => :fail}

      assert {%{}, [{"7.2.1", why}]} =
               RsrAttestation.decide(
                 [attestation("7.2.1", tmp)],
                 catalogue().criteria,
                 detected,
                 tmp,
                 @authority,
                 @now
               )

      assert why =~ "detector wins"
    end

    test "changed evidence or a changed criterion lapses it", %{tmp_dir: tmp} do
      tree(tmp)
      a = attestation("7.1.1", tmp)
      File.write!(Path.join(tmp, "LICENSES/MIT.txt"), "added\n")
      assert {%{}, [{"7.1.1", "the evidence has changed"}]} = decide([a], tmp)

      b = attestation("7.2.1", tmp, %{"criterion-sha256" => String.duplicate("0", 64)})
      assert {%{}, [{"7.2.1", "the criterion has changed"}]} = decide([b], tmp)
    end

    test "evidence is bound to content, not timestamps or unrelated files", %{tmp_dir: tmp} do
      tree(tmp)
      a = attestation("7.1.1", tmp)
      File.write!(Path.join(tmp, "README.adoc"), "= Changed\n")
      File.touch!(Path.join(tmp, "LICENSE"), {{2030, 1, 1}, {0, 0, 0}})
      assert {%{"7.1.1" => :pass}, []} = decide([a], tmp)
    end

    test "evidence at a supported alternative location is bound", %{tmp_dir: tmp} do
      # The catalogue names CONTRIBUTING.md; the tree's policy is the
      # .github/ alternative the detectors accept. Editing it must lapse
      # the attestation, not leave a stale pass bound to an absent file.
      tree(tmp)
      a = attestation("7.2.1", tmp)
      File.write!(Path.join(tmp, ".github/CONTRIBUTING.md"), "No sign-off needed.
")
      assert {%{}, [{"7.2.1", "the evidence has changed"}]} = decide([a], tmp)

      # Adding the root file afterwards is a change too: absent is bound.
      b = attestation("7.2.1", tmp)
      File.write!(Path.join(tmp, "CONTRIBUTING.md"), "Sign off with -s.
")
      assert {%{}, [{"7.2.1", "the evidence has changed"}]} = decide([b], tmp)
    end

    test "an absent evidence file is part of the digest", %{tmp_dir: tmp} do
      tree(tmp)
      a = attestation("7.2.1", tmp)
      File.rm!(Path.join(tmp, ".github/CONTRIBUTING.md"))
      assert {%{}, [{"7.2.1", "the evidence has changed"}]} = decide([a], tmp)
    end

    test "intervals: start inclusive, expiry exclusive, at most 366 days", %{tmp_dir: tmp} do
      tree(tmp)
      a = attestation("7.1.1", tmp)
      assert {%{"7.1.1" => :pass}, []} = decide([a], tmp, @authority, ~U[2027-01-01 00:00:00Z])

      assert {%{}, [{_, "not yet valid"}]} =
               decide([a], tmp, @authority, ~U[2026-12-31 23:59:59Z])

      assert {%{}, [{_, "expired"}]} = decide([a], tmp, @authority, ~U[2027-06-30 00:00:00Z])

      long = attestation("7.1.1", tmp, %{"expires-at" => "2028-01-03T00:00:00Z"})
      assert {%{}, [{_, why}]} = decide([long], tmp)
      assert why =~ "invalid interval"

      offset = attestation("7.1.1", tmp, %{"issued-at" => "2027-01-01T00:00:00+00:00"})
      assert {%{}, [{_, _}]} = decide([offset], tmp)
    end

    test "an interval over 366 days by less than a day is invalid", %{tmp_dir: tmp} do
      tree(tmp)

      exact = attestation("7.1.1", tmp, %{"expires-at" => "2028-01-02T00:00:00Z"})
      assert {%{"7.1.1" => :pass}, []} = decide([exact], tmp)

      for expires <- [
            "2028-01-02T00:00:01Z",
            "2028-01-02T00:00:00.000001Z",
            "2028-01-02T23:59:59Z"
          ] do
        over = attestation("7.1.1", tmp, %{"expires-at" => expires})
        assert {%{}, [{_, why}]} = decide([over], tmp)
        assert why =~ "invalid interval"
      end
    end

    test "a criterion attested twice counts neither", %{tmp_dir: tmp} do
      tree(tmp)
      a = attestation("7.1.1", tmp)
      assert {%{}, [{_, "attested more than once"}, _]} = decide([a, a], tmp)
    end

    test "a criterion with no evidence to bind to cannot be attested", %{tmp_dir: tmp} do
      tree(tmp)

      a =
        attestation("9.9.9", tmp, %{"evidence-sha256" => String.duplicate("a", 64)})

      assert {%{}, [{"9.9.9", why}]} = decide([a], tmp)
      assert why =~ "no evidence"
    end
  end

  describe "scoring with attestations" do
    test "an accepted attestation is marked attested and makes coverage firm through gold",
         %{tmp_dir: tmp} do
      tree(tmp)

      {:ok, before} = RsrConformance.score(catalogue(), tmp)
      assert before.firm_through == "none"

      {:ok, sc} =
        RsrConformance.score(catalogue(), tmp,
          attestations: [attestation("7.1.1", tmp), attestation("7.2.1", tmp)],
          attestation_authority: @authority,
          now: @now
        )

      by_id = Map.new(sc.results, &{&1.id, &1})
      assert by_id["7.1.1"].verdict == :pass and by_id["7.1.1"].basis == :attested
      assert by_id["2.1.1"].basis == :detected
      # 10.1.2 and 9.9.9 are rhodium and unverified: provisional overall, but
      # firm through gold, which is all a Gold claim needs.
      assert sc.provisional
      assert sc.firm_through == "gold"
      assert sc.tier == "gold"
      assert RsrConformance.to_deed(sc) =~ ~s|:id "7.1.1"| <> " :name"
      assert RsrConformance.to_deed(sc) =~ ":verdict pass :basis attested)"
    end

    test "an attestation offered without authority changes no verdict", %{tmp_dir: tmp} do
      tree(tmp)

      {:ok, sc} =
        RsrConformance.score(catalogue(), tmp,
          attestations: [attestation("7.1.1", tmp)],
          now: @now
        )

      assert Enum.find(sc.results, &(&1.id == "7.1.1")).verdict == :unverified
      assert [{"7.1.1", _}] = sc.attestations_ignored
      refute RsrConformance.to_deed(sc) =~ ":basis"
    end
  end
end
