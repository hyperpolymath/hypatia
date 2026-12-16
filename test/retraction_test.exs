# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.RetractionTest do
  @moduledoc """
  HYP-01: quarantine is retraction.

  The specification is residual-evidence-types' Revision.agda
  (`survives-retraction`, `survives-dependent`), transcribed in
  `src/Hypatia/ABI/Retraction.idr`; the Idris positive control
  `tests/accept/IndependentTokenSurvives.idr` and expected rejection
  `tests/reject/RetractedSupportSurvives.idr` are the same cases run here
  through the runtime mirror.
  """

  # Quarantine is a named GenServer shared by the whole suite.
  use ExUnit.Case, async: false

  alias Hypatia.Safety.Quarantine
  alias Hypatia.Verdict
  alias Hypatia.Verdict.Retraction

  defp finding(rules, opts \\ []) do
    %{
      rule_module: "code_safety",
      type: "x",
      file: "src/a.rs",
      line: 3,
      severity: "high",
      reason: "r",
      action: "flag",
      evidence:
        Enum.map(rules, fn rule ->
          %{
            rule: rule,
            rule_version: Verdict.rule_version(),
            span: %{file: "src/a.rs", start_line: 3, end_line: 3},
            observations: 1
          }
          |> then(&if(bot = opts[:bot], do: Map.put(&1, :bot, bot), else: &1))
        end)
    }
    |> Verdict.annotate()
  end

  describe "Retraction.retract/2 (pure)" do
    test "a finding resting only on the retracted rule is retracted (RetractedSupportSurvives)" do
      f = finding(["code_safety/rule_a"])

      assert {[], [gone]} = Retraction.retract([f], [{:rule, "code_safety/rule_a"}])
      assert gone.retracted_by == ["rule:code_safety/rule_a"]
      # The original evidence is kept for audit, not erased.
      assert gone.evidence == f.evidence
    end

    test "a finding corroborated by another rule survives through it (IndependentTokenSurvives)" do
      f = finding(["code_safety/rule_a", "code_safety/rule_b"])

      assert {[kept], []} = Retraction.retract([f], [{:rule, "code_safety/rule_a"}])
      assert [%{rule: "code_safety/rule_b"}] = kept.evidence
      assert [%{rule: "code_safety/rule_a"}] = kept.retracted_evidence
      assert kept.level == "epi"
    end

    test "negative control: a finding that does not rest on the retracted rule is untouched" do
      f = finding(["code_safety/rule_b"])
      assert {[^f], []} = Retraction.retract([f], [{:rule, "code_safety/rule_a"}])
    end

    test "a token rests on its bot as well as its rule" do
      f = finding(["code_safety/rule_a"], bot: "panicbot")

      assert {[], [gone]} = Retraction.retract([f], [{:bot, "panicbot"}])
      assert gone.retracted_by == ["bot:panicbot"]

      assert {[^f], []} = Retraction.retract([f], [{:bot, "rhodibot"}])
    end

    test "a confirming re-check survives the quarantine of the rule that flagged it" do
      sound =
        finding(["code_safety/sorry"])
        |> Map.put(:support, %{
          kind: "mechanical",
          prover: "lean4",
          prover_version: "4.30.0",
          target: "t.lean",
          target_sha256: String.duplicate("a", 64),
          artefact_sha256: String.duplicate("b", 64),
          result: "confirms"
        })
        |> Verdict.annotate()

      assert sound.level == "sound"

      assert {[kept], []} = Retraction.retract([sound], [{:rule, "code_safety/sorry"}])
      assert kept.evidence == []
      assert kept.level == "sound"

      # ...but not the quarantine of its prover: then nothing supports it.
      assert {[], [gone]} =
               Retraction.retract([sound], [{:rule, "code_safety/sorry"}, {:prover, "lean4"}])

      assert Enum.sort(gone.retracted_by) == ["prover:lean4", "rule:code_safety/sorry"]

      # A retracted prover with a surviving rule leaves a pattern match, at epi.
      assert {[epi], []} = Retraction.retract([sound], [{:prover, "lean4"}])
      assert epi.support == %{kind: "pattern"}
      assert epi.level == "epi"
      assert epi.retracted_support.kind == "mechanical"
    end

    test "a refuting re-check never supported the finding, so its prover is never named" do
      refuted =
        finding(["code_safety/sorry"])
        |> Map.put(:support, %{
          kind: "mechanical",
          prover: "lean4",
          prover_version: "4.30.0",
          target: "t.lean",
          target_sha256: String.duplicate("a", 64),
          artefact_sha256: String.duplicate("b", 64),
          result: "refutes"
        })
        |> Verdict.annotate()

      assert refuted.level == "epi"

      # Rule and prover both retracted: the finding rested only on the rule.
      assert {[], [gone]} =
               Retraction.retract([refuted], [{:rule, "code_safety/sorry"}, {:prover, "lean4"}])

      assert gone.retracted_by == ["rule:code_safety/sorry"]

      # Only the prover retracted: nothing the finding rested on is gone.
      assert {[^refuted], []} = Retraction.retract([refuted], [{:prover, "lean4"}])
    end

    test "retracted_by is JSON-encodable" do
      assert {[], [gone]} =
               Retraction.retract([finding(["code_safety/rule_a"])], [
                 {:rule, "code_safety/rule_a"}
               ])

      assert {:ok, _} = Jason.encode(gone)
    end

    test "quarantine keys parse to the assumptions they retract" do
      assert Retraction.parse("rule:code_safety/sorry") == {:rule, "code_safety/sorry"}
      assert Retraction.parse("prover:lean4") == {:prover, "lean4"}
      assert Retraction.parse("rhodibot") == {:bot, "rhodibot"}
      assert Retraction.name({:rule, "code_safety/sorry"}) == "rule:code_safety/sorry"
    end
  end

  describe "Quarantine.retract_dependents/1" do
    setup do
      key = "rule:code_safety/retraction_test_#{System.unique_integer([:positive])}"
      on_exit(fn -> Quarantine.release(key) end)
      {:ok, key: key, rule: String.replace_prefix(key, "rule:", "")}
    end

    test "quarantining a rule retracts the findings that rested only on it", %{
      key: key,
      rule: rule
    } do
      only = finding([rule])
      both = finding([rule, "code_safety/other"])
      other = finding(["code_safety/other"])

      # Before the quarantine, nothing is retracted.
      assert {kept, []} = Quarantine.retract_dependents([only, both, other])
      assert length(kept) == 3

      Quarantine.quarantine(key, :hard, "retraction test")
      # quarantine/3 is a cast; a call orders after it.
      assert Map.has_key?(Quarantine.list_quarantined(), key)

      assert {kept, [gone]} = Quarantine.retract_dependents([only, both, other])
      assert gone.retracted_by == [key]
      assert length(kept) == 2
      assert Enum.all?(kept, &(&1.level == "epi"))

      # Release restores the support: nothing is retracted any more.
      Quarantine.release(key)
      refute Map.has_key?(Quarantine.list_quarantined(), key)
      assert {_, []} = Quarantine.retract_dependents([only, both, other])
    end

    test "a soft quarantine retracts too", %{key: key, rule: rule} do
      Quarantine.quarantine(key, :soft, "high false-positive rate")
      assert Map.has_key?(Quarantine.list_quarantined(), key)
      assert {[], [_]} = Quarantine.retract_dependents([finding([rule])])
    end
  end

  describe "E0-32: outcome rows as support" do
    defp outcome_finding(claim, rows) do
      base = finding(List.duplicate("code_safety/rule_a", length(rows)))

      evidence =
        Enum.zip_with(base.evidence, rows, fn token, row ->
          Map.put(token, :outcomes, [row])
        end)

      base
      |> Map.put(:evidence, evidence)
      |> Map.put(:claim, claim)
    end

    test "(a) outcome keys parse and name back; a bare name is still a bot" do
      assert Retraction.parse("outcome:row-1") == {:outcome, "row-1"}
      assert Retraction.name({:outcome, "row-1"}) == "outcome:row-1"
      assert Retraction.parse("rhodibot") == {:bot, "rhodibot"}
      assert Retraction.parse("bot:rhodibot") == {:bot, "rhodibot"}
    end

    test "(b) an :any finding keeps its surviving row tokens, level re-derived" do
      f = outcome_finding(:any, ["row-1", "row-2", "row-3"])

      assert {[kept], []} = Retraction.retract([f], [{:outcome, "row-2"}])
      assert length(kept.evidence) == 2
      assert kept.level == Verdict.level(kept.support, kept.evidence)
      assert [%{outcomes: ["row-2"]}] = kept.retracted_evidence
    end

    test "(c) a :threshold finding is retracted whole when any cited row goes" do
      f = outcome_finding(:threshold, ["row-1", "row-2", "row-3"])

      assert {[], [gone]} = Retraction.retract([f], [{:outcome, "row-2"}])
      assert gone.retracted_by == ["outcome:row-2"]
      # Not kept with fewer tokens; original evidence kept for audit.
      assert gone.evidence == f.evidence
    end

    test "(d) a :threshold outcome_set survives only while its digest is current" do
      token = %{
        rule: "code_safety/rule_a",
        outcome_set: %{recipe_id: "recipe-x", digest: "digest-1"}
      }

      f =
        finding(["code_safety/rule_a"])
        |> Map.put(:evidence, [token])
        |> Map.put(:claim, :threshold)

      current = %{digest_of: fn "recipe-x" -> "digest-1" end}
      assert {[^f], []} = Retraction.retract([f], [], current)

      stale = %{digest_of: fn "recipe-x" -> "digest-2" end}
      assert {[], [gone]} = Retraction.retract([f], [], stale)
      assert gone.retracted_by == ["outcome_set:recipe-x"]

      # No predicate: the set cannot be verified, so it is not kept on trust.
      assert {[], [_gone]} = Retraction.retract([f], [])
    end

    test "(e) no :claim and no :outcomes behaves as before" do
      f = finding(["code_safety/rule_a", "code_safety/rule_b"])
      refute Map.has_key?(f, :claim)

      assert {[^f], []} = Retraction.retract([f], [{:outcome, "row-1"}])

      assert {[kept], []} = Retraction.retract([f], [{:rule, "code_safety/rule_a"}])
      assert [%{rule: "code_safety/rule_b"}] = kept.evidence
      assert kept.level == "epi"
    end
  end

  describe "E0-07: withdrawal retracts dependents" do
    setup do
      root =
        System.tmp_dir!()
        |> Path.join("hypatia_e0_07_retraction_#{:erlang.unique_integer([:positive])}")

      File.mkdir_p!(Path.join(root, "outcomes"))

      rows =
        for n <- 1..2 do
          %{
            "event_id" => "e0-07-retraction-row-#{n}",
            "recipe_id" => "recipe-e0-07-retraction",
            "repo" => "repo-a",
            "outcome" => "success",
            "verification" => "verified"
          }
        end

      File.write!(
        Path.join([root, "outcomes", "2026-01.jsonl"]),
        Enum.map_join(rows, "\n", &Jason.encode!/1) <> "\n"
      )

      on_exit(fn -> File.rm_rf!(root) end)
      %{root: root}
    end

    defp citing_finding(row) do
      base = finding(["code_safety/rule_a"])
      evidence = Enum.map(base.evidence, &Map.put(&1, :outcomes, [row]))
      Map.put(base, :evidence, evidence)
    end

    test "retracted_assumptions includes the withdrawn row; retract_dependents " <>
           "retracts a finding citing it and keeps one citing another",
         %{root: root} do
      cites_withdrawn = citing_finding("e0-07-retraction-row-1")
      cites_other = citing_finding("e0-07-retraction-row-2")

      # Before the withdrawal, nothing is retracted.
      assert {kept, []} =
               Quarantine.retract_dependents([cites_withdrawn, cites_other], root)

      assert length(kept) == 2

      refute MapSet.member?(
               Quarantine.retracted_assumptions(root),
               {:outcome, "e0-07-retraction-row-1"}
             )

      assert {:ok, %{status: :withdrawn}} =
               Hypatia.OutcomeTracker.withdraw_outcome(
                 "e0-07-retraction-row-1",
                 "recorded_in_error",
                 "Jonathan",
                 data_root: root
               )

      assert MapSet.member?(
               Quarantine.retracted_assumptions(root),
               {:outcome, "e0-07-retraction-row-1"}
             )

      assert {[kept], [gone]} =
               Quarantine.retract_dependents([cites_withdrawn, cites_other], root)

      assert gone.retracted_by == ["outcome:e0-07-retraction-row-1"]
      assert kept.evidence |> hd() |> Map.get(:outcomes) == ["e0-07-retraction-row-2"]
    end

    test "the withdrawal path itself calls retract_dependents on the findings given",
         %{root: root} do
      cites_withdrawn = citing_finding("e0-07-retraction-row-1")
      cites_other = citing_finding("e0-07-retraction-row-2")

      assert {:ok, result} =
               Hypatia.OutcomeTracker.withdraw_outcome(
                 "e0-07-retraction-row-1",
                 "duplicate",
                 "Jonathan",
                 data_root: root,
                 findings: [cites_withdrawn, cites_other]
               )

      assert result.status == :withdrawn
      assert [gone] = result.retracted
      assert gone.retracted_by == ["outcome:e0-07-retraction-row-1"]
      assert length(result.kept) == 1
    end
  end
end
