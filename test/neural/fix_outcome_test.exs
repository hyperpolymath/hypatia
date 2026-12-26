# SPDX-License-Identifier: MPL-2.0
# Controlled inputs: they test the learner, and are no evidence about any recipe.

defmodule Hypatia.Neural.FixOutcomeTest do
  use ExUnit.Case, async: true

  alias Hypatia.Neural.{FixOutcome, RadialNeuralNetwork}

  defp finding(ext, i, overrides \\ %{}) do
    Map.merge(
      %{
        "recipe_id" => "recipe-tmp",
        "category" => "PathTraversal",
        "severity" => "Medium",
        "description" => "Hardcoded temporary path without mktemp in scripts/job#{i}#{ext}"
      },
      overrides
    )
  end

  # The fix holds in shell files and never in workflow files.
  defp examples do
    for(i <- 1..150, do: {finding(".sh", i), rem(i, 25) != 0}) ++
      for i <- 1..150, do: {finding(".yml", i), false}
  end

  test "it learns a difference that one confidence per recipe cannot express" do
    head = FixOutcome.train(examples())
    assert head.trained
    shell = FixOutcome.predict(head, finding(".sh", 999))
    workflow = FixOutcome.predict(head, finding(".yml", 999))
    assert_in_delta shell.probability, 0.96, 0.03
    assert workflow.probability < 0.05
    refute shell.is_novel or workflow.is_novel
  end

  test "a recipe without outcomes is novel" do
    head = FixOutcome.train(examples())
    assert FixOutcome.predict(head, finding(".sh", 1, %{"recipe_id" => "recipe-new"})).is_novel
    assert FixOutcome.predict(head, %{}).is_novel
  end

  test "outcomes of one single kind of finding make every other finding novel" do
    one = finding(".sh", 1)
    head = FixOutcome.train(List.duplicate({one, true}, 380) ++ List.duplicate({one, false}, 20))
    assert %{is_novel: false, probability: p} = FixOutcome.predict(head, one)
    assert_in_delta p, 0.95, 0.01
    assert %{is_novel: true} = FixOutcome.predict(head, finding(".yml", 1))
  end

  test "the same examples in any order give the same network" do
    a = FixOutcome.train(examples())
    b = examples() |> Enum.reverse() |> FixOutcome.train()
    assert a == b
  end

  test "too few outcomes, or outcomes of one kind, leave it untrained with a reason" do
    few = FixOutcome.train(Enum.take(examples(), 50))
    refute few.trained
    assert {:insufficient_outcomes, %{rows: 50}} = few.reason

    refute FixOutcome.train(for i <- 1..500, do: {finding(".sh", i), true}).trained
    refute FixOutcome.train([]).trained
  end

  test "the store gives rescan truth only, and never a held-out row" do
    root = Path.join(System.tmp_dir!(), "fix-outcome-#{System.unique_integer([:positive])}")
    on_exit(fn -> File.rm_rf!(root) end)
    File.mkdir_p!(Path.join(root, "replay"))
    File.mkdir_p!(Path.join(root, "outcomes"))

    jsonl = fn rows -> Enum.map(rows, &[Jason.encode!(&1), "\n"]) end
    row = fn extra -> Map.merge(finding(".sh", 1), extra) end

    File.write!(
      Path.join(root, "replay/a.jsonl"),
      jsonl.([
        row.(%{"verdict" => "verified", "part" => "train"}),
        row.(%{"verdict" => "no_op", "part" => "train"}),
        row.(%{"verdict" => "verified", "part" => "held_out"}),
        row.(%{"verdict" => "verified", "part" => "near_copy"}),
        row.(%{"verdict" => "unjudged", "part" => "train"})
      ])
    )

    File.write!(
      Path.join(root, "outcomes/a.jsonl"),
      jsonl.([
        # An exit code is not an outcome.
        row.(%{"outcome" => "success"}),
        row.(%{"outcome" => "success", "verification" => "verified"}),
        row.(%{"outcome" => "false_positive", "verification" => "still_present"}),
        # Counted by the symbolic learners, but no rescan observed them.
        row.(%{"outcome" => "failure", "verification" => "failed"}),
        row.(%{"outcome" => "failure", "verification" => "incomplete"}),
        row.(%{
          "outcome" => "false_positive",
          "verification" => "rollback_requested",
          "caused_by" => "batch_rollback",
          "batch_id" => "b1"
        }),
        %{"recipe_id" => "recipe-tmp", "outcome" => "success", "verification" => "verified"}
      ])
    )

    assert root |> FixOutcome.training_examples() |> Enum.map(&elem(&1, 1)) ==
             [true, false, true, false]
  end

  test "the file is read out of the description" do
    file = &FixOutcome.file(%{"description" => &1})
    assert file.("3 HTTP (non-HTTPS) URLs in docs/a b.md") == ""
    assert file.("3 HTTP (non-HTTPS) URLs in docs/ab.md") == "docs/ab.md"

    assert file.("Path in .github/workflows/x.yml (embedded Shell input at y)") ==
             ".github/workflows/x.yml"

    assert file.("no file here") == ""
  end

  describe "code_context/2" do
    @description "Hardcoded /tmp/ path without mktemp in a.sh"

    test "it says what surrounds the marker, whatever the category" do
      context = FixOutcome.code_context("x=\"/tmp/name\"\n# see /tmp/$APP\n", @description)
      assert context["after_letter"] == 0.5
      assert context["after_expansion"] == 0.5
      assert context["before_quote"] == 0.5
      assert context["on_comment"] == 0.5
    end

    test "a word with a sign goes before a plain word, and no marker is no context" do
      assert %{"after_sign" => 1.0} =
               FixOutcome.code_context(
                 "path\nString.to_atom(x)",
                 "2 path String.to_atom calls in a.ex"
               )

      assert FixOutcome.code_context("nothing", "Hardcoded secret in a.sh") == nil
      assert FixOutcome.code_context(nil, "x") == nil
    end

    test "the head uses it" do
      of = fn text -> FixOutcome.code_context(text, @description) end

      examples =
        for i <- 1..150, {text, held} <- [{"/tmp/name", true}, {"/tmp/$APP", false}] do
          {finding(".sh", i, %{"code_context" => of.(text)}), held}
        end

      head = FixOutcome.train(examples)
      p = &FixOutcome.predict(head, finding(".sh", 7, %{"code_context" => of.(&1)})).probability
      assert p.("/tmp/other") > 0.95
      assert p.("/tmp/$OTHER") < 0.05
    end
  end

  test "the same outcomes do not train twice" do
    root = Path.join(System.tmp_dir!(), "fix-outcome-#{System.unique_integer([:positive])}")
    on_exit(fn -> File.rm_rf!(root) end)
    File.mkdir_p!(Path.join(root, "replay"))

    write = fn examples ->
      rows =
        for {finding, held} <- examples,
            do: Map.put(finding, "verdict", if(held, do: "verified", else: "no_op"))

      File.write!(Path.join(root, "replay/a.jsonl"), Enum.map(rows, &[Jason.encode!(&1), "\n"]))
    end

    write.(examples())
    head = FixOutcome.train_from_store(root)
    assert head.trained
    marked = %{head | reason: :kept}
    assert FixOutcome.train_from_store(root, marked) == marked
    write.([{finding(".sh", 1000), false} | examples()])
    assert FixOutcome.train_from_store(root, marked).reason == nil
  end

  test "a logistic fit gives the share of yes, which the squashed regression cannot" do
    examples = [{[0.0, 0.0], 90, 100}, {[5.0, 5.0], 5, 100}]

    network =
      RadialNeuralNetwork.train_outcomes(RadialNeuralNetwork.init(), examples, ridge: 0.001)

    assert_in_delta RadialNeuralNetwork.probability(network, [0.0, 0.0]), 0.9, 0.01
    assert_in_delta RadialNeuralNetwork.probability(network, [5.0, 5.0]), 0.05, 0.01
  end
end
