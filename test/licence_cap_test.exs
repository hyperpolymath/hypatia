# SPDX-License-Identifier: MPL-2.0
defmodule Hypatia.LicenceCapTest do
  # Owner directive 2026-06-02: licence/SPDX findings are flag-only. They never
  # route to auto-execution, whatever their confidence or the kind of match.
  # Before this test the cap was by recipe id only (fix-ownership-policy.json),
  # so a recipe the generator made for MissingLicense or MissingSPDX was marked
  # auto_fixable and routed to :auto_execute at confidence 0.99 with an exact
  # match. The licence helpers in CicdRules had no caller.
  #
  # Not async: generate_recipe/2 writes into the test store's recipes directory.
  use ExUnit.Case, async: false

  alias Hypatia.{DispatchManifest, FleetDispatcher, RecipeGenerator, TriangleRouter}
  alias Hypatia.Rules.CicdRules

  @store Application.compile_env(:hypatia, :verisimdb_data_path)
  @recipes_dir Path.expand("../data/verisim/recipes", __DIR__)
  @policy Path.expand("../.machine_readable/fix-ownership-policy.json", __DIR__)

  @pattern %{
    "id" => "PA-test",
    "category" => "Test",
    "description" => "test finding",
    "routed_repo" => "test-repo",
    "file" => "x.sh",
    "match_kind" => "exact"
  }

  # The recipe the generator writes for `category`, read back from the store.
  defp generated(category) do
    dir = Path.join(Path.expand(@store), "recipes")
    File.mkdir_p!(dir)
    samples = [%{"id" => "PA-#{category}-sample", "severity" => "High", "description" => "x"}]

    {:ok, path} = RecipeGenerator.generate_recipe(category, samples)
    on_exit(fn -> File.rm(path) end)
    path |> File.read!() |> Jason.decode!()
  end

  describe "the canonical helpers in CicdRules" do
    test "the licence strategy is :report_only, never :review or :auto_execute" do
      assert CicdRules.license_finding_strategy() == :report_only
    end

    test "both spellings, license and licence, are licence-related, in any case" do
      for term <- ~w(licence_header_missing LICENCE Licence MissingLicence
                     MissingLicense LICENSE license_mismatch MissingSPDX spdx_double_suffix
                     recipe-fix-pmpl-drift AGPL palimpsest) do
        assert CicdRules.license_related_finding?(term), term
      end
    end

    test "other terms are not licence-related" do
      for term <- ["CommandInjection", "copyright_header", "reuse_lint", "", nil, :licence] do
        refute CicdRules.license_related_finding?(term), inspect(term)
      end
    end
  end

  describe "RecipeGenerator" do
    test "a licence/SPDX category is never auto_fixable; a mapped script still is" do
      refute RecipeGenerator.auto_fixable_category?("MissingLicense")
      refute RecipeGenerator.auto_fixable_category?("MissingSPDX")
      assert RecipeGenerator.auto_fixable_category?("CommandInjection")
      refute RecipeGenerator.auto_fixable_category?("NoScriptMapped")
      refute RecipeGenerator.auto_fixable_category?(nil)
    end

    for {category, id, script} <- [
          {"MissingLicense", "recipe-missinglicense", "fix-license-file.sh"},
          {"MissingSPDX", "recipe-missingspdx", "fix-missing-spdx.sh"}
        ] do
      test "the generated #{category} recipe is not auto_fixable" do
        recipe = generated(unquote(category))
        assert recipe["id"] == unquote(id)
        assert recipe["fix_script"] == unquote(script)
        assert recipe["auto_fixable"] == false
      end

      test "the generated #{category} recipe at 0.99 with an exact match is never :auto_execute" do
        recipe = unquote(category) |> generated() |> Map.put("confidence", 0.99)

        assert TriangleRouter.ownership_cap(recipe) == :flag_only
        assert TriangleRouter.recipe_strategy(recipe, "exact") == :report_only
        assert TriangleRouter.action_strategy(recipe, @pattern) == :report_only
        assert FleetDispatcher.eliminate_strategy(recipe, @pattern) == :report_only

        {:ok, [entry]} = DispatchManifest.compile([{:eliminate, recipe, @pattern}])

        assert {entry["strategy"], entry["auto_fixable"], entry["ownership_cap"]} ==
                 {"report_only", false, "flag_only"}
      end
    end
  end

  describe "the licence cap at the router" do
    @open %{"id" => "recipe-example-uncapped", "confidence" => 0.99, "auto_fixable" => true}

    test "an unlisted recipe whose id or category says licence is capped" do
      for recipe <- [
            %{"id" => "recipe-licence-header", "confidence" => 0.99},
            %{"id" => "recipe-x", "category" => "LicenceDrift", "confidence" => 0.99},
            %{"id" => "recipe-y", "target_categories" => ["SPDXMissing"], "confidence" => 0.99},
            %{"id" => "recipe-z", "fix_script" => "fix-license-file.sh", "confidence" => 0.99}
          ] do
        assert TriangleRouter.ownership_cap(recipe) == :flag_only, recipe["id"]
        assert TriangleRouter.recipe_strategy(recipe, "exact") == :report_only, recipe["id"]
      end
    end

    test "a licence-related finding is capped whatever recipe a match chose for it" do
      pattern = Map.put(@pattern, "category", "MissingLicence")

      assert TriangleRouter.ownership_cap(@open) == nil
      assert TriangleRouter.ownership_cap(@open, pattern) == :flag_only
      assert TriangleRouter.action_strategy(@open, pattern) == :report_only
      assert FleetDispatcher.eliminate_strategy(@open, pattern) == :report_only

      {:ok, [elim, subst]} =
        DispatchManifest.compile([{:eliminate, @open, pattern}, {:substitute, @open, pattern}])

      assert {elim["strategy"], elim["auto_fixable"], elim["ownership_cap"]} ==
               {"report_only", false, "flag_only"}

      assert {subst["strategy"], subst["ownership_cap"]} == {"report_only", "flag_only"}
    end

    test "a description that mentions a licence in passing is not read" do
      pattern = Map.put(@pattern, "description", "licence header present; unquoted variable")
      assert TriangleRouter.action_strategy(@open, pattern) == :auto_execute
    end

    test "licence_capped/2 lowers to :report_only for a licence subject, string or atom keys" do
      assert TriangleRouter.licence_capped(:auto_execute, %{rule_id: "spdx-missing"}) ==
               :report_only

      assert TriangleRouter.licence_capped(:review, %{"category" => "MissingLicence"}) ==
               :report_only

      assert TriangleRouter.licence_capped(:report_only, %{"rule_id" => "LICENSE"}) ==
               :report_only
    end

    test "licence_capped/2 leaves a non-licence subject unchanged" do
      for tier <- [:auto_execute, :review, :report_only] do
        assert TriangleRouter.licence_capped(tier, %{rule_id: "PA009"}) == tier
        assert TriangleRouter.licence_capped(tier, nil) == tier
      end
    end

    test "an uncapped, non-licence recipe still reaches :auto_execute at 0.99 exact" do
      assert TriangleRouter.recipe_strategy(@open, "exact") == :auto_execute
      assert TriangleRouter.action_strategy(@open, @pattern) == :auto_execute
    end
  end

  describe "shipped recipes are unchanged" do
    test "each shipped recipe has exactly the cap its policy group gives it" do
      policy = @policy |> File.read!() |> Jason.decode!()

      by_id =
        for {cap, key} <- [
              squabbler_owned: "squabbler_owned",
              report_to_owner: "report_to_owner",
              flag_only: "flag_only"
            ],
            ids <- Map.values(policy[key]["groups"]),
            id <- ids,
            into: %{},
            do: {id, cap}

      recipes =
        @recipes_dir
        |> File.ls!()
        |> Enum.filter(&(String.starts_with?(&1, "recipe-") and String.ends_with?(&1, ".json")))
        |> Enum.map(&(Path.join(@recipes_dir, &1) |> File.read!() |> Jason.decode!()))

      assert length(recipes) > 0

      for r <- recipes do
        assert TriangleRouter.ownership_cap(r) == Map.get(by_id, r["id"]), r["id"]
      end

      licence_ids = for r <- recipes, TriangleRouter.ownership_cap(r) == :flag_only, do: r["id"]

      assert Enum.sort(licence_ids) ==
               Enum.sort(policy["flag_only"]["groups"]["D_licence_and_spdx"])
    end
  end
end
