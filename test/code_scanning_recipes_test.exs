# SPDX-License-Identifier: MPL-2.0
#
# The code-scanning fix table: pattern identity, recipe lookup, the CSA001
# finding that carries both, and the invariant that every recipe in the table
# names a falsifier pair CodeQL can check (scripts/check-codeql-recipes.sh).

defmodule Hypatia.Rules.CodeScanningRecipesTest do
  use ExUnit.Case, async: true

  alias Hypatia.Rules.{CodeScanningAlerts, CodeScanningRecipes}

  doctest CodeScanningRecipes

  @repo_root Path.expand("..", __DIR__)

  describe "pattern_id/2" do
    test "keys an alert by tool slug and the verbatim rule id" do
      assert CodeScanningRecipes.pattern_id("CodeQL", "js/file-system-race") ==
               "CSA-codeql/js/file-system-race"

      assert CodeScanningRecipes.pattern_id("Some Tool (v2)", "X/Y") == "CSA-some-tool-v2/X/Y"
    end
  end

  describe "language_for_rule/1" do
    test "maps the CodeQL prefix to the recipe language" do
      assert CodeScanningRecipes.language_for_rule("js/http-to-file-access") == "javascript"
      assert CodeScanningRecipes.language_for_rule("rust/sql-injection") == "rust"
      assert CodeScanningRecipes.language_for_rule("actions/unpinned-tag") == "actions"
    end

    test "an unknown or missing prefix matches only language-agnostic recipes" do
      assert CodeScanningRecipes.language_for_rule("zz/thing") == "*"
      assert CodeScanningRecipes.language_for_rule("MaintainedID") == "*"
    end
  end

  describe "recipe_for/2" do
    test "finds the recipe for each CodeQL rule in the table" do
      assert %{"id" => "recipe-codeql-js-file-system-race"} =
               CodeScanningRecipes.recipe_for("CodeQL", "js/file-system-race")

      assert %{"id" => "recipe-codeql-js-http-to-file-access"} =
               CodeScanningRecipes.recipe_for("CodeQL", "js/http-to-file-access")
    end

    test "returns nil for a rule, or a tool, the table does not cover" do
      assert CodeScanningRecipes.recipe_for("CodeQL", "js/unknown-rule") == nil
      assert CodeScanningRecipes.recipe_for("Semgrep", "js/file-system-race") == nil
      assert CodeScanningRecipes.recipe_for(nil, "js/file-system-race") == nil
    end
  end

  describe "the table" do
    test "is not empty, so the invariants below are not vacuous" do
      assert length(CodeScanningRecipes.recipes()) >= 2
    end

    test "every recipe names a CodeQL falsifier pair that exists" do
      for recipe <- CodeScanningRecipes.recipes() do
        id = recipe["id"]
        verification = recipe["verification"]

        assert is_map(verification), "#{id}: no verification block"
        assert verification["tool"] == "codeql", "#{id}: verification.tool must be codeql"

        for key <- ~w(language suite query_id falsifier) do
          assert is_binary(verification[key]) and verification[key] != "",
                 "#{id}: verification.#{key} missing"
        end

        for side <- ~w(bad good) do
          dir = Path.join([@repo_root, verification["falsifier"], side])
          assert File.dir?(dir), "#{id}: #{dir} missing"
          assert File.ls!(dir) != [], "#{id}: #{dir} is empty"
        end
      end
    end

    test "every recipe's query is the rule its pattern id names" do
      for recipe <- CodeScanningRecipes.recipes() do
        query = recipe["verification"]["query_id"]

        assert CodeScanningRecipes.pattern_id("CodeQL", query) in recipe["pattern_ids"],
               "#{recipe["id"]}: pattern_ids do not include the verified query #{query}"
      end
    end

    test "every recipe matches the language its own query is written for" do
      for recipe <- CodeScanningRecipes.recipes() do
        query = recipe["verification"]["query_id"]
        assert CodeScanningRecipes.recipe_for("CodeQL", query)["id"] == recipe["id"]
      end
    end
  end

  describe "CSA001 finding" do
    defp alert(rule_id, tool \\ "CodeQL") do
      %{
        "number" => 2,
        "state" => "open",
        "created_at" => DateTime.utc_now() |> DateTime.to_iso8601(),
        "html_url" => "https://github.com/example/repo/security/code-scanning/2",
        "tool" => %{"name" => tool},
        "rule" => %{
          "id" => rule_id,
          "severity" => "warning",
          "security_severity_level" => "medium",
          "description" => "test alert"
        },
        "most_recent_instance" => %{
          "location" => %{"path" => "scripts/governance-badge.js", "start_line" => 729}
        }
      }
    end

    test "carries the pattern id and the recipe that fixes it" do
      finding = CodeScanningAlerts.open_alert_finding(alert("js/http-to-file-access"))

      assert finding.rule == "CSA001"
      assert finding.file == "scripts/governance-badge.js"
      assert finding.detail.pattern_id == "CSA-codeql/js/http-to-file-access"
      assert finding.detail.recipe_id == "recipe-codeql-js-http-to-file-access"
      assert finding.detail.recipe_tier == "control"
    end

    test "says plainly that an uncovered rule has no recipe" do
      finding = CodeScanningAlerts.open_alert_finding(alert("js/not-in-the-table"))

      assert finding.detail.pattern_id == "CSA-codeql/js/not-in-the-table"
      assert finding.detail.recipe_id == nil
      assert finding.detail.recipe_tier == nil
    end
  end
end
