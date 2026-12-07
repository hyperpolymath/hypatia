# SPDX-License-Identifier: MPL-2.0

defmodule Hypatia.Rules.CodeScanningRecipes do
  @moduledoc """
  The fix table for GitHub code-scanning alerts: a stable pattern id per
  (tool, rule id), and the recipe that fixes it.

  A code-scanning alert is keyed by the tool that raised it and that tool's
  rule id, e.g. CodeQL's `js/file-system-race`. `pattern_id/2` turns that pair
  into one canonical id, `CSA-codeql/js/file-system-race`, which is what a
  recipe lists in `pattern_ids`. The rule id is kept verbatim inside the
  pattern id, so the key cannot drift from the tool's own catalogue.

  The recipes are the `recipe-*.json` files under `data/verisim/recipes/`
  whose `pattern_ids` carry the `CSA-` prefix. They are read at compile time
  and embedded in this module, so the lookup works wherever Hypatia runs: in
  the escript that consumer repositories build and run from their own
  checkout, where `data/verisim` does not resolve, and in the test suite,
  whose configured store is an empty temporary directory.

  Each such recipe also carries a `verification` block naming the CodeQL
  query and a pair of samples (`bad/` must be reported, `good/` must not).
  `scripts/check-codeql-recipes.sh` runs CodeQL on every pair, in the
  `recipe-falsifiers` job of `.github/workflows/codeql.yml`; a recipe whose
  fix CodeQL does not confirm fails that job.
  """

  @recipes_dir Path.expand("../../data/verisim/recipes", __DIR__)
  @prefix "CSA-"

  recipe_files =
    @recipes_dir
    |> Path.join("recipe-*.json")
    |> Path.wildcard()
    |> Enum.sort()

  for file <- recipe_files, do: @external_resource(file)

  @recipes recipe_files
           |> Enum.map(fn file -> file |> File.read!() |> Jason.decode!() end)
           |> Enum.filter(fn recipe ->
             recipe
             |> Map.get("pattern_ids", [])
             |> Enum.any?(&String.starts_with?(&1, @prefix))
           end)

  @recipe_files_hash :erlang.phash2(recipe_files)

  # Recompile when a recipe file is added or removed; @external_resource only
  # covers files that existed at the last compile.
  @doc false
  def __mix_recompile__? do
    @recipes_dir
    |> Path.join("recipe-*.json")
    |> Path.wildcard()
    |> Enum.sort()
    |> :erlang.phash2() != @recipe_files_hash
  end

  # The language prefix of a CodeQL rule id, mapped to the language names
  # recipes use. A prefix not listed here maps to "*", which only a
  # language-agnostic recipe ("*") matches.
  @rule_languages %{
    "actions" => "actions",
    "cpp" => "cpp",
    "cs" => "csharp",
    "go" => "go",
    "java" => "java",
    "js" => "javascript",
    "py" => "python",
    "rb" => "ruby",
    "rust" => "rust",
    "swift" => "swift"
  }

  @doc """
  The canonical pattern id for a code-scanning alert.

  The tool name is lower-cased and every run of characters outside
  `[a-z0-9]` becomes one `-`; the rule id is kept as it is.

      iex> Hypatia.Rules.CodeScanningRecipes.pattern_id("CodeQL", "js/file-system-race")
      "CSA-codeql/js/file-system-race"
  """
  def pattern_id(tool, rule_id) when is_binary(tool) and is_binary(rule_id) do
    slug =
      tool
      |> String.downcase()
      |> String.replace(~r/[^a-z0-9]+/, "-")
      |> String.trim("-")

    @prefix <> slug <> "/" <> rule_id
  end

  @doc """
  The language a CodeQL rule id is written for, from its prefix.

      iex> Hypatia.Rules.CodeScanningRecipes.language_for_rule("js/http-to-file-access")
      "javascript"

      iex> Hypatia.Rules.CodeScanningRecipes.language_for_rule("MaintainedID")
      "*"
  """
  def language_for_rule(rule_id) when is_binary(rule_id) do
    case String.split(rule_id, "/", parts: 2) do
      [prefix, _rest] -> Map.get(@rule_languages, prefix, "*")
      _ -> "*"
    end
  end

  @doc "Every embedded code-scanning recipe."
  def recipes, do: @recipes

  @doc """
  The recipe for an alert from `tool` with rule id `rule_id`, or `nil` when the
  table has none.

  A recipe matches when its `pattern_ids` contain the alert's pattern id and
  its `languages` contain the rule's language or `"*"`. When several match,
  the highest `confidence` wins.
  """
  def recipe_for(tool, rule_id) when is_binary(tool) and is_binary(rule_id) do
    id = pattern_id(tool, rule_id)
    language = language_for_rule(rule_id)

    @recipes
    |> Enum.filter(fn recipe ->
      id in Map.get(recipe, "pattern_ids", []) and
        language_ok?(Map.get(recipe, "languages", []), language)
    end)
    |> Enum.max_by(&Map.get(&1, "confidence", 0), fn -> nil end)
  end

  def recipe_for(_tool, _rule_id), do: nil

  defp language_ok?(languages, language), do: "*" in languages or language in languages
end
