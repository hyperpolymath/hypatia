# SPDX-License-Identifier: MPL-2.0

defmodule Hypatia.RecipeMatcher do
  @moduledoc """
  Matches patterns to fix recipes from verisim-data/recipes/.

  For a given pattern_id, finds applicable recipe(s), ranks by confidence
  score, and checks if proven module bindings exist for the repo's language.
  """

  alias Hypatia.Neural.FixOutcome

  require Logger

  @verisimdb_data_path Application.compile_env(:hypatia, :verisimdb_data_path, "data/verisim")

  @doc """
  Find all recipes matching a pattern_id.
  Returns a list of recipe maps sorted by confidence (highest first).
  """
  def find_recipes(pattern_id) do
    all_recipes()
    |> Enum.filter(fn recipe ->
      pattern_id in Map.get(recipe, "pattern_ids", [])
    end)
    |> Enum.sort_by(fn r -> Map.get(r, "confidence", 0) end, :desc)
  end

  @doc """
  Get the best recipe for a pattern+language combination.
  Returns the highest-confidence recipe whose languages list includes
  the given language (or "*" for any language).
  """
  def best_recipe(pattern_id, language) do
    find_recipes(pattern_id)
    |> Enum.find(fn recipe ->
      langs_match?(Map.get(recipe, "languages", []), language)
    end)
  end

  @doc """
  Get all recipes by triangle tier: "eliminate", "substitute", or "control".
  """
  def recipes_by_tier(tier) do
    all_recipes()
    |> Enum.filter(fn r -> Map.get(r, "triangle_tier") == tier end)
  end

  @doc """
  Get the current confidence score for a recipe.
  """
  def recipe_confidence(recipe_id) do
    case get_recipe(recipe_id) do
      nil -> 0.0
      recipe -> Map.get(recipe, "confidence", 0.0)
    end
  end

  @doc """
  Get a single recipe by its ID.
  """
  def get_recipe(recipe_id) do
    all_recipes()
    |> Enum.find(fn r -> Map.get(r, "id") == recipe_id end)
  end

  @doc """
  Load all recipe files from verisim-data/recipes/.
  Caches nothing -- always reads fresh from disk.
  """
  def all_recipes do
    recipes_dir = Path.join(Path.expand(data_path()), "recipes")

    case File.ls(recipes_dir) do
      {:ok, files} ->
        files
        |> Enum.filter(fn f ->
          String.starts_with?(f, "recipe-") and String.ends_with?(f, ".json")
        end)
        |> Enum.map(fn f -> load_recipe(Path.join(recipes_dir, f)) end)
        |> Enum.reject(&is_nil/1)

      {:error, reason} ->
        Logger.error("Failed to read recipes directory: #{inspect(reason)}")
        []
    end
  end

  @doc """
  Load the proven-substitutions mapping.
  Returns list of substitution entries with pa_rule, category, proven_modules, etc.
  """
  def load_substitutions do
    path = Path.join(Path.expand(data_path()), "recipes/proven-substitutions.json")

    case File.read(path) do
      {:ok, content} ->
        case Jason.decode(content) do
          {:ok, data} -> Map.get(data, "substitutions", [])
          {:error, _} -> []
        end

      {:error, _} ->
        []
    end
  end

  @doc """
  Find the proven substitution entry for a given category.
  Returns nil if no substitution exists, or if its `fix_scope` holds it.
  """
  def substitution_for_category(category) do
    load_substitutions()
    |> Enum.find(fn s -> Map.get(s, "category") == category and not held?(s) end)
  end

  @doc """
  Find the best recipe for a pattern map (with fuzzy matching).

  First tries exact pattern_id match. If that fails, falls back to
  fuzzy matching by PA rule prefix + description keyword overlap.
  This bridges fingerprinted registry IDs (e.g., PA009-potentially-unquoted-varia)
  to clean recipe IDs (e.g., PA009-shell-unquoted-var).
  """
  def best_recipe_for_pattern(pattern, language) when is_map(pattern) do
    case best_recipe_with_kind(pattern, language) do
      {recipe, _kind} -> recipe
      nil -> nil
    end
  end

  @doc """
  The same lookup as `best_recipe_for_pattern/2`, with the kind of match that
  chose the recipe: `{recipe, :exact | :category | :fuzzy}`, or `nil`.

  A recipe that stands for many patterns is evidence that is merged across them.
  The kind says how far the match reached (E0-18, design of 2026-11-14 on merge
  honesty, decision 1): `:exact` by pattern id, `:category` by target category,
  `:fuzzy` by PA rule prefix and a keyword of the description.
  """
  def best_recipe_with_kind(pattern, language) when is_map(pattern) do
    pattern_id = Map.get(pattern, "id", "")

    exact =
      pattern_id
      |> find_recipes()
      |> Enum.find(fn recipe ->
        langs_match?(Map.get(recipe, "languages", []), language) and
          in_fix_scope?(recipe, pattern)
      end)

    case exact do
      nil ->
        # Try category-based match first (most reliable), then fuzzy
        case category_match_recipe(pattern, language) do
          nil ->
            case fuzzy_match_recipe(pattern, language) do
              nil -> nil
              recipe -> {recipe, :fuzzy}
            end

          recipe ->
            {recipe, :category}
        end

      recipe ->
        {recipe, :exact}
    end
  end

  @doc """
  Can the fix script of a recipe do anything about this finding?

  A recipe may declare `"fix_scope"`:

    * `{"files": "<regex>", "embedded": false}`: the script edits only files whose
      path matches, and not code that is embedded in another file;
    * `{"hold": "<measured reason>"}`: a rescan showed that the script does not
      remove such findings, so the recipe is not dispatched at all.

  Without it nothing is known, and the recipe matches as before. A finding that
  no recipe can fix goes to a person (`:control`). A pattern that names no file is
  outside a `files` scope: what cannot be checked is not dispatched.
  """
  def in_fix_scope?(%{"fix_scope" => %{"hold" => _}}, _pattern), do: false

  def in_fix_scope?(%{"fix_scope" => %{"files" => _}}, %{"files_unknown" => true}), do: false

  def in_fix_scope?(%{"fix_scope" => %{"files" => files} = scope}, pattern) do
    embedded = pattern |> Map.get("description", "") |> String.contains?("(embedded")

    Regex.match?(Regex.compile!(files), FixOutcome.file(pattern)) and
      Map.get(scope, "embedded", embedded) == embedded
  end

  def in_fix_scope?(_recipe, _pattern), do: true

  @doc "The recipes whose script edits only some files."
  def file_scoped_recipes,
    do: Enum.filter(all_recipes(), &match?(%{"fix_scope" => %{"files" => _}}, &1))

  # --- Private ---

  defp held?(%{"fix_scope" => %{"hold" => _}}), do: true
  defp held?(_), do: false

  # Read at run time, so that a test can point the matcher at recipes of its own;
  # the compile-time value is the default.
  defp data_path do
    Application.get_env(:hypatia, :verisimdb_data_path, @verisimdb_data_path)
  end

  # Match recipe by target_categories field -- most reliable match
  defp category_match_recipe(pattern, language) do
    category = Map.get(pattern, "category", "")
    effective_language = effective_language_for(pattern, language)

    all_recipes()
    |> Enum.filter(fn recipe ->
      cats = Map.get(recipe, "target_categories", [])
      lang_ok = langs_match?(Map.get(recipe, "languages", []), effective_language)
      lang_ok and category in cats and in_fix_scope?(recipe, pattern)
    end)
    |> Enum.sort_by(fn r -> Map.get(r, "confidence", 0) end, :desc)
    |> List.first()
  end

  defp fuzzy_match_recipe(pattern, language), do: fuzzy_match_in(all_recipes(), pattern, language)

  @doc false
  # The fuzzy match over a given list of recipes. `all_recipes/0` is the list in
  # production; a test gives its own, in any order.
  #
  # A recipe matches when a keyword of its pattern ids is a WHOLE WORD of the
  # description. The recipe with the most distinct keyword hits wins; confidence
  # decides only between equal hit counts, and the recipe id between equal
  # confidences, so the result does not depend on the order of the files
  # (E0-21; design of 2026-11-14 on merge honesty, decision 4).
  def fuzzy_match_in(recipes, pattern, language) do
    pa_rule = Map.get(pattern, "pa_rule", "")
    description = Map.get(pattern, "description", "") |> String.downcase()
    effective_language = effective_language_for(pattern, language)

    # Skip if no PA rule to match against
    if pa_rule == "" do
      nil
    else
      recipes
      |> Enum.flat_map(fn recipe ->
        lang_ok = langs_match?(Map.get(recipe, "languages", []), effective_language)

        recipe_pattern_ids = Map.get(recipe, "pattern_ids", [])

        pa_match =
          Enum.any?(recipe_pattern_ids, fn rpid ->
            String.starts_with?(rpid, pa_rule <> "-")
          end)

        if lang_ok and pa_match and in_fix_scope?(recipe, pattern) do
          # Keyword overlap between recipe pattern_ids and finding description
          recipe_keywords =
            recipe_pattern_ids
            |> Enum.flat_map(fn rpid ->
              rpid |> String.replace(~r/^PA\d+-/, "") |> String.split("-")
            end)
            |> Enum.reject(&(&1 == ""))
            |> Enum.uniq()

          case Enum.count(recipe_keywords, &whole_word?(description, &1)) do
            0 -> []
            hits -> [{recipe, hits}]
          end
        else
          []
        end
      end)
      |> Enum.sort_by(fn {recipe, hits} ->
        {-hits, -rank_confidence(recipe), to_string(Map.get(recipe, "id", ""))}
      end)
      |> case do
        [{recipe, _hits} | _] -> recipe
        [] -> nil
      end
    end
  end

  # A keyword is a whole word when no letter or digit sits against either end of it.
  defp whole_word?(text, keyword) do
    Regex.match?(~r/(?<![a-z0-9])#{Regex.escape(keyword)}(?![a-z0-9])/, text)
  end

  defp rank_confidence(recipe) do
    case Map.get(recipe, "confidence", 0) do
      c when is_number(c) -> c
      _ -> 0
    end
  end

  # Both "*" and "any" are language-agnostic sentinels. Historical recipes
  # use one or the other; treating them as synonyms keeps both groups
  # routable (without this, ~12 recipes declared "any" matched no patterns).
  defp langs_match?(langs, language) do
    "*" in langs or "any" in langs or language in langs
  end

  # Scorecard / workflow-file findings are about .github/workflows/*.yml,
  # not the repo's primary language. Without this remap, recipes declared
  # `languages: ["yaml"]` (pin-deps, token-permissions, etc.) never match
  # because no repo has yaml as its primary language, and every scorecard
  # finding falls through to :control "no safe fix available".
  defp effective_language_for(pattern, language) do
    cond do
      Map.get(pattern, "source") == "scorecard" -> "yaml"
      workflow_file_category?(Map.get(pattern, "category", "")) -> "yaml"
      true -> language
    end
  end

  defp workflow_file_category?(category) do
    category in [
      "DependencyPinning",
      "PinnedDependencies",
      "TokenPermissions",
      "DangerousWorkflow",
      "DependencyUpdateTool",
      "BranchProtection"
    ]
  end

  defp load_recipe(path) do
    with {:ok, content} <- File.read(path),
         {:ok, data} <- Jason.decode(content) do
      data
    else
      {:error, reason} ->
        Logger.error("Failed to load recipe #{path}: #{inspect(reason)}")
        nil
    end
  end
end
