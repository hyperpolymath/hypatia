# SPDX-License-Identifier: MPL-2.0

defmodule Hypatia.TriangleRouter do
  @moduledoc """
  Routes findings through the Safety Triangle hierarchy.

  Safety Triangle: Eliminate > Substitute > Control

  For each pattern+repo combination:
  1. Can we eliminate? (recipe exists, confidence >= 0.90, auto_fixable)
  2. Can we substitute? (proven module exists, binding for repo language)
  3. Fall back to control (add guards, documentation, manual review)

  Confidence thresholds (from gitbot-fleet learning loop):
  - >= 0.95: auto-execute (robot-repo-automaton)
  - 0.85-0.94: execute with review (rhodibot creates PR)
  - < 0.85: report only (sustainabot advisory)
  """

  alias Hypatia.RecipeMatcher

  require Logger

  @auto_execute_threshold 0.95
  @review_threshold 0.85

  @doc """
  Route a single pattern to the appropriate triangle tier action.

  Returns one of:
  - {:eliminate, recipe, pattern} -- hazard can be removed
  - {:substitute, recipe, pattern} -- replace with proven-safe module
  - {:control, pattern} -- add guards/documentation only
  """
  def route(pattern, repo, language) do
    category = Map.get(pattern, "category", "unknown")
    description = Map.get(pattern, "description", "")

    # Infer language from description text (e.g., .sh → shell, .idr → idris2)
    # when repo-level language doesn't match the finding's actual language
    effective_language = infer_language(description, language)

    # Always try eliminate first (safety triangle hierarchy),
    # then substitute, then fall back to control
    case try_eliminate(pattern, effective_language) do
      {:eliminate, _, _} = result ->
        result

      _ ->
        case try_substitute(pattern, category, effective_language) do
          {:substitute, _, _} = result -> result
          {:eliminate, _, _} = result -> result
          _ -> {:control, enrich_pattern(pattern, repo)}
        end
    end
  end

  @doc """
  Route what one repository has of a pattern: one action for each recipe that can
  fix some of its findings, and one `:control` action when some have none.

  `descriptions` are the repository's own (`PatternRegistry.descriptions_by_repo/1`).
  The description in the pattern may be of a file in another repository, and a
  recipe's `fix_scope` depends on the file. `scoped` is
  `RecipeMatcher.file_scoped_recipes/0`; findings that no scope tells apart are
  routed once. Without descriptions the files are unknown, and no recipe with a
  file scope is chosen.
  """
  def route_findings(pattern, repo, language, descriptions, scoped)

  def route_findings(pattern, repo, language, none, _scoped) when none in [nil, []],
    do: [pattern |> Map.put("files_unknown", true) |> route(repo, language)]

  def route_findings(pattern, repo, language, descriptions, scoped) do
    descriptions
    |> Enum.map(&Map.put(pattern, "description", &1))
    |> Enum.uniq_by(fn finding ->
      {infer_language(finding["description"], language),
       Enum.map(scoped, &RecipeMatcher.in_fix_scope?(&1, finding))}
    end)
    |> Enum.map(&route(&1, repo, language))
    |> Enum.uniq_by(fn
      {tier, recipe, _} -> {tier, recipe["id"]}
      {:control, _} -> :control
    end)
  end

  @doc """
  Route a batch of patterns for a repo+language combination.
  Returns a list of {tier, recipe_or_nil, pattern} tuples.
  """
  def route_batch(patterns, repo, language) do
    Enum.map(patterns, fn pattern ->
      route(pattern, repo, language)
    end)
  end

  @doc """
  Determine the dispatch strategy based on confidence level.

  Returns:
  - :auto_execute -- confidence >= 0.95, robot-repo-automaton
  - :review -- confidence 0.85-0.94, rhodibot creates PR
  - :report_only -- confidence < 0.85, sustainabot advisory
  """
  def dispatch_strategy(confidence) when is_number(confidence) do
    cond do
      confidence >= @auto_execute_threshold -> :auto_execute
      confidence >= @review_threshold -> :review
      true -> :report_only
    end
  end

  def dispatch_strategy(_), do: :report_only

  @doc """
  The tier that a recipe may take, given the kind of match that chose it (E0-19; owner
  ruling of 2026-11-14, decision 2).

  A recipe that a `category` or a `fuzzy` match chose, or whose kind is unknown, never runs
  with no person: its highest tier is `:review`. Only an `"exact"` match can reach
  `:auto_execute`. The cap is a minimum over tiers, so it can only lower a tier and never
  raise one. A recipe with no kind at all (for example one derived from a dependabot
  alert, which no matcher chose) is capped too: no kind is an unknown kind.
  """
  def cap_strategy(:auto_execute, "exact"), do: :auto_execute
  def cap_strategy(:auto_execute, _kind), do: :review
  def cap_strategy(strategy, _kind), do: strategy

  @doc "The tier of a confidence value, through the cap for the kind of match."
  def strategy_for(confidence, match_kind),
    do: confidence |> dispatch_strategy() |> cap_strategy(match_kind)

  # Owner ruling R1 and hypatia#1080: recipes that cicd-squabbler owns, that
  # the licence cap makes flag-only, or that only the owner can act on
  # (repository settings) never auto-execute. Read at compile
  # time, so a missing or malformed policy stops the build (fail closed).
  @ownership_policy_path Path.expand("../.machine_readable/fix-ownership-policy.json", __DIR__)
  @external_resource @ownership_policy_path
  @ownership_policy @ownership_policy_path |> File.read!() |> Jason.decode!()
  @ownership_caps for {cap, key} <- [
                        squabbler_owned: "squabbler_owned",
                        report_to_owner: "report_to_owner",
                        flag_only: "flag_only"
                      ],
                      ids <- Map.values(@ownership_policy[key]["groups"]),
                      id <- ids,
                      into: %{},
                      do: {id, cap}

  @doc """
  The ownership cap for a recipe, from `.machine_readable/fix-ownership-policy.json`:

  - `:squabbler_owned` -- cicd-squabbler fixes it first; Hypatia reports and refers
  - `:report_to_owner` -- repository settings: no commit can fix it; report to the owner
  - `:flag_only` -- licence/SPDX: flag for a person, never auto-fix
  - `nil` -- no cap; the confidence tier applies
  """
  def ownership_cap(%{"id" => id}), do: Map.get(@ownership_caps, id)
  def ownership_cap(_), do: nil

  @doc """
  The dispatch strategy for a recipe: `:report_only` when the recipe has an
  ownership cap, otherwise `dispatch_strategy/1` of its confidence, capped by the
  kind of match that chose it (`strategy_for/2`). With no kind given, the kind is unknown.
  """
  def recipe_strategy(recipe, match_kind \\ nil) do
    case ownership_cap(recipe) do
      nil -> strategy_for(Map.get(recipe, "confidence", 0.0), match_kind)
      _cap -> :report_only
    end
  end

  # --- Private ---

  # The routed pattern names the kind of match that chose its recipe (E0-18), the
  # way it already names `routed_repo`. The tuple keeps its shape.
  defp labelled(pattern, kind), do: Map.put(pattern, "match_kind", Atom.to_string(kind))

  defp try_eliminate(pattern, language) do
    case RecipeMatcher.best_recipe_with_kind(pattern, language) do
      {%{"triangle_tier" => "eliminate"} = recipe, kind} ->
        {:eliminate, recipe, labelled(pattern, kind)}

      _ ->
        # Check if there's a category-level eliminate substitution
        category = Map.get(pattern, "category", "unknown")

        case RecipeMatcher.substitution_for_category(category) do
          %{"triangle_tier" => "eliminate"} = sub ->
            synthetic_recipe = %{
              "id" => "synthetic-eliminate-#{category}",
              "triangle_tier" => "eliminate",
              "confidence" => Map.get(sub, "confidence", 0.5),
              "proven_module" => List.first(Map.get(sub, "proven_modules", [])),
              "auto_fixable" => false,
              "description" => Map.get(sub, "note", "Eliminate via #{category}")
            }

            # No recipe matched; the substitution was chosen by category.
            {:eliminate, synthetic_recipe, labelled(pattern, :category)}

          _ ->
            nil
        end
    end
  end

  defp try_substitute(pattern, category, language) do
    # Try fuzzy recipe match (any tier -- if it's eliminate, promote it)
    case RecipeMatcher.best_recipe_with_kind(pattern, language) do
      {%{} = recipe, kind} ->
        tier = Map.get(recipe, "triangle_tier", "substitute")

        case tier do
          "eliminate" -> {:eliminate, recipe, labelled(pattern, kind)}
          _ -> {:substitute, recipe, labelled(pattern, kind)}
        end

      nil ->
        # Fall back to proven-substitutions for this category
        case RecipeMatcher.substitution_for_category(category) do
          %{"proven_modules" => modules} = sub when is_list(modules) and modules != [] ->
            recipe = %{
              "id" => "proven-substitute-#{category}",
              "triangle_tier" => "substitute",
              "confidence" => Map.get(sub, "confidence", 0.5),
              "proven_module" => List.first(modules),
              "proven_modules" => modules,
              "auto_fixable" => false,
              "formally_proven" => Map.get(sub, "formally_proven", false),
              "description" => "Replace with proven/#{List.first(modules)}"
            }

            # No recipe matched; the substitution was chosen by category.
            {:substitute, recipe, labelled(pattern, :category)}

          _ ->
            nil
        end
    end
  end

  defp infer_language(description, repo_language) do
    desc_lower = String.downcase(description)

    cond do
      String.contains?(desc_lower, ".sh") -> "shell"
      String.contains?(desc_lower, ".bash") -> "shell"
      String.contains?(desc_lower, "shell script") -> "shell"
      String.contains?(desc_lower, ".idr") -> "idris2"
      String.contains?(desc_lower, "idris") -> "idris2"
      String.contains?(desc_lower, "believe_me") -> "idris2"
      String.contains?(desc_lower, "believe-me") -> "idris2"
      String.contains?(desc_lower, ".yml") -> "shell"
      String.contains?(desc_lower, ".yaml") -> "shell"
      true -> repo_language
    end
  end

  defp enrich_pattern(pattern, repo) do
    pattern
    |> Map.put("routed_repo", repo)
    |> Map.put("severity_score", severity_to_score(Map.get(pattern, "severity", "Medium")))
  end

  defp severity_to_score("Critical"), do: 1.0
  defp severity_to_score("High"), do: 0.8
  defp severity_to_score("Medium"), do: 0.5
  defp severity_to_score("Low"), do: 0.2
  defp severity_to_score(_), do: 0.5
end
