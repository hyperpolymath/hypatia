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
  alias Hypatia.Rules.CicdRules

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

  An action that stands for several findings lists their descriptions under
  `"finding_descriptions"`: the neural step reads each file before it decides.
  """
  def route_findings(pattern, repo, language, descriptions, scoped)

  def route_findings(pattern, repo, language, none, _scoped) when none in [nil, []],
    do: [pattern |> Map.put("files_unknown", true) |> route(repo, language)]

  def route_findings(pattern, repo, language, descriptions, scoped) do
    descriptions
    |> Enum.map(&Map.put(pattern, "description", &1))
    |> grouped_by(fn finding ->
      {infer_language(finding["description"], language),
       Enum.map(scoped, &RecipeMatcher.in_fix_scope?(&1, finding))}
    end)
    |> Enum.map(fn [first | _] = group ->
      {route(first, repo, language), Enum.map(group, & &1["description"])}
    end)
    |> grouped_by(fn
      {{tier, recipe, _}, _} -> {tier, recipe["id"]}
      {{:control, _}, _} -> :control
    end)
    |> Enum.map(fn [{action, _} | _] = group ->
      with_descriptions(action, Enum.flat_map(group, &elem(&1, 1)))
    end)
  end

  # Groups in the order in which their first member appears.
  defp grouped_by(items, key) do
    groups = Enum.group_by(items, key)
    items |> Enum.map(key) |> Enum.uniq() |> Enum.map(&Map.fetch!(groups, &1))
  end

  defp with_descriptions({tier, recipe, pattern}, [_, _ | _] = all),
    do: {tier, recipe, Map.put(pattern, "finding_descriptions", Enum.sort(all))}

  defp with_descriptions(action, _one_or_control), do: action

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
  # The policy's "$comment" says unlisted recipes keep their confidence tier;
  # that is no longer quite true: ownership_cap/1,2 also caps any unlisted
  # licence-related recipe or finding as :flag_only (the licence cap by content).
  # The comment shares a line with the file's SPDX identifier, so it is left as is.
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

  # The fields that say what a recipe or a finding is about, as opposed to free
  # text (a description) that may mention a licence in passing. The licence cap
  # reads these, whatever the confidence or the kind of match. Each is read
  # under its string key and its atom key.
  @licence_subject_fields [
    {"id", :id},
    {"category", :category},
    {"target_categories", :target_categories},
    {"fix_script", :fix_script},
    {"recipe_id", :recipe_id},
    {"rule_id", :rule_id}
  ]

  @doc """
  The ownership cap for a recipe:

  - `:squabbler_owned` -- cicd-squabbler fixes it first; Hypatia reports and refers
  - `:report_to_owner` -- repository settings: no commit can fix it; report to the owner
  - `:flag_only` -- licence/SPDX: flag for a person, never auto-fix
  - `nil` -- no cap; the confidence tier applies

  A recipe listed in `.machine_readable/fix-ownership-policy.json` takes the cap
  of its group. A recipe not listed there is still `:flag_only` when it is
  licence-related (`licence_related?/1`): the estate's licence cap
  (`Hypatia.Rules.CicdRules.license_finding_strategy/0`) is by content, not only
  by id, so a generated recipe such as `recipe-missinglicense` is capped too.
  """
  def ownership_cap(%{"id" => id} = recipe) do
    case Map.get(@ownership_caps, id) do
      nil -> licence_cap(recipe)
      cap -> cap
    end
  end

  def ownership_cap(recipe), do: licence_cap(recipe)

  @doc """
  The ownership cap for a routed action: the cap of its recipe
  (`ownership_cap/1`), or `:flag_only` when the finding the recipe was chosen
  for is licence-related, whatever recipe a match chose for it.
  """
  def ownership_cap(recipe, pattern) do
    case ownership_cap(recipe) do
      nil -> licence_cap(pattern)
      cap -> cap
    end
  end

  @doc """
  True when a recipe or a finding is licence-related: one of its subject fields
  (`id`, `category`, `target_categories`, `fix_script`, `recipe_id`, `rule_id`,
  under a string or an atom key) is a licence term by
  `Hypatia.Rules.CicdRules.license_related_finding?/1`. A description is not
  read. A registry pattern id can carry a slug of its description
  (`PA-<category>-<slug>`), so a pattern whose description names a licence is
  capped too: a wrong cap only sends a finding to a person, the safe direction.
  """
  def licence_related?(subject) when is_map(subject) do
    Enum.any?(@licence_subject_fields, fn {string_key, atom_key} ->
      subject
      |> Map.get(string_key, Map.get(subject, atom_key))
      |> List.wrap()
      |> Enum.any?(&CicdRules.license_related_finding?/1)
    end)
  end

  def licence_related?(_), do: false

  @doc """
  A strategy through the licence cap: the lower of `strategy` and
  `Hypatia.Rules.CicdRules.license_finding_strategy/0` when `subject` is
  licence-related (`licence_related?/1`), otherwise `strategy` unchanged. Like
  `cap_strategy/2`, it can only lower a tier.
  """
  def licence_capped(strategy, subject) do
    if licence_related?(subject),
      do: lower_tier(strategy, CicdRules.license_finding_strategy()),
      else: strategy
  end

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

  @doc """
  The dispatch strategy for a routed `{tier, recipe, pattern}` action: `:report_only`
  when the action has an ownership cap (`ownership_cap/2`, which reads the finding
  as well as the recipe), otherwise the recipe's confidence tier capped by the kind
  of match recorded on the pattern (`"match_kind"`).
  """
  def action_strategy(recipe, pattern) do
    case ownership_cap(recipe, pattern) do
      nil -> strategy_for(Map.get(recipe, "confidence", 0.0), Map.get(pattern, "match_kind"))
      _cap -> :report_only
    end
  end

  # --- Private ---

  defp licence_cap(subject), do: if(licence_related?(subject), do: :flag_only)

  @tier_rank %{report_only: 0, review: 1, auto_execute: 2}

  defp lower_tier(a, b), do: Enum.min_by([a, b], &Map.get(@tier_rank, &1, 0))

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
