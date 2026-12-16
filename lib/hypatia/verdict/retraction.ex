# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.Verdict.Retraction do
  @moduledoc """
  Quarantine as retraction (HYP-01).

  Quarantining a bot or a rule retracts an assumption. Each evidence token a
  finding was issued on rests on assumptions: `{:rule, "module/id"}` for the
  rule that fired and, when the token names one, `{:bot, name}` for the bot
  that reported it. A confirming prover re-check rests on `{:prover, name}`.
  A token may also cite outcome rows (`:outcomes`, a list of event ids),
  resting on `{:outcome, id}` for each (E0-32).

  A finding says whether its claim is `:any` (the default: one surviving
  token is enough) or `:threshold` (the claim is a function of the whole
  cited set). A `:threshold` finding is retracted whole when any cited
  outcome is retracted, or when a token's `:outcome_set` digest no longer
  equals the current digest the caller supplies through `retract/3`'s
  `:digest_of` function; with no such function a cited set cannot be
  verified, so the finding is retracted rather than kept on trust. Its
  `:retracted_by` names the retracted outcomes, or
  `"outcome_set:<recipe_id>"` for a stale or unverifiable set digest.

  The rule is residual-evidence-types' `survives-retraction` /
  `survives-dependent` (Revision.agda, pinned in `scripts/fetch-siblings.sh`),
  transcribed in `src/Hypatia/ABI/Retraction.idr`:

    * a token survives exactly when none of the assumptions it rests on has
      been retracted (its support thins into what remains);
    * a finding survives while one of its tokens does, or while it rests on a
      confirming prover re-check whose prover is not retracted;
    * a surviving finding keeps only its surviving tokens, and its level is
      re-derived from them;
    * a finding with nothing left is retracted, never silently downgraded:
      it moves to the retracted list, with its original evidence kept for
      audit and the retracted assumptions it rested on named
      (`:retracted_by`, wire names from `name/1`).

  Pure: the caller supplies the retracted assumptions
  (`Hypatia.Safety.Quarantine.retracted_assumptions/0` reads them from the
  quarantine table).
  """

  alias Hypatia.Verdict

  @type assumption ::
          {:rule, String.t()}
          | {:bot, String.t()}
          | {:prover, String.t()}
          | {:outcome, String.t()}

  @type claim :: :any | :threshold

  @doc """
  Wire name of an assumption (`"rule:<module>/<id>"`, `"bot:<name>"`,
  `"prover:<name>"`, `"outcome:<event_id>"`), as written into
  `:retracted_by`.
  """
  @spec name(assumption()) :: String.t()
  def name({kind, id}) when kind in [:rule, :bot, :prover, :outcome], do: "#{kind}:#{id}"

  @doc """
  The assumption a quarantine key retracts: `"rule:<module>/<id>"` a rule,
  `"prover:<name>"` a prover, `"outcome:<event_id>"` an outcome row,
  anything else the bot of that name (the quarantine table has always been
  keyed by bot name).
  """
  @spec parse(String.t()) :: assumption()
  def parse("rule:" <> rule), do: {:rule, rule}
  def parse("prover:" <> prover), do: {:prover, prover}
  def parse("outcome:" <> outcome), do: {:outcome, outcome}
  def parse("bot:" <> bot), do: {:bot, bot}
  def parse(bot) when is_binary(bot), do: {:bot, bot}

  @doc "The assumptions an evidence token rests on."
  @spec token_support(map()) :: [assumption()]
  def token_support(token) do
    rule = [{:rule, to_string(Map.get(token, :rule, ""))}]

    bot =
      case Map.get(token, :bot) do
        nil -> []
        bot -> [{:bot, to_string(bot)}]
      end

    outcomes =
      token
      |> Map.get(:outcomes, [])
      |> Enum.map(&{:outcome, to_string(&1)})

    rule ++ bot ++ outcomes
  end

  @doc "Does the token survive the retraction of `retracted`?"
  @spec token_survives?(map(), MapSet.t(assumption())) :: boolean()
  def token_survives?(token, retracted) do
    token |> token_support() |> Enum.all?(&(not MapSet.member?(retracted, &1)))
  end

  @doc """
  Split `findings` into those that survive the retraction of `retracted` and
  those that do not. Returns `{kept, retracted_findings}`.
  """
  @spec retract([map()], Enumerable.t()) :: {[map()], [map()]}
  def retract(findings, retracted), do: retract(findings, retracted, %{})

  @doc """
  As `retract/2`, with options. `:digest_of` is a function giving the
  current digest of a recipe's qualified, non-withdrawn outcome rows; a
  `:threshold` token carrying `outcome_set: %{recipe_id: id, digest: d}`
  survives only while `digest_of.(id) == d`.
  """
  @spec retract([map()], Enumerable.t(), map()) :: {[map()], [map()]}
  def retract(findings, retracted, opts) do
    retracted = MapSet.new(retracted)

    findings
    |> Enum.map(&retract_one(&1, retracted, opts))
    |> Enum.split_with(&match?({:kept, _}, &1))
    |> then(fn {kept, gone} ->
      {Enum.map(kept, &elem(&1, 1)), Enum.map(gone, &elem(&1, 1))}
    end)
  end

  defp retract_one(finding, retracted, opts) do
    evidence = Map.get(finding, :evidence) || []
    {alive, dead} = Enum.split_with(evidence, &token_survives?(&1, retracted))
    support = Map.get(finding, :support)
    recheck_retracted? = recheck_retracted?(support, retracted)
    # A re-check whose prover is retracted supports nothing any more: what
    # is left is the pattern match its tokens record.
    kept_support = if recheck_retracted?, do: %{kind: "pattern"}, else: support

    threshold_by = threshold_retracted_by(finding, evidence, retracted, opts)

    cond do
      threshold_by != [] ->
        {:retracted, Map.put(finding, :retracted_by, threshold_by)}

      dead == [] and not recheck_retracted? ->
        {:kept, finding}

      alive != [] or confirming_recheck?(kept_support) ->
        {:kept,
         finding
         |> Map.put(:support, kept_support)
         |> Map.put(:evidence, alive)
         |> Map.put(:retracted_evidence, dead)
         |> maybe_put(:retracted_support, recheck_retracted?, support)
         |> Map.put(:level, Verdict.level(kept_support, alive))}

      true ->
        by = retracted_by(dead, retracted) ++ prover_retracted(support, recheck_retracted?)
        {:retracted, Map.put(finding, :retracted_by, Enum.map(by, &name/1))}
    end
  end

  defp confirming_recheck?(%{kind: "mechanical", result: "confirms"}), do: true
  defp confirming_recheck?(_support), do: false

  # Only a confirming re-check supports the finding, so only its prover can
  # be retracted support; a refuting re-check never rested the finding on
  # anything, and naming its prover in :retracted_by would be false.
  defp recheck_retracted?(%{kind: "mechanical", result: "confirms", prover: prover}, retracted),
    do: MapSet.member?(retracted, {:prover, prover})

  defp recheck_retracted?(_support, _retracted), do: false

  defp prover_retracted(%{prover: prover}, true), do: [{:prover, prover}]
  defp prover_retracted(_support, false), do: []

  defp maybe_put(map, _key, false, _value), do: map
  defp maybe_put(map, key, true, value), do: Map.put(map, key, value)

  # A :threshold claim is a function of the whole cited set, so losing any
  # cited outcome -- or the set digest moving -- retracts the finding
  # whole, however many tokens remain. :any (the default) never does this.
  defp threshold_retracted_by(finding, evidence, retracted, opts) do
    if Map.get(finding, :claim, :any) == :threshold do
      outcomes =
        evidence
        |> Enum.flat_map(&token_support/1)
        |> Enum.filter(&match?({:outcome, _}, &1))
        |> Enum.filter(&MapSet.member?(retracted, &1))
        |> Enum.uniq()
        |> Enum.map(&name/1)

      stale_sets =
        evidence
        |> Enum.map(&Map.get(&1, :outcome_set))
        |> Enum.reject(&is_nil/1)
        |> Enum.reject(&set_digest_current?(&1, opts))
        |> Enum.map(&"outcome_set:#{&1.recipe_id}")
        |> Enum.uniq()

      outcomes ++ stale_sets
    else
      []
    end
  end

  defp set_digest_current?(%{recipe_id: recipe_id, digest: digest}, opts) do
    case Map.get(opts, :digest_of) do
      nil -> false
      digest_of -> digest_of.(recipe_id) == digest
    end
  end

  defp retracted_by(tokens, retracted) do
    tokens
    |> Enum.flat_map(&token_support/1)
    |> Enum.filter(&MapSet.member?(retracted, &1))
    |> Enum.uniq()
  end
end
