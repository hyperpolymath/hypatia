# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Mix.Tasks.Hypatia.WithdrawOutcome do
  @moduledoc """
  Withdraw an outcome row (E0-07). A person runs this; no dispatch or
  scheduler path calls it.

  Usage:

      mix hypatia.withdraw_outcome --id ID --reason REASON --by NAME

  Options:
      --id         the row id: its `event_id`, or the derived
                   `legacy:<sha256>` id of a row that has none
                   (`Hypatia.OutcomeTracker.row_id/1`)
      --reason     atomic grounds, joined with + for more than one:
                   recorded_in_error, verification_invalid,
                   duplicate, superseded (a closed set; there is no
                   "other"). Reasons form a lattice
                   (`Hypatia.WithdrawalReason`): a second withdrawal
                   joins with the first and can never weaken it
      --by         the name of the person withdrawing the row
      --scope      row (default), outcome_set, recipe or fleet;
                   only row takes effect yet, a wider scope is
                   refused rather than recorded unimplemented
      --evidence   a reference to the evidence for the withdrawal
                   (provenance on the record)
      --data-root  the data root holding `outcomes/` and
                   `withdrawals/` (default: the configured store)

  The row stays in the outcome log. Every valid attempt appends a
  hash-chained audit record to `withdrawals/YYYY-MM.jsonl` under
  the data root, classified withdrawn, strengthened or
  already_withdrawn. A first or strengthening withdrawal recomputes
  the recipe's confidence, annealing stage and dispatch tier
  without the row and retracts findings resting on it through
  `Hypatia.Safety.Quarantine.retract_dependents/2`. Withdrawing a
  row that is already withdrawn at a weaker or equal reason is a
  state no-op (still audit-logged, still exits 0) and does not
  re-trigger recompute. Every valid attempt also appends a
  revision receipt (E0-35): verdict withdrawn, parent the receipt
  of the row, recording the element before/after, the audit
  entry, the fibre before/after and the classification; a row
  with no receipt (a legacy row) gets none, the log says why, and
  the withdrawal still succeeds.

  Exit codes:
      0   withdrawn, or already withdrawn
      1   bad arguments, no such row, an ambiguous legacy id, or a
          reason outside the closed set; nothing is written
  """

  use Mix.Task

  @shortdoc "Withdraw an outcome row (E0-07)"

  @switches [
    id: :string,
    reason: :string,
    by: :string,
    scope: :string,
    evidence: :string,
    data_root: :string
  ]

  @impl Mix.Task
  def run(argv) do
    {opts, _rest, invalid} = OptionParser.parse(argv, strict: @switches)

    if invalid != [] do
      names = Enum.map_join(invalid, ", ", fn {name, _value} -> name end)
      Mix.shell().error("unknown or invalid option(s): #{names}")
      exit({:shutdown, 1})
    end

    missing = Enum.filter([:id, :reason, :by], &(Keyword.get(opts, &1) in [nil, ""]))

    if missing != [] do
      Mix.shell().error(
        "missing required option(s): " <>
          Enum.map_join(missing, ", ", &"--#{&1}") <>
          "\nusage: mix hypatia.withdraw_outcome --id ID --reason REASON --by NAME"
      )

      exit({:shutdown, 1})
    end

    withdraw_opts =
      []
      |> maybe_put(:data_root, Keyword.get(opts, :data_root))
      |> maybe_put(:scope, Keyword.get(opts, :scope))
      |> maybe_put(:evidence, Keyword.get(opts, :evidence))

    case Hypatia.OutcomeTracker.withdraw_outcome(
           Keyword.fetch!(opts, :id),
           Keyword.fetch!(opts, :reason),
           Keyword.fetch!(opts, :by),
           withdraw_opts
         ) do
      {:ok, %{status: :already_withdrawn, id: id} = result} ->
        Mix.shell().info(
          "already withdrawn: #{id} (state unchanged; attempt audit-logged) " <>
            "revision_receipt=#{inspect(result.revision_receipt)}"
        )

      {:ok, result} ->
        Mix.shell().info(
          "#{result.status}: #{result.id} " <>
            "element=#{Hypatia.WithdrawalReason.name(result.element)} " <>
            "recipe=#{result.recipe_id} " <>
            "recompute=#{inspect(result.recompute)} " <>
            "retracted_findings=#{length(result.retracted)} " <>
            "revision_receipt=#{inspect(result.revision_receipt)}"
        )

      {:error, reason} ->
        Mix.shell().error("not withdrawn: #{inspect(reason)} (nothing written)")
        exit({:shutdown, 1})
    end
  end

  defp maybe_put(opts, _key, nil), do: opts
  defp maybe_put(opts, key, value), do: Keyword.put(opts, key, value)
end
