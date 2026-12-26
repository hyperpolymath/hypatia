# SPDX-License-Identifier: MPL-2.0

defmodule Hypatia.OutcomeTracker do
  @moduledoc """
  Closes the feedback loop by recording fix outcomes and updating recipe confidence.

  Writes to:
  - verisim-data/outcomes/YYYY-MM.jsonl (append-only outcome log)
  - verisim-data/recipes/{id}.json (updated confidence scores)
  - gitbot-fleet/shared-context/learning/fix-outcomes.jsonl (fleet learning feed)
  """

  require Logger

  alias Hypatia.{ConfidenceAnnealing, Paths}

  # Bayesian confidence updating via Beta distribution
  # Prior strength controls how much weight initial confidence carries
  # relative to observed evidence. Higher = more conservative updates.
  @prior_strength 10
  @confidence_cap 0.99
  @confidence_floor 0.10
  # Bump when the admissible-evidence definition changes. Legacy states
  # without this marker are NOT trusted even if the counts happen to match.
  # Version 2: the stage follows the successes and not every outcome. A state that
  # version 1 saved is not read; it is rebuilt from the outcome log.
  @annealing_evidence_version 2

  # The fields that tie a row to its receipt (design section 3, E0-09). They are
  # set by Hypatia, or by the trusted fleet import, never by a caller of the public
  # entry: a caller who could choose an `event_id` could make the receipt of a
  # later event look like a replay, and no receipt would be written for it.
  @receipt_context_keys [
    "event_id",
    "event_id_source",
    "source_kind",
    "source_line",
    "source_row_sha256",
    "source_bot"
  ]

  # Consumer-owned v1 evidence cannot be supplied through public metadata.
  @admission_keys ~w(attempt_contract admission_version producer_assertion producer_source rescan_observation rescan_not_run observation_id attempt_event_id observer binding)

  @doc """
  Record an outcome from a fix attempt.

  Parameters:
  - recipe_id: which recipe was applied
  - repo: repository name
  - file: file that was fixed
  - outcome: :success | :failure | :false_positive
  - metadata: optional map of extra fields to merge into the record.
              Pre-existing keys (recipe_id, repo, file, outcome,
              timestamp, bot) are not overwritten by metadata.

  A caller cannot stamp a row as verified. A `"verification"` of `"verified"`
  in `metadata` is stored as `"unverified"`, and the claim is kept as
  `"claimed_verification"` so the audit trail shows it. Only a rescan of
  Hypatia (`record_and_verify/5`) and the qualified fleet import
  (`record_fleet_outcome/6`) can stamp `"verified"`.
  """
  def record_outcome(recipe_id, repo, file, outcome, metadata \\ %{}) do
    persist_outcome(
      recipe_id,
      repo,
      file,
      outcome,
      metadata
      |> canonical_fields()
      |> untrusted_verification()
      |> Map.drop(@receipt_context_keys ++ @admission_keys ++ ["fleet_import_id", "origin"]),
      true,
      :local_caller
    )
  end

  # A row field is named by a string in every stored row. A caller's map may
  # name a field by an atom, and the JSON encoder writes an atom key and an
  # atom value as the same string, so the guards below would be compared
  # against one representation and written under another. Every map that a
  # caller can hand in is therefore made canonical first. Two keys that name
  # the same field are refused: choosing between them silently could choose
  # the one that the guard did not read.
  defp canonical_fields(fields) when is_map(fields) do
    pairs = Enum.map(fields, fn {key, value} -> {field_name(key), value} end)
    names = Enum.map(pairs, &elem(&1, 0))

    if names != Enum.uniq(names) do
      raise ArgumentError,
            "two keys of a row name the same field: #{inspect(names -- Enum.uniq(names))}"
    end

    Map.new(pairs)
  end

  defp field_name(key) when is_binary(key), do: key
  defp field_name(key) when is_atom(key), do: Atom.to_string(key)

  defp field_name(key),
    do: raise(ArgumentError, "a row field is named by a string or an atom, got #{inspect(key)}")

  # The text that a value is written as. Only a string or an atom can be
  # written as the string "verified".
  defp field_text(value) when is_binary(value), do: value
  defp field_text(value) when is_atom(value), do: Atom.to_string(value)
  defp field_text(_value), do: nil

  # Two verifications are written by a trusted source only, never by a caller of
  # the public entry point:
  #   * "verified" makes a success row positive evidence (see
  #     `qualified_outcome_counts/1`): only a rescan of Hypatia or the qualified
  #     fleet import writes it;
  #   * "rollback_requested" makes a false-positive row negative evidence about a
  #     batch rollback (owner ruling 7A, 2026-11-15): only `record_batch_rollback/4`
  #     writes it, for `BatchRollback`.
  # Any other value can only lower or keep trust, and is kept.
  @trusted_only_verifications ["verified", "rollback_requested"]

  defp untrusted_verification(metadata) do
    claimed = field_text(Map.get(metadata, "verification"))

    if claimed in @trusted_only_verifications do
      Logger.warning(
        "OutcomeTracker: a caller claimed verification #{inspect(claimed)}; stored as \"unverified\""
      )

      metadata
      |> Map.put("verification", "unverified")
      |> Map.put("claimed_verification", claimed)
    else
      metadata
    end
  end

  @doc """
  Record that a batch rollback marked an outcome as a false positive. This is the
  trusted entry for `Hypatia.Safety.BatchRollback`: the public `record_outcome/5`
  rewrites a caller's `rollback_requested`, so a made-up rollback cannot be
  counted. `batch_id` must be a non-empty string; otherwise `{:error,
  :invalid_batch_id}` and nothing is written.
  """
  def record_batch_rollback(recipe_id, repo, file, batch_id) do
    if is_binary(batch_id) and String.trim(batch_id) != "" do
      persist_outcome(
        recipe_id,
        repo,
        file,
        :false_positive,
        %{
          "verification" => "rollback_requested",
          "caused_by" => "batch_rollback",
          "batch_id" => batch_id
        },
        true
      )
    else
      {:error, :invalid_batch_id}
    end
  end

  @doc """
  Import a fleet attempt without echoing it into the source fleet log. The
  provenance id makes repeat imports detectable.

  A qualified attempt (see `qualified_outcome_counts/1`) is learning evidence.
  An attempt that cannot be qualified is still stored, as an audit row: it is
  visible and countable as an attempt, and it is `ignored` by every learning
  count. The caller sets `verification` to `"no_op"`, `"unverified"` or
  `"unqualified"` for such a row.

  `audit` is a map of extra fields of the source row (for example `"verdict"`,
  `"exit_code"`, `"before_hits"` and `"after_hits"`). It is merged under the
  fields of this function: it cannot replace `fleet_import_id`, `origin` or
  `verification`, nor any field that the row always carries.
  """
  def record_fleet_outcome(recipe_id, repo, file, outcome, source_id, verification, audit \\ %{})
      when is_map(audit) do
    persist_outcome(
      recipe_id,
      repo,
      file,
      outcome,
      Map.merge(Map.drop(canonical_fields(audit), @admission_keys), %{
        "fleet_import_id" => source_id,
        "origin" => "gitbot-fleet",
        "verification" => verification
      }),
      false,
      :fleet_import
    )
  end

  @doc false
  def import_fleet_attempt(line, line_number, source_path) when is_binary(line) do
    store = capture_outcome_store()
    digest = :crypto.hash(:sha256, line) |> Base.encode16(case: :lower)

    # This entry accepts a file locator, never an admission map. The helper
    # rereads that exact row from the configured feed before constructing facts.
    Hypatia.FleetAdmission.import(line_number, source_path, digest, store.data_root, fn recipe,
                                                                                        repo,
                                                                                        file,
                                                                                        outcome,
                                                                                        verification,
                                                                                        metadata ->
      fields =
        Map.merge(metadata, %{
          "fleet_import_id" => metadata["event_id"],
          "origin" => "gitbot-fleet",
          "verification" => verification
        })

      do_persist_outcome(recipe, repo, file, outcome, fields, false, :fleet_import, store)
    end)
  end

  @doc """
  The id of an outcome row (E0-34).

  A row that has an `event_id` has that id. A legacy row that has none
  has a derived id: `legacy:` followed by the SHA-256, in lower-case
  hex, of its canonical JSON (keys sorted at every level, no spaces, as
  `jq -cS`). No row is rewritten to give it this id, and a derived id
  is not an `event_id`: it never passes `Hypatia.EventId.valid?/1`.
  Byte-identical legacy rows therefore have the same derived id and
  cannot be told apart.
  """
  def row_id(%{"event_id" => event_id}) when is_binary(event_id) and event_id != "",
    do: event_id

  def row_id(row) when is_map(row) do
    digest =
      row
      |> canonical_json()
      |> then(&:crypto.hash(:sha256, &1))
      |> Base.encode16(case: :lower)

    "legacy:" <> digest
  end

  # Canonical JSON for a stored row: object keys sorted at every level,
  # no spaces. Scalars are encoded by Jason, so a value is written the
  # same way every time the row is read.
  defp canonical_json(row) when is_map(row) do
    fields =
      row
      |> Enum.sort_by(fn {key, _value} -> to_string(key) end)
      |> Enum.map_join(",", fn {key, value} ->
        Jason.encode!(to_string(key)) <> ":" <> canonical_json(value)
      end)

    "{" <> fields <> "}"
  end

  defp canonical_json(values) when is_list(values) do
    "[" <> Enum.map_join(values, ",", &canonical_json/1) <> "]"
  end

  defp canonical_json(value), do: Jason.encode!(value)

  @doc """
  Find the outcome row with this id in the outcome log under a data
  root (E0-34). Reads only; writes no row and changes no row.

  Answers `{:ok, row}` for the one row with the id,
  `{:error, :not_found}` when no row has it, and
  `{:error, {:ambiguous, count}}` when more than one row has it, as
  byte-identical legacy rows do.
  """
  def find_row(id, data_root \\ Paths.verisimdb_data()) when is_binary(id) do
    outcomes_dir = Path.join(Path.expand(data_root), "outcomes")

    case File.ls(outcomes_dir) do
      {:ok, files} ->
        files
        |> Enum.filter(&String.ends_with?(&1, ".jsonl"))
        |> Enum.sort()
        |> Enum.reduce_while({:ok, []}, fn filename, {:ok, matches} ->
          path = Path.join(outcomes_dir, filename)

          case find_row_in_log(path, id) do
            {:ok, found} -> {:cont, {:ok, matches ++ found}}
            error -> {:halt, error}
          end
        end)
        |> case do
          {:ok, [row]} -> {:ok, row}
          {:ok, []} -> {:error, :not_found}
          {:ok, rows} -> {:error, {:ambiguous, length(rows)}}
          error -> error
        end

      {:error, :enoent} ->
        {:error, :not_found}

      {:error, reason} ->
        {:error, {:outcomes_directory, reason}}
    end
  end

  defp find_row_in_log(path, id) do
    case File.read(path) do
      {:ok, data} ->
        data
        |> String.split("\n", trim: true)
        |> Enum.reduce_while({:ok, []}, fn line, {:ok, matches} ->
          case Jason.decode(line) do
            {:ok, row} when is_map(row) ->
              if row_id(row) == id do
                {:cont, {:ok, matches ++ [row]}}
              else
                {:cont, {:ok, matches}}
              end

            _ ->
              {:halt, {:error, {:invalid_outcome_row, path}}}
          end
        end)

      {:error, reason} ->
        {:error, {:outcome_log_read, path, reason}}
    end
  end

  # --- Withdrawn evidence (E0-07) ---
  #
  # A person may withdraw an outcome row. The row stays in the log; a
  # withdrawal record is appended to `withdrawals/YYYY-MM.jsonl` under the
  # data root, and every reader of the gate loads rows through
  # `load_outcome_rows/1` (or `reject_withdrawn/2` for rows read from
  # elsewhere), which removes the withdrawn ones. Confidence, annealing
  # stage and dispatch tier are then computed again from the rows that
  # remain, never corrected in place. `find_row/2` and
  # `imported_fleet_ids/0` deliberately do not filter: a withdrawn row
  # must still be findable for audit, and a withdrawn fleet import must
  # still be recognised as a replay.
  #
  # The reason is a hybrid lattice element (`Hypatia.WithdrawalReason`):
  # a set of atomic grounds (powerset lattice) at a scope
  # (`row < outcome_set < recipe < fleet`). The element for a row is
  # the join of its withdrawal records, so a second withdrawal can
  # strengthen the first and can never weaken it; there is no
  # un-join. Provenance (`by`, `withdrawn_at`, an optional `evidence`
  # reference) is attached to each record, not part of the order, and
  # the append-only store keeps every record, so joins lose no
  # attribution. Only `:row` scope takes effect here; a wider scope
  # is refused rather than recorded with a reach nothing implements
  # (E0-33 joins onto the same lattice). Grounds do not yet change
  # the recompute beyond withdrawn-or-not: a non-bottom element
  # removes the row, whatever its grounds; decay for stale grounds
  # is not implemented and is not claimed.

  @doc "The closed set of atomic withdrawal grounds (E0-07)."
  def withdrawal_reasons, do: Hypatia.WithdrawalReason.atoms()

  @withdrawal_classifications ~w(withdrawn strengthened already_withdrawn)
  @audit_genesis String.duplicate("0", 64)

  @doc """
  The withdrawal element of each withdrawn row under a data root
  (E0-07): `%{id => Hypatia.WithdrawalReason.t()}`, the join of the
  row's audit records.

  A withdrawal record that cannot be read, does not name an id, a
  lattice element, a `by` and a time, or breaks the audit hash
  chain, is an error, never silently skipped: skipping it would
  count evidence a person withdrew.
  """
  def withdrawn_elements(data_root \\ Paths.verisimdb_data()) do
    case withdrawal_audit(data_root) do
      {:ok, entries} ->
        elements =
          Enum.reduce(entries, %{}, fn entry, acc ->
            Map.update(acc, entry.id, entry.element_after, fn existing ->
              Hypatia.WithdrawalReason.join(existing, entry.element_after)
            end)
          end)

        {:ok, elements}

      error ->
        error
    end
  end

  @doc """
  The withdrawal audit log under a data root (E0-07): every valid
  withdrawal attempt, in order, as maps with `:id`,
  `:classification` (`:withdrawn`, `:strengthened` or
  `:already_withdrawn`), `:attempted`, `:element_before`,
  `:element_after`, `:by`, `:evidence`, `:withdrawn_at` and
  `:entry_sha256`.

  The log is the withdrawal store itself
  (`withdrawals/YYYY-MM.jsonl`), append-only and hash-chained in
  the receipt pattern: each entry carries `prev_sha256` (the
  previous entry's digest, or 64 zeroes for the first) and
  `entry_sha256`, the SHA-256 of the canonical JSON of the entry
  without that field. Reading verifies the chain; a tampered,
  reordered or truncated entry is an error. A no-op attempt is
  still an entry: no-op is about state, never about the record.
  Refused attempts (unknown ground, no such row, ambiguous legacy
  id, wider scope) are not entries: the log is the record of
  withdrawals, not of malformed calls, and a refusal is returned
  to the caller synchronously with nothing written.
  """
  def withdrawal_audit(data_root \\ Paths.verisimdb_data()) do
    withdrawals_dir = Path.join(Path.expand(data_root), "withdrawals")

    case File.ls(withdrawals_dir) do
      {:ok, files} ->
        files
        |> Enum.filter(&String.ends_with?(&1, ".jsonl"))
        |> Enum.sort()
        |> Enum.reduce_while({:ok, [], @audit_genesis}, fn filename, {:ok, entries, prev} ->
          path = Path.join(withdrawals_dir, filename)

          case audit_entries_in_log(path, entries, prev) do
            {:ok, entries, prev} -> {:cont, {:ok, entries, prev}}
            error -> {:halt, error}
          end
        end)
        |> case do
          {:ok, entries, _prev} -> {:ok, entries}
          error -> error
        end

      {:error, :enoent} ->
        {:ok, []}

      {:error, reason} ->
        {:error, {:withdrawals_directory, reason}}
    end
  end

  defp audit_entries_in_log(path, entries, prev) do
    case File.read(path) do
      {:ok, data} ->
        data
        |> String.split("\n", trim: true)
        |> Enum.reduce_while({:ok, entries, prev}, fn line, {:ok, entries, prev} ->
          case audit_entry(line, path, prev) do
            {:ok, entry} -> {:cont, {:ok, entries ++ [entry], entry.entry_sha256}}
            error -> {:halt, error}
          end
        end)

      {:error, reason} ->
        {:error, {:withdrawal_log_read, path, reason}}
    end
  end

  defp audit_entry(line, path, prev) do
    with {:ok, %{"id" => id, "by" => by, "withdrawn_at" => withdrawn_at} = record}
         when is_binary(id) and id != "" and is_binary(by) and by != "" and
                is_binary(withdrawn_at) and withdrawn_at != "" <-
           Jason.decode(line),
         {:ok, element_after} <- Hypatia.WithdrawalReason.from_record(record),
         {:ok, classification} <- audit_classification(record),
         {:ok, attempted} <- audit_element(record, "attempted", element_after),
         {:ok, element_before} <- audit_element(record, "element_before", nil),
         :ok <- verify_audit_chain(record, prev) do
      {:ok,
       %{
         id: id,
         classification: classification,
         attempted: attempted,
         element_before: element_before,
         element_after: element_after,
         by: by,
         evidence: Map.get(record, "evidence"),
         withdrawn_at: withdrawn_at,
         entry_sha256: Map.get(record, "entry_sha256") || audit_digest(line)
       }}
    else
      _ -> {:error, {:invalid_withdrawal_record, path}}
    end
  end

  # Records written before the audit classification existed carry
  # none; they are read as withdrawals. New records always carry
  # one, from the closed set.
  defp audit_classification(%{"classification" => classification})
       when classification in @withdrawal_classifications do
    {:ok, String.to_existing_atom(classification)}
  end

  defp audit_classification(record) when not is_map_key(record, "classification") do
    {:ok, :withdrawn}
  end

  defp audit_classification(_record), do: {:error, :invalid_classification}

  defp audit_element(record, field, default) do
    case Map.fetch(record, field) do
      {:ok, %{"grounds" => _grounds, "scope" => _scope} = fields} ->
        # Bottom is a real before-element (the first withdrawal), so
        # this reads the fields directly rather than through
        # from_record/1, which refuses bottom as a withdrawal.
        Hypatia.WithdrawalReason.new(fields["grounds"], fields["scope"])

      {:ok, _other} ->
        {:error, {:invalid_audit_element, field}}

      :error ->
        {:ok, default}
    end
  end

  defp verify_audit_chain(record, prev) do
    case record do
      %{"prev_sha256" => ^prev, "entry_sha256" => digest} when is_binary(digest) ->
        expected =
          record
          |> Map.delete("entry_sha256")
          |> canonical_json()
          |> audit_digest()

        if digest == expected, do: :ok, else: {:error, :audit_chain_broken}

      record when not is_map_key(record, "entry_sha256") ->
        # A record written before the chain existed. It is chained
        # by the digest of its line for the next entry, so removing
        # or editing it still breaks the chain from here on.
        :ok

      _ ->
        {:error, :audit_chain_broken}
    end
  end

  defp audit_digest(bytes) do
    :crypto.hash(:sha256, bytes) |> Base.encode16(case: :lower)
  end

  @doc "The ids of the withdrawn outcome rows under a data root (E0-07)."
  def withdrawn_ids(data_root \\ Paths.verisimdb_data()) do
    case withdrawn_elements(data_root) do
      {:ok, elements} -> {:ok, MapSet.new(Map.keys(elements))}
      error -> error
    end
  end

  @doc """
  The single loader of outcome rows (E0-07): every row in the outcome
  log under a data root, with the withdrawn rows removed.

  Every reader of the gate uses this loader, or `reject_withdrawn/2`
  when its rows come from another store, so a withdrawn row is counted
  nowhere. If the withdrawal store cannot be read, no row is credited:
  the loader answers `[]` and logs the error, rather than counting
  evidence that may have been withdrawn (fail closed). Rows that do
  not decode are skipped, as the readers this loader replaces skipped
  them.
  """
  def load_outcome_rows(data_root \\ Paths.verisimdb_data()) do
    outcomes_dir = Path.join(Path.expand(data_root), "outcomes")

    rows =
      case File.ls(outcomes_dir) do
        {:ok, files} ->
          files
          |> Enum.filter(&String.ends_with?(&1, ".jsonl"))
          |> Enum.sort()
          |> Enum.flat_map(fn filename ->
            path = Path.join(outcomes_dir, filename)

            try do
              path
              |> File.stream!()
              |> Stream.map(fn line ->
                case Jason.decode(String.trim(line)) do
                  {:ok, row} when is_map(row) -> row
                  _ -> nil
                end
              end)
              |> Stream.reject(&is_nil/1)
              |> Enum.to_list()
            rescue
              File.Error -> []
            end
          end)

        {:error, _} ->
          []
      end

    reject_withdrawn(rows, data_root)
  end

  @doc """
  Remove the withdrawn rows from rows read elsewhere (E0-07), by the
  withdrawal store under a data root. Fails closed like
  `load_outcome_rows/1`: an unreadable withdrawal store credits no row.
  """
  def reject_withdrawn(rows, data_root \\ Paths.verisimdb_data()) when is_list(rows) do
    case withdrawn_ids(data_root) do
      {:ok, ids} ->
        if MapSet.size(ids) == 0 do
          rows
        else
          Enum.reject(rows, fn row ->
            is_map(row) and MapSet.member?(ids, row_id(row))
          end)
        end

      {:error, reason} ->
        Logger.error(
          "OutcomeTracker: withdrawal store unreadable (#{inspect(reason)}); " <>
            "crediting no outcome row until it is repaired"
        )

        []
    end
  end

  @doc """
  The qualified, non-withdrawn outcome set a recipe's stage and tier
  rest on (E0-33), as `%{recipe_id, row_ids, count, stage, tier,
  digest}`.

  The rows are the ones annealing counts: the recipe's rows through
  the E0-07 loader (`load_outcomes_for_recipe/2`, withdrawn rows
  already removed, fail closed on an unreadable withdrawal store),
  filtered to qualified outcomes (`qualified_outcome?/1`). `row_ids`
  are their E0-34 ids, sorted; byte-identical legacy rows keep both
  entries, as they are two rows sharing one derived id. `stage` and
  `tier` are `Hypatia.ConfidenceAnnealing`'s stage and maximum
  dispatch tier for the qualified counts, so the fact a manifest
  carries names the same stage the gate computes, never a second
  derivation of it.

  `digest` names the set at fixed size: the SHA-256, in lower-case
  hex, of the canonical JSON array of the sorted row ids
  (`Jason.encode!/1` of the sorted list; the empty set digests
  `"[]"`). Any withdrawal of a row in the set, and any new qualified
  row, moves the digest; a withdrawal in another recipe does not.
  The ids themselves stay here, as the fibre witnesses of the set;
  the manifest fact carries only the digest.
  """
  @spec outcome_set(String.t(), Path.t()) :: %{
          recipe_id: String.t(),
          row_ids: [String.t()],
          count: non_neg_integer(),
          stage: Hypatia.ConfidenceAnnealing.stage(),
          tier: :auto_execute | :review | :report_only,
          digest: String.t()
        }
  def outcome_set(recipe_id, data_root \\ Paths.verisimdb_data())
      when is_binary(recipe_id) do
    rows =
      recipe_id
      |> load_outcomes_for_recipe(data_root)
      |> Enum.filter(&qualified_outcome?/1)

    counts = qualified_outcome_counts(rows)

    state =
      ConfidenceAnnealing.from_existing(
        counts.successes,
        counts.failures,
        counts.false_positives
      )

    row_ids = rows |> Enum.map(&row_id/1) |> Enum.sort()

    %{
      recipe_id: recipe_id,
      row_ids: row_ids,
      count: length(row_ids),
      stage: state.stage,
      tier: ConfidenceAnnealing.max_dispatch_tier(state),
      digest: outcome_set_digest_for_ids(row_ids)
    }
  end

  @doc """
  The current outcome-set digest of a recipe (E0-33): the `digest`
  of `outcome_set/2`. This is the predicate a reader supplies to
  `Hypatia.Verdict.Retraction.retract/3` as `:digest_of`, so a
  `:threshold` recipe-tier fact built before a withdrawal is
  retracted and one built after it survives.
  """
  @spec outcome_set_digest(String.t(), Path.t()) :: String.t()
  def outcome_set_digest(recipe_id, data_root \\ Paths.verisimdb_data())
      when is_binary(recipe_id) do
    outcome_set(recipe_id, data_root).digest
  end

  # SHA-256 of the canonical JSON array of the sorted ids. Sorting
  # here as well as in outcome_set/2 keeps the digest a function of
  # the set, not of log order.
  defp outcome_set_digest_for_ids(row_ids) do
    :crypto.hash(:sha256, Jason.encode!(Enum.sort(row_ids)))
    |> Base.encode16(case: :lower)
  end

  @doc """
  Withdraw the outcome row with this id (E0-07).

  `reason` is a hybrid lattice element (`Hypatia.WithdrawalReason`):
  one atomic ground, grounds joined with `+`
  (`"duplicate+superseded"`), a list of grounds, or an element map.
  The `:scope` option names the scope (default `:row`; a wider
  scope is refused until E0-33 implements its reach). `by` names the
  person withdrawing it, and the `:evidence` option may carry a
  reference to the evidence for the withdrawal; both are provenance
  on the record, not part of the lattice order.

  The row stays in the log; one canonical JSON audit record
  (attempted element, classification, before/after elements, `by`,
  `evidence` when given, `grounds`/`scope` of the after element,
  `id`, hash-chain fields, `withdrawn_at`; keys sorted, no spaces)
  is appended to `withdrawals/YYYY-MM.jsonl` under the data root. The recipe's
  confidence, annealing stage and dispatch tier are computed again
  from the rows that remain, and
  `Hypatia.Safety.Quarantine.retract_dependents/2` is applied to the
  `:findings` option (default `[]`), so a finding that cited the row
  stops resting on it. No dispatch or scheduler path calls this; the
  entry point is `mix hypatia.withdraw_outcome`.

  Double withdrawal is a join, by construction, and every valid
  attempt is audit-logged (`withdrawal_audit/1`): the new element
  is joined with the row's existing element, and the attempt is
  classified `:withdrawn` (first), `:strengthened` (stronger or
  incomparable: the join applies) or `:already_withdrawn` (weaker
  or equal: a state no-op). The classification is the result's
  `:status`, distinct in each case and never an error. A no-op
  still appends its audit entry, with before and after elements
  equal; it does not re-trigger recompute or retraction, and every
  fixed point computed from the state is identical with or without
  the redundant attempt. There is no un-join: no call here can
  weaken or remove a withdrawal.

  An id no row has, an id two identical legacy rows share, an
  unknown ground, a blank `by`, or a scope wider than `:row` is an
  error and writes nothing.

  Every valid attempt also appends a revision receipt (E0-35):
  verdict `withdrawn`, its own `event_id`, parent the receipt of
  the withdrawn row, recording the element before and after the
  join, the hash-chained audit entry, the fibre (audit witnesses
  for the row) before and after, and the classification. The
  result's `:revision_receipt` is `{:ok, event_id}` of the
  revision, or `{:skipped, :no_parent_receipt}` when the row has
  no receipt to revise (a legacy row, or a receipt never written):
  then no revision is written, a log line says why, and the
  withdrawal still succeeds. A revision write that fails for
  another reason is logged and reported as `{:error, reason}` in
  the result; it never undoes the audit entry, which is the
  commit of the withdrawal.
  """
  def withdraw_outcome(id, reason, by, opts \\ [])

  def withdraw_outcome(id, reason, by, opts) when is_binary(id) and is_list(opts) do
    data_root = Keyword.get(opts, :data_root, Paths.verisimdb_data())
    findings = Keyword.get(opts, :findings, [])
    evidence = Keyword.get(opts, :evidence)
    by = if is_binary(by), do: String.trim(by), else: by

    with {:ok, element} <- withdrawal_element(reason, Keyword.get(opts, :scope)),
         :ok <- check_withdrawal_args(id, by, evidence),
         {:ok, row} <- find_row(id, data_root),
         {:ok, audit} <- withdrawal_audit(data_root) do
      existing =
        audit
        |> Enum.filter(&(&1.id == id))
        |> Enum.reduce(Hypatia.WithdrawalReason.bottom(), fn entry, acc ->
          Hypatia.WithdrawalReason.join(acc, entry.element_after)
        end)

      joined = Hypatia.WithdrawalReason.join(existing, element)

      classification =
        cond do
          joined == existing -> :already_withdrawn
          Hypatia.WithdrawalReason.bottom?(existing) -> :withdrawn
          true -> :strengthened
        end

      prev =
        case List.last(audit) do
          nil -> @audit_genesis
          entry -> entry.entry_sha256
        end

      # Every valid attempt is audit-logged, including a no-op:
      # no-op is about state, never about the record.
      case append_withdrawal(data_root, %{
             id: id,
             classification: classification,
             attempted: element,
             element_before: existing,
             element_after: joined,
             by: by,
             evidence: evidence,
             prev_sha256: prev
           }) do
        {:error, _} = error ->
          error

        {:ok, audit_entry} ->
          recipe_id = Map.get(row, "recipe_id") || Map.get(row, "pattern")

          # A no-op does not re-trigger recompute or retraction:
          # the state, and therefore every fixed point computed
          # from it, is identical with or without the redundant
          # attempt. Loader-based readers already exclude the row.
          {recompute, kept, retracted} =
            if classification == :already_withdrawn do
              {:not_retriggered, findings, []}
            else
              recompute =
                if is_binary(recipe_id) and recipe_id != "" do
                  update_recipe_confidence_from_store(recipe_id, data_root)
                else
                  :no_recipe
                end

              {kept, retracted} =
                Hypatia.Safety.Quarantine.retract_dependents(findings, data_root)

              {recompute, kept, retracted}
            end

          revision_receipt =
            write_revision_receipt(data_root, row, id, %{
              classification: classification,
              element_before: existing,
              element_after: joined,
              audit_entry: audit_entry,
              fibre_before: audit |> Enum.filter(&(&1.id == id)) |> Enum.map(& &1.entry_sha256),
              by: by
            })

          {:ok,
           %{
             status: classification,
             id: id,
             element: joined,
             recipe_id: recipe_id,
             recompute: recompute,
             kept: kept,
             retracted: retracted,
             revision_receipt: revision_receipt
           }}
      end
    end
  end

  def withdraw_outcome(_id, _reason, _by, _opts), do: {:error, :invalid_id}

  defp withdrawal_element(reason, scope) do
    with {:ok, element} <- Hypatia.WithdrawalReason.parse(reason),
         {:ok, scoped} <-
           Hypatia.WithdrawalReason.new(
             MapSet.to_list(element.grounds),
             scope || element.scope
           ) do
      if scoped.scope == :row do
        {:ok, scoped}
      else
        {:error, {:scope_not_implemented, scoped.scope}}
      end
    end
  end

  defp check_withdrawal_args(id, by, evidence) do
    cond do
      id == "" ->
        {:error, :invalid_id}

      not (is_binary(by) and by != "") ->
        {:error, :invalid_by}

      not (is_nil(evidence) or (is_binary(evidence) and evidence != "")) ->
        {:error, :invalid_evidence}

      true ->
        :ok
    end
  end

  defp append_withdrawal(data_root, attempt) do
    now = DateTime.utc_now()
    month = String.pad_leading("#{now.month}", 2, "0")
    path = Path.join([Path.expand(data_root), "withdrawals", "#{now.year}-#{month}.jsonl"])

    record =
      %{
        "attempted" => Hypatia.WithdrawalReason.to_record_fields(attempt.attempted),
        "by" => attempt.by,
        "classification" => Atom.to_string(attempt.classification),
        "element_after" => Hypatia.WithdrawalReason.to_record_fields(attempt.element_after),
        "element_before" => Hypatia.WithdrawalReason.to_record_fields(attempt.element_before),
        "id" => attempt.id,
        "prev_sha256" => attempt.prev_sha256,
        "withdrawn_at" => DateTime.to_iso8601(now)
      }
      |> Map.merge(Hypatia.WithdrawalReason.to_record_fields(attempt.element_after))
      |> then(fn record ->
        if attempt.evidence,
          do: Map.put(record, "evidence", attempt.evidence),
          else: record
      end)

    record = Map.put(record, "entry_sha256", audit_digest(canonical_json(record)))

    line =
      case File.read(path) do
        {:ok, data} -> data |> String.split("\n", trim: true) |> length() |> Kernel.+(1)
        {:error, _} -> 1
      end

    with :ok <- File.mkdir_p(Path.dirname(path)),
         :ok <- File.write(path, canonical_json(record) <> "\n", [:append, :utf8]) do
      {:ok,
       %{
         entry_sha256: record["entry_sha256"],
         prev_sha256: attempt.prev_sha256,
         log: "withdrawals/#{now.year}-#{month}.jsonl",
         line: Integer.to_string(line)
       }}
    end
  end

  # E0-35: the revision receipt of a withdrawal attempt. The audit
  # entry is already the commit; a row with no receipt (a legacy
  # row has no event_id a parent could name, or the receipt was
  # never written) gets no revision, the log says why, and the
  # withdrawal stands.
  defp write_revision_receipt(data_root, row, id, attempt) do
    case Map.get(row, "event_id") do
      event_id when is_binary(event_id) and event_id != "" ->
        ctx = %{
          event_id: Hypatia.EventId.generate(),
          classification: attempt.classification,
          element_before: attempt.element_before,
          element_after: attempt.element_after,
          audit_entry_sha256: attempt.audit_entry.entry_sha256,
          audit_prev_sha256: attempt.audit_entry.prev_sha256,
          fibre_before: attempt.fibre_before,
          fibre_after: attempt.fibre_before ++ [attempt.audit_entry.entry_sha256],
          by: attempt.by,
          source_log: attempt.audit_entry.log,
          source_line: attempt.audit_entry.line
        }

        case Hypatia.Receipt.write_withdrawal(data_root, event_id, ctx) do
          {:ok, receipt} ->
            {:ok, receipt["event_id"]}

          {:error, :no_parent_receipt} ->
            Logger.warning(
              "withdrawal_revision_receipt_skipped id=#{id} reason=no_parent_receipt: " <>
                "the row has no receipt to revise; the withdrawal is audit-logged"
            )

            {:skipped, :no_parent_receipt}

          {:error, reason} ->
            Logger.warning(
              "withdrawal_revision_receipt_failed id=#{id} reason=#{inspect(reason)}: " <>
                "the withdrawal is audit-logged"
            )

            {:error, reason}
        end

      _legacy ->
        Logger.warning(
          "withdrawal_revision_receipt_skipped id=#{id} reason=no_parent_receipt: " <>
            "a legacy row has no event_id and no receipt to revise; " <>
            "the withdrawal is audit-logged"
        )

        {:skipped, :no_parent_receipt}
    end
  end

  @doc """
  IDs already imported from fleet, read from the append-only destination so
  a scheduler restart cannot turn one attempt into repeated training examples.
  """
  def imported_fleet_ids do
    outcomes_dir = Path.expand(Paths.outcomes())

    case File.ls(outcomes_dir) do
      {:ok, files} ->
        files
        |> Enum.filter(&String.ends_with?(&1, ".jsonl"))
        |> Enum.sort()
        |> Enum.reduce_while({:ok, MapSet.new()}, fn filename, {:ok, seen} ->
          path = Path.join(outcomes_dir, filename)

          case File.read(path) do
            {:ok, data} ->
              case imported_ids_in_log(data, path, seen) do
                {:ok, ids} -> {:cont, {:ok, ids}}
                error -> {:halt, error}
              end

            {:error, reason} ->
              {:halt, {:error, {:outcome_log_read, path, reason}}}
          end
        end)

      {:error, :enoent} ->
        {:ok, MapSet.new()}

      {:error, reason} ->
        {:error, {:outcomes_directory, reason}}
    end
  end

  defp imported_ids_in_log(data, path, seen) do
    data
    |> String.split("\n", trim: true)
    |> Enum.reduce_while({:ok, seen}, fn line, {:ok, ids} ->
      if String.contains?(line, ~s("fleet_import_id")) do
        case Jason.decode(line) do
          {:ok, %{"fleet_import_id" => id}} when is_binary(id) and id != "" ->
            {:cont, {:ok, MapSet.put(ids, id)}}

          _ ->
            {:halt, {:error, {:invalid_fleet_import_record, path}}}
        end
      else
        {:cont, {:ok, ids}}
      end
    end)
  end

  defp persist_outcome(
         recipe_id,
         repo,
         file,
         outcome,
         metadata,
         publish_to_fleet?,
         kind \\ :local_caller
       ) do
    do_persist_outcome(
      recipe_id,
      repo,
      file,
      outcome,
      metadata,
      publish_to_fleet?,
      kind,
      capture_outcome_store()
    )
  end

  defp do_persist_outcome(
         recipe_id,
         repo,
         file,
         outcome,
         metadata,
         publish_to_fleet?,
         kind,
         store
       ) do
    now = DateTime.utc_now() |> DateTime.to_iso8601()
    outcome_str = Atom.to_string(outcome)

    base = %{
      "pattern_id" => pattern_label(metadata),
      "match_kind" => match_kind_label(metadata),
      "recipe_id" => recipe_id,
      "repo" => repo,
      "file" => file,
      "outcome" => outcome_str,
      "timestamp" => now,
      "bot" => "hypatia"
    }

    record = metadata |> Map.merge(base) |> with_event_identity(kind)

    case write_outcome_log(record, store) do
      :ok ->
        # The row is the commit of the event; its receipt is written next, into the
        # store that the row was written into, and before the derived updates. A
        # failed receipt write never hides the committed event from the caller: it
        # is logged as receipt_pending and written when the recipe is next
        # recomputed (`update_recipe_confidence/1`).
        write_receipt(store, record)

        if publish_to_fleet?, do: write_fleet_outcome(record)

        if qualified_outcome?(record) do
          case do_update_annealing_state(recipe_id, outcome, store, fn -> :ok end) do
            {:ok, _state} ->
              :ok

            {:error, reason} ->
              Logger.warning("Outcome logged; annealing update pending: #{inspect(reason)}")
          end
        end

        # The event is committed even when the derived recipe summary is
        # temporarily unavailable. The LearningScheduler retries that recipe
        # from the durable log on the next cycle. A fleet audit row is not
        # evidence, so it does not recompute a recipe.
        unless fleet_audit_row?(record) do
          case do_update_recipe_confidence(recipe_id, store, fn -> :ok end) do
            {:error, reason} ->
              Logger.warning("Outcome logged; recipe update pending: #{inspect(reason)}")

            :recipe_not_found ->
              Logger.warning("Outcome logged; recipe not yet registered: #{recipe_id}")

            _ ->
              :ok
          end
        end

        Hypatia.Telemetry.outcome_recorded(
          recipe_id: recipe_id,
          repo: repo,
          outcome: outcome_str,
          verification: Map.get(metadata, "verification", "unverified")
        )

        Logger.info("Outcome recorded: #{recipe_id} in #{repo}/#{file} -> #{outcome_str}")
        {:ok, record}

      {:error, reason} ->
        Logger.error("Outcome not persisted: #{inspect(reason)}")
        {:error, {:outcome_log_write, reason}}
    end
  end

  # Every row carries the identity of its event and where it came from. The id is
  # minted by Hypatia (profile T, `Hypatia.EventId`). Only the trusted fleet import
  # may bring a producer's id, and only a valid one.
  defp with_event_identity(record, kind) do
    producer_id = Map.get(record, "event_id")

    {id, source} =
      if kind == :fleet_import and Hypatia.EventId.valid?(producer_id),
        do: {producer_id, "producer"},
        else: {Hypatia.EventId.generate(), "hypatia"}

    record
    |> Map.put("event_id", id)
    |> Map.put("event_id_source", source)
    |> Map.put("source_kind", Atom.to_string(kind))
  end

  # E0-18: the pattern that the row is about, and the kind of match that chose its
  # recipe. They are labels, and they change no credit. A label that is not valid
  # is not stored: a pattern id is text that is not blank, and a kind is one of
  # the 3 that the matcher makes. No kind means "unknown", never "exact".
  @match_kinds ~w(exact category fuzzy)

  defp pattern_label(metadata) do
    case label_text(Map.get(metadata, "pattern_id")) do
      nil ->
        nil

      text ->
        case String.trim(text) do
          "" -> nil
          trimmed -> trimmed
        end
    end
  end

  defp match_kind_label(metadata) do
    case label_text(Map.get(metadata, "match_kind")) do
      kind when kind in @match_kinds -> kind
      _ -> "unknown"
    end
  end

  # Text, or an atom that is not nil or a boolean ("nil" is not a pattern id).
  defp label_text(value) when is_binary(value), do: value

  defp label_text(value) when is_atom(value) and value not in [nil, true, false],
    do: Atom.to_string(value)

  defp label_text(_value), do: nil

  defp write_receipt(store, record) do
    case Hypatia.Receipt.write(store.data_root, record) do
      :ok ->
        :ok

      {:error, reason} ->
        Hypatia.Receipt.report_failure(Map.get(record, "event_id"), reason)
    end
  rescue
    error ->
      Logger.warning(
        "receipt_pending event_id=#{Map.get(record, "event_id")} reason=#{Exception.message(error)}"
      )
  end

  # Write the receipts that a failed write left missing, into the store that the
  # recipe is recomputed in. It never raises.
  defp repair_receipts(recipe_id, store) do
    case Hypatia.Receipt.repair_with_status(store.data_root, recipe_id) do
      %{pending: 0} -> :ok
      %{pending: failed} -> {:error, {:receipt_repair_pending, failed}}
    end
  rescue
    error ->
      Logger.warning("receipt repair failed for #{recipe_id}: #{Exception.message(error)}")
      {:error, {:receipt_repair_failed, Exception.message(error)}}
  end

  # A row that the fleet import stored without qualifying it.
  defp fleet_audit_row?(record) do
    Map.get(record, "origin") == "gitbot-fleet" and not qualified_outcome?(record)
  end

  @doc false
  def qualified_outcome?(record) when is_map(record) do
    counts = qualified_outcome_counts([record])
    counts.successes + counts.failures + counts.false_positives == 1
  end

  @doc """
  Verify a fix by re-scanning the target repo and checking if the weak point is gone.

  Runs panic-attacker assail on the specific repo, then checks if the original
  pattern still appears in the results. The scan is judged by the category AND
  the file of the fix (owner ruling 8A, E0-26):

    * a weak point of `category` in `file` AT `line` means the fix did not hold:
      `:still_present`. The scan's own `file` and `line` fields are compared, after a
      leading `./` is removed; `location` is not parsed.
    * a weak point of `category` in `file` that is not at `line` (or when no `line` is
      given, or the weak point has none) cannot be told from the finding that was
      fixed: `:ambiguous`, no verification, no credit and no blame (owner ruling of
      2026-11-18, fail closed; E0-22). Lines move when a fix edits a file, so only a
      match refutes and a mismatch never verifies.
    * a weak point of `category` only in another file does not refute a fix of
      this file: `:verified`.
    * a weak point of `category` that names no file cannot be placed, so the scan
      gives no verification: `:cannot_locate`. It is never a guess.
    * `file` of `nil`, `""` or `"."` is a fix at repository level, and keeps the
      old rule: the category alone.

  `verify_fix/3` means "no file". Returns `:verified`, `:still_present`,
  `:ambiguous`, `:cannot_locate`, or `:scan_failed`.
  """
  def verify_fix(repo_path, pattern_id, category, file \\ nil, line \\ nil) do
    result = do_verify_fix(repo_path, pattern_id, category, file, line)

    Hypatia.Telemetry.verification_result(
      recipe_id: pattern_id,
      repo: Path.basename(repo_path),
      verdict: result
    )

    result
  end

  @doc false
  def observe_fleet_target(repo_path, category, file, line) do
    case System.find_executable("panic-attack") do
      nil ->
        {:not_run, :scanner_unavailable}

      executable ->
        try do
          result =
            System.cmd(executable, ["assail", repo_path, "--output-format", "json", "--quiet"],
              stderr_to_stdout: true
            )

          verdict =
            case result do
              {output, 0} ->
                case Jason.decode(output) do
                  {:ok, %{"weak_points" => points}} when is_list(points) ->
                    if Enum.all?(points, &is_map/1),
                      do: judge(points, category, file, line),
                      else: :scan_failed

                  _ ->
                    :scan_failed
                end

              _ ->
                :scan_failed
            end

          {:ran, verdict}
        rescue
          error in ErlangError ->
            if error.original in [:enoent, :eacces],
              do: {:not_run, :scanner_unavailable},
              else: reraise(error, __STACKTRACE__)
        end
    end
  end

  defp do_verify_fix(repo_path, pattern_id, category, file, line) do
    # An absent scanner is an absent verifier: no verification, and no crash.
    result =
      try do
        System.cmd("panic-attack", ["assail", repo_path, "--output-format", "json", "--quiet"],
          stderr_to_stdout: true
        )
      rescue
        e in ErlangError ->
          if e.original == :enoent, do: :scanner_absent, else: reraise(e, __STACKTRACE__)
      end

    case result do
      :scanner_absent ->
        Logger.error("Re-scan unavailable: panic-attack is not on PATH")
        :scan_failed

      {output, 0} ->
        case Jason.decode(output) do
          {:ok, scan} ->
            weak_points = Map.get(scan, "weak_points", [])

            case judge(weak_points, category, file, line) do
              :still_present ->
                Logger.warning(
                  "Verification FAILED for #{pattern_id} in #{repo_path} -- pattern still present"
                )

                :still_present

              :verified ->
                Logger.info(
                  "Verification PASSED for #{pattern_id} in #{repo_path} -- pattern removed"
                )

                :verified

              :cannot_locate ->
                Logger.warning(
                  "Verification SKIPPED for #{pattern_id} in #{repo_path} -- the scan names a " <>
                    "weak point of the category and does not say which file it is in"
                )

                :cannot_locate

              :ambiguous ->
                Logger.warning(
                  "Verification SKIPPED for #{pattern_id} in #{repo_path} -- the file still has a " <>
                    "weak point of the category that the scan cannot tell from the fixed finding"
                )

                :ambiguous
            end

          {:error, _} ->
            Logger.error("Failed to parse re-scan output for #{repo_path}")
            :scan_failed
        end

      {_output, _code} ->
        Logger.error("Re-scan failed for #{repo_path}")
        :scan_failed
    end
  end

  # What the scan says about the fix (owner ruling 8A, E0-26). A weak point of the
  # category in THIS file refutes the fix; one in another file does not. A weak
  # point of the category that names no file (panic-attack leaves `file` out when
  # it has none) cannot be placed, so it neither refutes nor verifies: unless a
  # weak point of the category in this file already refutes the fix, the scan gives
  # no verification. A fix at repository level (no file, "." or empty) keeps the
  # old rule: the category alone.
  defp judge(weak_points, category, file, line) do
    in_category = Enum.filter(weak_points, &(Map.get(&1, "category", "") == category))
    in_file = Enum.filter(in_category, &same_file?(Map.get(&1, "file"), file))

    cond do
      in_category == [] ->
        :verified

      repo_level?(file) ->
        :still_present

      # The finding that the fix was meant to remove is still there: same file, same line.
      line != nil and Enum.any?(in_file, &same_line?(Map.get(&1, "line"), line)) ->
        :still_present

      # Another weak point of the category in this file that the scan cannot tell from the
      # fixed finding: no credit, no blame.
      in_file != [] ->
        :ambiguous

      Enum.any?(in_category, &(not is_binary(Map.get(&1, "file")))) ->
        :cannot_locate

      true ->
        :verified
    end
  end

  # The line of a weak point: a number, or text that is one. Anything else is no line.
  defp same_line?(scanned, line) when is_integer(line), do: parse_line(scanned) == line
  defp same_line?(_scanned, _line), do: false

  defp parse_line(n) when is_integer(n), do: n

  defp parse_line(text) when is_binary(text) do
    case Integer.parse(String.trim(text)) do
      {n, ""} -> n
      _ -> nil
    end
  end

  defp parse_line(_other), do: nil

  defp repo_level?(nil), do: true
  defp repo_level?(file), do: normalise_file(file) in ["", "."]

  defp same_file?(scanned, file) when is_binary(scanned) and is_binary(file),
    do: normalise_file(scanned) == normalise_file(file)

  defp same_file?(_scanned, _file), do: false

  # A leading "./" does not make a different file. `location` is not parsed:
  # panic-attack gives the structured `file`.
  defp normalise_file(file) when is_binary(file) do
    file |> String.trim() |> String.replace_prefix("./", "")
  end

  defp normalise_file(_other), do: ""

  @doc """
  Canonical entry point for the dispatch-runner / external automaton
  *after* a fix has been applied to a repo.

  This is the default-verify variant: unlike `record_outcome/5` (which is
  intentionally unverified, used by replay and rollback paths), this
  always attempts a post-fix re-scan via panic-attack when `outcome` is
  `:success`. It auto-derives the `category` and `pattern_id` from the
  recipe registry, so callers don't have to thread them through.

  Failure to derive `category` (recipe not found / no `target_categories`)
  and no `:category` from the caller: no rescan runs, and the outcome is
  recorded with `"verification" = "scan_skipped"` and the result
  `:not_verified`, so the outcome is still recorded and the verification gap
  is auditable. A scan cannot show that a weak point of no named category is
  gone.

  Returns `{:ok, record, verification}` where verification is one of
  `:verified | :false_positive | :scan_unavailable | :not_verified`.
  `:not_verified` also covers a rescan that cannot say which file a weak point
  of the category is in (recorded as `scan_skipped`; see `verify_fix/4`).
  """
  def record_outcome_for_fix(recipe_id, repo, file, outcome, opts \\ []) do
    derived =
      case derive_verify_opts(recipe_id, repo, opts) do
        {:ok, derived_opts} -> Keyword.merge(derived_opts, opts)
        # No category could be derived. `record_and_verify/5` then rescans only
        # if the caller named a category, and records `scan_skipped` if not.
        {:error, _reason} -> opts
      end

    record_and_verify(recipe_id, repo, file, outcome, Keyword.put(derived, :verify, true))
  end

  defp category_named?(category), do: is_binary(category) and String.trim(category) != ""

  defp derive_verify_opts(recipe_id, repo, opts) do
    cond do
      Keyword.has_key?(opts, :category) and Keyword.has_key?(opts, :repo_path) ->
        {:ok, opts}

      true ->
        recipe_path = find_recipe_file(recipe_id)

        case recipe_path && File.read(recipe_path) do
          {:ok, content} ->
            case Jason.decode(content) do
              {:ok, recipe} ->
                cats = Map.get(recipe, "target_categories", [])

                category =
                  Keyword.get(opts, :category, List.first(cats) || "")

                repos_dir = System.get_env("HYPATIA_REPOS_DIR", File.cwd!())

                repo_path =
                  Keyword.get(opts, :repo_path, Path.join(repos_dir, repo))

                {:ok,
                 [
                   category: category,
                   pattern_id: Keyword.get(opts, :pattern_id, recipe_id),
                   repo_path: repo_path
                 ]}

              _ ->
                {:error, :recipe_unparseable}
            end

          _ ->
            {:error, :recipe_not_found}
        end
    end
  end

  @doc """
  Record an outcome and optionally verify the fix by re-scanning.

  Low-level: prefer `record_outcome_for_fix/5` from external runners
  (it auto-derives `category` from the recipe registry). This entry
  point is for in-tree call sites that already have those fields in
  hand.

  If `verify: true` is passed, runs `panic-attacker` against the repo
  after recording the outcome. The rescan judges the fix by its category and
  by `file` (see `verify_fix/4`): a weak point of the category in another file
  does not refute it. The verification verdict is persisted on every branch
  (verified / still_present / scan_failed / unverified, and `scan_skipped`
  when the scan cannot say which file a weak point is in) so `recipe_health/1`
  can compute meaningful aggregates.

  `:metadata` (a map) is merged into each row that this function writes.
  A key that the function sets itself, such as `"verification"`, wins over
  the map, so the map can add a field but cannot change what the rescan found.
  """
  def record_and_verify(recipe_id, repo, file, outcome, opts \\ []) do
    extra =
      opts
      |> Keyword.get(:metadata, %{})
      |> canonical_fields()
      |> Map.drop(@receipt_context_keys ++ @admission_keys ++ ["fleet_import_id", "origin"])

    category = Keyword.get(opts, :category, "")
    verify_requested? = Keyword.get(opts, :verify, false) and outcome == :success

    # The outcome head learns only from rows that name their category.
    extra = if category_named?(category), do: Map.put(extra, "category", category), else: extra

    # A rescan runs only when it can name the category that it looks for.
    # With a blank category, `verify_fix/4` would find no weak point of that
    # category in any scan and answer `:verified`.
    if verify_requested? and category_named?(category) do
      repos_dir = System.get_env("HYPATIA_REPOS_DIR", File.cwd!())
      repo_path = Keyword.get(opts, :repo_path, Path.join(repos_dir, repo))
      pattern_id = Keyword.get(opts, :pattern_id, "")

      case verify_fix(repo_path, pattern_id, category, file, Keyword.get(opts, :line)) do
        result when result in [:cannot_locate, :ambiguous] ->
          # The scan cannot say which file, or cannot tell the finding that was fixed from
          # another one of the same category in the file: no verification, no credit and
          # no blame, and the gap is recorded, as for a blank category.
          {:ok, record} =
            record_outcome(
              recipe_id,
              repo,
              file,
              outcome,
              Map.merge(extra, %{"verification" => "scan_skipped"})
            )

          {:ok, record, :not_verified}

        :verified ->
          # Record success WITH the verification stamp so recipe_health
          # can distinguish verified-clean fixes from un-verified ones.
          {:ok, record} =
            record_rescanned_outcome(
              recipe_id,
              repo,
              file,
              outcome,
              Map.merge(extra, %{"verification" => "verified"})
            )

          {:ok, record, :verified}

        :still_present ->
          Logger.warning(
            "Fix claimed success but pattern still present -- recording false_positive"
          )

          # Both records are tagged so the trail is explicit: the claimed
          # success was actually a false positive, surfaced by re-scan.
          {:ok, _} =
            record_outcome(
              recipe_id,
              repo,
              file,
              outcome,
              Map.merge(extra, %{"verification" => "still_present"})
            )

          {:ok, record} =
            record_outcome(
              recipe_id,
              repo,
              file,
              :false_positive,
              Map.merge(extra, %{
                "verification" => "still_present",
                "caused_by" => "post_fix_rescan"
              })
            )

          {:ok, record, :false_positive}

        :scan_failed ->
          # The fix may or may not have worked; we just couldn't verify.
          # Recording the outcome with the scan_failed marker preserves
          # the distinction from "verified clean" without penalising the
          # recipe in confidence updates.
          {:ok, record} =
            record_outcome(
              recipe_id,
              repo,
              file,
              outcome,
              Map.merge(extra, %{"verification" => "scan_failed"})
            )

          {:ok, record, :scan_unavailable}
      end
    else
      # Unverified outcome (or non-success): record as before, with the
      # explicit "unverified" marker so verification_rate aggregates can
      # tell the difference between "verification wasn't attempted" and
      # "verification was attempted and failed".
      {:ok, record} =
        record_outcome(
          recipe_id,
          repo,
          file,
          outcome,
          Map.merge(extra, %{
            "verification" =>
              cond do
                outcome == :failure -> "failed"
                verify_requested? -> "scan_skipped"
                true -> "unverified"
              end
          })
        )

      {:ok, record, :not_verified}
    end
  end

  # The one path that may stamp "verified": `record_and_verify/5` calls it only
  # after `verify_fix/3` found the weak point of a named category gone.
  defp record_rescanned_outcome(recipe_id, repo, file, outcome, metadata) do
    persist_outcome(recipe_id, repo, file, outcome, metadata, true, :local_rescan)
  end

  @doc """
  Recalculate confidence for a recipe based on all recorded outcomes.
  Updates the recipe JSON file in verisim-data/recipes/.

  Captures the data root and explicit annealing override once. All evidence and
  write paths remain bound to those directories. An observed configuration
  change returns {:error, {:outcome_store_changed, captured, current}}.
  Write failures remain errors. The annealing and recipe writes are not an
  atomic multi-file transaction; a later refusal can leave an earlier A write,
  but cannot redirect that operation to B.

  Missing receipts are repaired before recomputation. A retryable repair failure
  does not block the derived update, but remains an error so the scheduler keeps
  the recipe pending even when its scalar confidence was successfully persisted.
  Final receipt refusals remain logged and do not themselves schedule retries.
  """
  def update_recipe_confidence(recipe_id) do
    store = capture_outcome_store()
    receipt_result = repair_receipts(recipe_id, store)
    confidence_result = do_update_recipe_confidence(recipe_id, store, fn -> :ok end)

    case receipt_result do
      :ok -> confidence_result
      error -> error
    end
  end

  # The barrier is a deterministic control seam; production uses the same
  # transaction with a no-op barrier. It runs after evidence/encoding and before
  # the first write, and cannot bypass the captured-source checks.
  @doc false
  def update_recipe_confidence(recipe_id, before_persist) when is_function(before_persist, 0) do
    do_update_recipe_confidence(recipe_id, capture_outcome_store(), before_persist)
  end

  # Recompute one recipe in an explicitly named store (E0-07): the
  # withdrawal path names its data root, which need not be the
  # configured one, so this store is not checked against the runtime
  # configuration the way a captured store is.
  @doc false
  def update_recipe_confidence_from_store(recipe_id, data_root) do
    data_root = Path.expand(data_root)

    if data_root == Path.expand(Paths.verisimdb_data()) do
      # The configured store gets the full path, receipt repair
      # included.
      update_recipe_confidence(recipe_id)
    else
      store = %{
        data_root: data_root,
        annealing_dir: Path.join(data_root, "annealing-states"),
        captured: false
      }

      do_update_recipe_confidence(recipe_id, store, fn -> :ok end)
    end
  end

  defp do_update_recipe_confidence(recipe_id, store, before_persist) do
    with :ok <- ensure_outcome_store(store) do
      outcomes = load_outcomes_for_recipe(recipe_id, store.data_root)

      case find_recipe_file(recipe_id, store.data_root) do
        nil ->
          if Enum.empty?(outcomes) do
            :no_outcomes
          else
            Logger.warning("No recipe file found for #{recipe_id}")
            :recipe_not_found
          end

        recipe_path ->
          # An empty remainder still recomputes (E0-07): withdrawing
          # the last row returns the recipe to its prior and to
          # :nascent, rather than leaving the withdrawn row's
          # confidence standing in the recipe file.
          update_confidence_file(recipe_id, recipe_path, outcomes, store, before_persist)
      end
    end
  end

  defp update_confidence_file(recipe_id, recipe_path, outcomes, store, before_persist) do
    with {:ok, content} <- File.read(recipe_path),
         {:ok, recipe} when is_map(recipe) <- Jason.decode(content) do
      counts = qualified_outcome_counts(outcomes)
      successes = counts.successes
      failures = counts.failures
      false_positives = counts.false_positives
      qualified_total = qualified_count(counts)

      # Re-evaluation keeps the fixed prior and the same qualified evidence
      # snapshot for both confidence and annealing.
      base_confidence = Map.get(recipe, "confidence_prior", Map.get(recipe, "confidence", 0.5))

      raw_confidence =
        if qualified_total == 0 do
          base_confidence
        else
          bayesian_update(base_confidence, successes, failures + false_positives)
        end

      saved = read_saved_annealing_state(recipe_id, store)
      annealing_state = reconcile_annealing_state(saved, counts)

      new_confidence =
        if qualified_total == 0 do
          base_confidence
        else
          ConfidenceAnnealing.anneal(raw_confidence, annealing_state)
        end

      updated_recipe =
        recipe
        |> Map.put("confidence_prior", base_confidence)
        |> Map.put("confidence", Float.round(new_confidence, 4))
        |> Map.put("confidence_raw", Float.round(raw_confidence, 4))
        |> Map.put("successful_fixes", successes)
        |> Map.put("failed_fixes", failures)
        |> Map.put("false_positives", false_positives)
        |> Map.put("total_attempts", length(outcomes))
        |> Map.put("unqualified_attempts", counts.ignored)
        |> Map.put("annealing", ConfidenceAnnealing.summary(annealing_state))

      with {:ok, json} <- Jason.encode(updated_recipe, pretty: true),
           :ok <- before_store_persist(store, before_persist),
           :ok <- persist_reconciled_annealing(recipe_id, saved, annealing_state, counts, store),
           :ok <- ensure_outcome_store(store),
           :ok <- File.write(recipe_path, json <> "\n"),
           :ok <- ensure_outcome_store(store) do
        Logger.info("Updated #{recipe_id} confidence: #{base_confidence} -> #{new_confidence}")
        {:ok, new_confidence}
      else
        {:error, reason} = error ->
          Logger.warning("Failed to persist recipe confidence: #{inspect(reason)}")
          error
      end
    else
      {:ok, _non_object} ->
        {:error, :invalid_recipe_object}

      {:error, reason} = error ->
        Logger.error("Failed to read recipe confidence input: #{inspect(reason)}")
        error
    end
  end

  @doc false
  def qualified_outcome_counts(outcomes) when is_list(outcomes) do
    Enum.reduce(outcomes, %{successes: 0, failures: 0, false_positives: 0, ignored: 0}, fn row,
                                                                                           acc ->
      case row do
        %{"attempt_contract" => _} ->
          # Tagged producer bytes cannot stamp themselves as an admission.
          %{acc | ignored: acc.ignored + 1}

        %{"admission_version" => "fleet-attempt/1"} ->
          # v1 has no implemented snapshot binding. Neither a success claim nor
          # an adverse current-target rescan can contribute positive/FP weight.
          if canonical_fleet_admission?(row) and qualified_fleet_failure?(row),
            do: %{acc | failures: acc.failures + 1},
            else: %{acc | ignored: acc.ignored + 1}

        %{"admission_version" => _} ->
          %{acc | ignored: acc.ignored + 1}

        %{"outcome" => "success", "verification" => "verified"} ->
          %{acc | successes: acc.successes + 1}

        %{"outcome" => "failure", "verification" => v}
        when v in ["failed", "incomplete", "verified"] ->
          %{acc | failures: acc.failures + 1}

        %{
          "outcome" => "false_positive",
          "verification" => "rollback_requested",
          "caused_by" => "batch_rollback",
          "batch_id" => batch_id
        }
        when is_binary(batch_id) and batch_id != "" ->
          %{acc | false_positives: acc.false_positives + 1}

        %{"outcome" => "false_positive", "verification" => v}
        when v in ["still_present", "verified"] ->
          %{acc | false_positives: acc.false_positives + 1}

        _ ->
          %{acc | ignored: acc.ignored + 1}
      end
    end)
  end

  defp qualified_fleet_failure?(%{
         "outcome" => "failure",
         "verification" => "failed",
         "producer_assertion" => %{
           "verdict" => "failed",
           "outcome" => "failure",
           "exit_code" => code
         }
       })
       when is_integer(code) and code != 0, do: true

  defp qualified_fleet_failure?(%{
         "outcome" => "failure",
         "verification" => "incomplete",
         "producer_assertion" => %{
           "verdict" => "incomplete",
           "outcome" => outcome,
           "after_hits" => hits
         }
       })
       when outcome in ["success", "failure"] and is_integer(hits) and hits > 0, do: true

  defp qualified_fleet_failure?(_), do: false

  @doc false
  def canonical_fleet_admission?(row) when is_map(row) do
    source = row["producer_source"]
    assertion = row["producer_assertion"]
    id = row["event_id"]

    row["admission_version"] == "fleet-attempt/1" and
      not Map.has_key?(row, "attempt_contract") and Hypatia.EventId.valid?(id) and
      row["event_id_source"] == "producer" and row["fleet_import_id"] == id and
      row["bot"] == "hypatia" and row["origin"] == "gitbot-fleet" and
      row["source_kind"] == "fleet_import" and is_map(assertion) and
      assertion["attempt_contract"] == "fleet-attempt/1" and assertion["event_id"] == id and
      assertion["bot"] == "dispatch-runner" and is_map(source) and
      source["bot"] == "dispatch-runner" and is_binary(source["path"]) and
      Path.type(source["path"]) == :absolute and
      source["log"] == "shared-context/learning/fix-outcomes.jsonl" and
      is_integer(source["line"]) and source["line"] > 0 and
      is_binary(source["row_sha256"]) and Regex.match?(~r/\A[0-9a-f]{64}\z/, source["row_sha256"])
  end

  def canonical_fleet_admission?(_), do: false

  @doc """
  Bayesian confidence update using Beta distribution conjugate prior.

  The recipe's initial confidence is treated as the prior mean of a Beta(alpha, beta)
  distribution. Each success increments alpha, each failure increments beta.
  The posterior mean (alpha / (alpha + beta)) is the updated confidence.

  Properties:
  - With no observations, returns the prior (initial confidence)
  - Many successes push confidence toward 1.0, but asymptotically
  - A single failure among many successes has proportional (not outsized) impact
  - Small sample sizes preserve uncertainty (stay close to prior)
  - @prior_strength controls how conservative updates are
  """
  def bayesian_update(prior_confidence, successes, failures) do
    # Convert prior confidence to Beta distribution parameters
    # prior_confidence = alpha / (alpha + beta), with alpha + beta = @prior_strength
    alpha_prior = prior_confidence * @prior_strength
    beta_prior = (1.0 - prior_confidence) * @prior_strength

    # Posterior = prior + observations (conjugate update)
    alpha_posterior = alpha_prior + successes
    beta_posterior = beta_prior + failures

    # Posterior mean
    posterior = alpha_posterior / (alpha_posterior + beta_posterior)

    posterior
    |> max(@confidence_floor)
    |> min(@confidence_cap)
  end

  @doc """
  Check if confidence for a recipe is trending up or down.
  Returns :improving, :declining, or :stable.
  """
  def confidence_trend(recipe_id) do
    # A fleet audit row is stored but is not evidence (it can carry the legacy
    # outcome "success"), so it is neither a success here nor a row that can
    # push evidence out of the window below.
    outcomes = recipe_id |> load_outcomes_for_recipe() |> Enum.reject(&fleet_audit_row?/1)

    if length(outcomes) < 3 do
      :insufficient_data
    else
      # Look at last 10 outcomes
      recent = Enum.take(outcomes, -10)

      success_rate =
        Enum.count(recent, fn o -> Map.get(o, "outcome") == "success" end) / length(recent)

      cond do
        success_rate >= 0.8 -> :improving
        success_rate <= 0.4 -> :declining
        true -> :stable
      end
    end
  end

  # ─── Closed-loop verification metric ───────────────────────────────────

  @doc """
  Per-recipe verification rate.

  Returns `{:ok, %{verified, still_present, scan_failed, unverified, total,
  claimed, rate}}` (`claimed` equals `total`: the claimed successes, which are
  the intended denominator here) where `rate` is the fraction of *verifiable* successes that were
  actually verified clean by post-fix re-scan. `scan_failed` and
  `unverified` records are excluded from the denominator so a recipe is
  not penalised for being run in environments without panic-attack.

  A recipe's verification rate is meaningful only after a handful of
  attempts -- returns `{:ok, :insufficient_data}` below the threshold.
  """
  def verification_rate(recipe_id, min_attempts \\ 5) do
    outcomes = load_outcomes_for_recipe(recipe_id)
    successes = Enum.filter(outcomes, fn o -> Map.get(o, "outcome") == "success" end)

    counts =
      Enum.reduce(
        successes,
        %{verified: 0, still_present: 0, scan_failed: 0, unverified: 0},
        fn o, acc ->
          case Map.get(o, "verification") do
            "verified" -> Map.update!(acc, :verified, &(&1 + 1))
            "still_present" -> Map.update!(acc, :still_present, &(&1 + 1))
            "scan_failed" -> Map.update!(acc, :scan_failed, &(&1 + 1))
            _ -> Map.update!(acc, :unverified, &(&1 + 1))
          end
        end
      )

    verifiable = counts.verified + counts.still_present

    cond do
      length(successes) == 0 ->
        {:ok, :no_outcomes}

      verifiable < min_attempts ->
        {:ok,
         Map.merge(counts, %{
           total: length(successes),
           claimed: length(successes),
           rate: :insufficient_data,
           verifiable: verifiable
         })}

      true ->
        rate = counts.verified / verifiable

        {:ok,
         Map.merge(counts, %{
           total: length(successes),
           claimed: length(successes),
           rate: rate,
           verifiable: verifiable
         })}
    end
  end

  @doc """
  Aggregate health stats across every recipe with recorded outcomes.

  Returns a list of maps sorted ascending by verification rate, so
  recipes that look most broken surface first. Recipes with insufficient
  verification data still appear -- they're flagged distinctly so they
  can be prioritised for verification-enabled runs.

  Schema:
    %{
      recipe_id: String.t(),
      dispatches: non_neg_integer(),
      successes: non_neg_integer(),          # claimed: "outcome" == "success"
      claimed_successes: non_neg_integer(),  # the same number, named for what it is
      qualified: %{successes, failures, false_positives, ignored},
      failures: non_neg_integer(),
      false_positives: non_neg_integer(),
      success_rate: float() | :no_data,      # claimed rate
      verification: %{
        verified: non_neg_integer(),
        still_present: non_neg_integer(),
        scan_failed: non_neg_integer(),
        unverified: non_neg_integer(),
        verifiable: non_neg_integer(),
        rate: float() | :insufficient_data | :no_data
      },
      status: :healthy | :unverified | :insufficient_data | :degraded | :quarantine_candidate
    }
  """
  def recipe_health(opts \\ []) do
    min_attempts = Keyword.get(opts, :min_attempts, 5)
    degraded_threshold = Keyword.get(opts, :degraded_threshold, 0.70)
    quarantine_threshold = Keyword.get(opts, :quarantine_threshold, 0.30)

    recipe_ids = all_recipe_ids_with_outcomes()

    recipe_ids
    |> Enum.map(fn recipe_id ->
      outcomes = load_outcomes_for_recipe(recipe_id)

      successes = Enum.count(outcomes, fn o -> Map.get(o, "outcome") == "success" end)
      failures = Enum.count(outcomes, fn o -> Map.get(o, "outcome") == "failure" end)

      false_positives =
        Enum.count(outcomes, fn o -> Map.get(o, "outcome") == "false_positive" end)

      dispatches = length(outcomes)
      attempts = successes + failures + false_positives

      success_rate =
        if attempts > 0, do: successes / attempts, else: :no_data

      {:ok, verification} = verification_rate(recipe_id, min_attempts)

      verification_map =
        case verification do
          :no_outcomes ->
            %{
              verified: 0,
              still_present: 0,
              scan_failed: 0,
              unverified: 0,
              verifiable: 0,
              rate: :no_data
            }

          map when is_map(map) ->
            map
        end

      status =
        cond do
          verification_map.rate == :no_data ->
            :no_data

          verification_map.rate == :insufficient_data ->
            :insufficient_data

          is_float(verification_map.rate) and verification_map.rate < quarantine_threshold ->
            :quarantine_candidate

          is_float(verification_map.rate) and verification_map.rate < degraded_threshold ->
            :degraded

          is_float(verification_map.rate) ->
            :healthy

          true ->
            :unverified
        end

      %{
        recipe_id: recipe_id,
        dispatches: dispatches,
        successes: successes,
        claimed_successes: successes,
        qualified: qualified_outcome_counts(outcomes),
        failures: failures,
        false_positives: false_positives,
        success_rate: success_rate,
        verification: verification_map,
        status: status
      }
    end)
    |> Enum.sort_by(fn r ->
      # Sort by rate ascending so quarantine_candidate / degraded float to
      # the top. :no_data and :insufficient_data sort after numerics so
      # they don't bury actionable rows.
      case r.verification.rate do
        :no_data -> {2, 0}
        :insufficient_data -> {1, 0}
        rate when is_float(rate) -> {0, rate}
      end
    end)
  end

  @doc """
  Cheap predicate: is this recipe currently auto-quarantined on the
  basis of its verification rate?

  A recipe is quarantined when its verification rate (verified /
  (verified + still_present)) drops below `:threshold` AND the
  verifiable-outcomes denominator has crossed `:min_attempts`.
  Recipes with no verification data are NOT quarantined — the gate
  errs on the side of letting them dispatch so the runner can
  produce verification data in the first place.

  An operator override is available via `HYPATIA_RECIPE_QUARANTINE_DISABLE=true`
  for emergencies; the override is logged when consulted so audit
  history captures why an "unhealthy" recipe was still dispatched.

  Options:
    :threshold     -- rate below which to quarantine (default 0.30)
    :min_attempts  -- minimum verifiable count before the gate engages
                      (default 5)
  """
  def quarantined?(recipe_id, opts \\ []) do
    cond do
      System.get_env("HYPATIA_RECIPE_QUARANTINE_DISABLE") == "true" ->
        Logger.warning(
          "Recipe quarantine gate DISABLED via env override -- recipe " <>
            "#{recipe_id} dispatched without verification-rate check."
        )

        false

      true ->
        threshold = Keyword.get(opts, :threshold, 0.30)
        min_attempts = Keyword.get(opts, :min_attempts, 5)

        case verification_rate(recipe_id, min_attempts) do
          {:ok, %{rate: rate}} when is_float(rate) ->
            quarantined = rate < threshold

            if quarantined do
              Hypatia.Telemetry.quarantine_triggered(
                kind: :recipe,
                id: recipe_id,
                reason: "verification_rate_below_threshold",
                level: :auto,
                rate: rate,
                threshold: threshold
              )

              Logger.warning(
                "Recipe #{recipe_id} AUTO-QUARANTINED: " <>
                  "verification rate #{:erlang.float_to_binary(rate, decimals: 2)} " <>
                  "< threshold #{threshold}. Will be downgraded from " <>
                  ":auto_execute to :review until human reviews recipe."
              )
            end

            quarantined

          _ ->
            # :no_outcomes / :insufficient_data — let the dispatch through.
            # The whole point of letting it through is to accumulate
            # verification data; gating here would create a chicken-and-
            # egg problem where new recipes can never earn enough data
            # to leave quarantine.
            false
        end
    end
  end

  # --- Private ---

  defp all_recipe_ids_with_outcomes do
    # Through the single loader (E0-07): a recipe whose rows are all
    # withdrawn has no evidence and does not appear.
    load_outcome_rows()
    |> Enum.map(fn row -> Map.get(row, "recipe_id") end)
    |> Enum.filter(&is_binary/1)
    |> Enum.uniq()
  end

  defp write_outcome_log(record, store) do
    now = Date.utc_today()
    month_str = String.pad_leading("#{now.month}", 2, "0")
    path = Path.join([store.data_root, "outcomes", "#{now.year}-#{month_str}.jsonl"])

    with :ok <- ensure_outcome_store(store),
         :ok <- File.mkdir_p(Path.dirname(path)),
         {:ok, json} <- Jason.encode(record),
         :ok <- ensure_outcome_store(store) do
      assert_h6_monotone(path, Map.get(record, "timestamp"))
      File.write(path, json <> "\n", [:append, :utf8])
    end
  end

  # H6 runtime check. ISO-8601 timestamps sort lexicographically, so
  # string comparison gives the right ordering without DateTime parsing
  # on the hot path.
  defp assert_h6_monotone(path, new_ts) when is_binary(new_ts) do
    case tail_timestamp(path) do
      {:ok, last_ts} when new_ts > last_ts ->
        :ok

      {:ok, last_ts} ->
        Logger.error(
          "H6 violation: outcome log non-monotone at #{path} " <>
            "(last=#{last_ts}, new=#{new_ts})"
        )

      :none ->
        :ok
    end
  end

  defp assert_h6_monotone(_path, _), do: :ok

  defp tail_timestamp(path) do
    with true <- File.exists?(path),
         [line] <- path |> File.stream!() |> Enum.take(-1),
         {:ok, %{"timestamp" => ts}} when is_binary(ts) <-
           line |> String.trim_trailing() |> Jason.decode() do
      {:ok, ts}
    else
      _ -> :none
    end
  end

  defp write_fleet_outcome(record) do
    path =
      Path.join([
        Path.expand(Paths.fleet()),
        "shared-context/learning/fix-outcomes.jsonl"
      ])

    fleet_record = %{
      "pattern" => Map.get(record, "recipe_id", "unknown"),
      "file" => Map.get(record, "file", "unknown"),
      "repo" => Map.get(record, "repo", "unknown"),
      "outcome" => Map.get(record, "outcome"),
      "fixed_at" => Map.get(record, "timestamp"),
      "bot" => "hypatia"
    }

    case Jason.encode(fleet_record) do
      {:ok, json} ->
        # Same silent-drop class as write_outcome_log/2: File.write with :append
        # fails :enoent on a missing dir, dropping the fleet learning signal.
        File.mkdir_p!(Path.dirname(path))

        case File.write(path, json <> "\n", [:append, :utf8]) do
          :ok -> :ok
          {:error, reason} -> Logger.error("Failed to write fleet outcome: #{inspect(reason)}")
        end

      {:error, reason} ->
        Logger.error("Failed to encode fleet outcome: #{inspect(reason)}")
    end
  end

  defp load_outcomes_for_recipe(recipe_id, data_root \\ Paths.verisimdb_data()) do
    outcomes_dir = Path.join(Path.expand(data_root), "outcomes")

    case File.ls(outcomes_dir) do
      {:ok, files} ->
        files
        |> Enum.filter(&String.ends_with?(&1, ".jsonl"))
        |> Enum.flat_map(fn f ->
          path = Path.join(outcomes_dir, f)

          # Stream lines and pre-filter by string containment before
          # JSON decoding. This avoids parsing thousands of irrelevant
          # JSONL records and prevents timeout cascades on large datasets.
          path
          |> File.stream!()
          |> Stream.filter(&String.contains?(&1, recipe_id))
          |> Stream.map(fn line ->
            case Jason.decode(String.trim(line)) do
              {:ok, record} -> record
              {:error, _} -> nil
            end
          end)
          |> Stream.reject(&is_nil/1)
          |> Stream.filter(fn r ->
            Map.get(r, "recipe_id") == recipe_id or
              Map.get(r, "pattern") == recipe_id
          end)
          |> Enum.to_list()
        end)
        # Withdrawn rows are not evidence (E0-07). This is the loader
        # behind confidence, annealing, trend, verification rate and
        # recipe health, so filtering here recomputes all of them
        # without the withdrawn row.
        |> reject_withdrawn(data_root)

      {:error, _} ->
        []
    end
  end

  defp find_recipe_file(recipe_id, data_root \\ Paths.verisimdb_data()) do
    recipes_dir = Path.join(Path.expand(data_root), "recipes")

    case File.ls(recipes_dir) do
      {:ok, files} ->
        case Enum.find(files, fn f ->
               String.starts_with?(f, "recipe-") and String.ends_with?(f, ".json") and
                 match_recipe_id?(Path.join(recipes_dir, f), recipe_id)
             end) do
          nil -> nil
          file -> Path.join(recipes_dir, file)
        end

      {:error, _} ->
        nil
    end
  end

  defp match_recipe_id?(path, recipe_id) do
    case File.read(path) do
      {:ok, content} ->
        case Jason.decode(content) do
          {:ok, data} -> Map.get(data, "id") == recipe_id
          {:error, _} -> false
        end

      {:error, _} ->
        false
    end
  end

  # --- Annealing State Management ---

  @doc """
  Get the annealing state for a recipe, computing the max dispatch tier.

  Returns the annealing-clamped dispatch-tier atom for the given raw strategy.
  Reconciliation is read-only; explicit update transactions persist state.
  """
  def annealed_strategy(recipe_id, raw_strategy) do
    state = load_annealing_state(recipe_id)
    ConfidenceAnnealing.clamp_strategy(raw_strategy, state)
  end

  @doc """
  Clamp a neural recommendation using qualified outcomes from its captured store.

  This read-only path derives the existing maturity stage from qualified counts.
  It neither trusts a persisted stage nor reads/writes a runtime annealing
  override. Temperature and reheats do not determine the existing strategy cap.
  """
  def annealed_strategy_from_store(recipe_id, raw_strategy, data_root) do
    counts = qualified_outcome_counts(load_outcomes_for_recipe(recipe_id, data_root))

    state =
      ConfidenceAnnealing.from_existing(
        counts.successes,
        counts.failures,
        counts.false_positives
      )

    ConfidenceAnnealing.clamp_strategy(raw_strategy, state)
  end

  @doc """
  Get annealing-adjusted confidence for a recipe in a cross-repo context.

  When repo A's outcome data is used to inform dispatch in repo B,
  this applies a higher effective temperature (more conservative).
  """
  def cross_repo_confidence(recipe_id, raw_confidence) do
    state = load_annealing_state(recipe_id)
    ConfidenceAnnealing.anneal_cross_repo(raw_confidence, state)
  end

  @doc "Get the full annealing state for a recipe (for diagnostics)."
  def get_annealing_state(recipe_id) do
    load_annealing_state(recipe_id)
  end

  # Exercise the actual incremental transaction against a canonical log that
  # already contains the observation. Production calls it with the store
  # captured before appending that same observation.
  @doc false
  def update_annealing_state(recipe_id, outcome, before_persist)
      when is_function(before_persist, 0) do
    do_update_annealing_state(recipe_id, outcome, capture_outcome_store(), before_persist)
  end

  defp do_update_annealing_state(recipe_id, outcome, store, before_persist) do
    with :ok <- ensure_outcome_store(store) do
      counts = qualified_outcome_counts(load_outcomes_for_recipe(recipe_id, store.data_root))
      qualified_total = qualified_count(counts)

      state =
        case read_saved_annealing_state(recipe_id, store) do
          %{outcome_count: previous} = prior when previous + 1 == qualified_total ->
            ConfidenceAnnealing.record_outcome(prior, outcome)

          %{outcome_count: current} = prior when current == qualified_total ->
            prior

          _ ->
            ConfidenceAnnealing.from_existing(
              counts.successes,
              counts.failures,
              counts.false_positives
            )
        end

      with :ok <- before_store_persist(store, before_persist),
           :ok <- save_annealing_state(recipe_id, state, store) do
        {:ok, state}
      end
    end
  end

  defp qualified_count(counts),
    do: counts.successes + counts.failures + counts.false_positives

  @doc false
  def reconcile_annealing_state(stored, counts) do
    expected = qualified_count(counts)
    successes = counts.successes

    case stored do
      %{outcome_count: ^expected, success_count: ^successes} ->
        stored

      _ ->
        ConfidenceAnnealing.from_existing(
          counts.successes,
          counts.failures,
          counts.false_positives
        )
    end
  end

  defp load_annealing_state(recipe_id) do
    # Diagnostics and numeric/strategy callers reconcile in memory. They do not
    # acquire a hidden persistence transaction or depend on a disk-write result.
    # Only the explicit confidence/incremental transactions persist this state.
    store = capture_outcome_store()
    counts = qualified_outcome_counts(load_outcomes_for_recipe(recipe_id, store.data_root))
    saved = read_saved_annealing_state(recipe_id, store)
    reconcile_annealing_state(saved, counts)
  end

  defp persist_reconciled_annealing(recipe_id, saved, current, counts, store) do
    if current != saved and (saved != nil or qualified_count(counts) > 0) do
      save_annealing_state(recipe_id, current, store)
    else
      :ok
    end
  end

  defp read_saved_annealing_state(recipe_id, store) do
    case File.read(annealing_state_path(recipe_id, store)) do
      {:ok, content} ->
        case Jason.decode(content) do
          {:ok, %{"qualification_version" => @annealing_evidence_version} = data} ->
            deserialize_annealing_state(data)

          _ ->
            nil
        end

      {:error, _} ->
        nil
    end
  end

  defp save_annealing_state(recipe_id, state, store) do
    path = annealing_state_path(recipe_id, store)

    serialized = %{
      "qualification_version" => @annealing_evidence_version,
      "temperature" => state.temperature,
      "outcome_count" => state.outcome_count,
      "success_count" => state.success_count,
      "stage" => Atom.to_string(state.stage),
      "recent_outcomes" => Enum.map(state.recent_outcomes, &Atom.to_string/1),
      "last_reheat" => if(state.last_reheat, do: DateTime.to_iso8601(state.last_reheat)),
      "created_at" => DateTime.to_iso8601(state.created_at),
      "updated_at" => DateTime.utc_now() |> DateTime.to_iso8601()
    }

    with {:ok, json} <- Jason.encode(serialized, pretty: true),
         :ok <- ensure_outcome_store(store),
         :ok <- File.mkdir_p(Path.dirname(path)),
         :ok <- ensure_outcome_store(store),
         :ok <- File.write(path, json <> "\n"),
         :ok <- ensure_outcome_store(store) do
      :ok
    else
      {:error, {:outcome_store_changed, _captured, _current}} = error ->
        error

      {:error, reason} ->
        {:error, {:annealing_state_write, path, reason}}
    end
  end

  defp capture_outcome_store do
    data_root = Path.expand(Paths.verisimdb_data())

    # Resolve the default from the captured root, not a second runtime read.
    annealing_dir =
      Application.get_env(
        :hypatia,
        :annealing_state_path,
        Path.join(data_root, "annealing-states")
      )
      |> Path.expand()

    %{data_root: data_root, annealing_dir: annealing_dir, captured: true}
  end

  # A store named explicitly by its caller (E0-07 withdrawal recompute)
  # is not the captured runtime store and is not checked against it.
  defp ensure_outcome_store(%{captured: false}), do: :ok

  defp ensure_outcome_store(captured) do
    current = capture_outcome_store()

    if current == captured do
      :ok
    else
      {:error, {:outcome_store_changed, captured, current}}
    end
  end

  defp before_store_persist(store, before_persist) do
    case before_persist.() do
      :ok -> ensure_outcome_store(store)
      {:error, _reason} = error -> error
      other -> {:error, {:invalid_store_barrier_result, other}}
    end
  end

  defp deserialize_annealing_state(data) do
    %{
      temperature: Map.get(data, "temperature", 1.0),
      outcome_count: Map.get(data, "outcome_count", 0),
      success_count: Map.get(data, "success_count", 0),
      stage: String.to_existing_atom(Map.get(data, "stage", "nascent")),
      recent_outcomes:
        data
        |> Map.get("recent_outcomes", [])
        |> Enum.map(&String.to_existing_atom/1),
      last_reheat:
        case Map.get(data, "last_reheat") do
          nil ->
            nil

          ts ->
            case DateTime.from_iso8601(ts) do
              {:ok, dt, _} -> dt
              _ -> nil
            end
        end,
      created_at:
        case DateTime.from_iso8601(Map.get(data, "created_at", "")) do
          {:ok, dt, _} -> dt
          _ -> DateTime.utc_now()
        end
    }
  end

  defp annealing_state_path(recipe_id, store) do
    # Sanitise recipe_id for filesystem safety
    safe_id = String.replace(recipe_id, ~r/[^a-zA-Z0-9_\-]/, "_")

    Path.join(store.annealing_dir, "#{safe_id}.json")
  end
end
