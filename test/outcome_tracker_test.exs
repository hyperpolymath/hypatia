# SPDX-License-Identifier: MPL-2.0

defmodule Hypatia.OutcomeTrackerTest do
  use ExUnit.Case, async: true

  # OutcomeTracker reads JSONL files which can be slow with Jason.Decoder.
  # Allow 120s per test instead of the default 60s.
  @moduletag timeout: 120_000

  alias Hypatia.OutcomeTracker

  describe "record_outcome/4" do
    test "records a successful outcome" do
      result =
        OutcomeTracker.record_outcome(
          "recipe-shell-quote-vars",
          "test-repo",
          "scripts/test.sh",
          :success
        )

      assert {:ok, record} = result
      assert record["recipe_id"] == "recipe-shell-quote-vars"
      assert record["repo"] == "test-repo"
      assert record["outcome"] == "success"
    end

    test "records a failure outcome" do
      result =
        OutcomeTracker.record_outcome(
          "recipe-todo-to-fill",
          "test-repo",
          "src/main.rs",
          :failure
        )

      assert {:ok, record} = result
      assert record["outcome"] == "failure"
    end
  end

  describe "trusted fleet evidence" do
    test "unverified or contradictory successes cannot increase recipe confidence" do
      rows = [
        %{"outcome" => "success"},
        %{"outcome" => "success", "verification" => "unverified"},
        %{"outcome" => "success", "verification" => "scan_failed"},
        %{"outcome" => "success", "verification" => "still_present"},
        %{"outcome" => "success", "verification" => "verified"},
        %{"outcome" => "failure", "verification" => "incomplete"},
        %{"outcome" => "false_positive", "verification" => "still_present"}
      ]

      assert OutcomeTracker.qualified_outcome_counts(rows) ==
               %{successes: 1, failures: 1, false_positives: 1, ignored: 4}
    end

    test "import provenance survives in the append-only destination" do
      source_id = "fleet-replay-test-" <> Integer.to_string(System.unique_integer([:positive]))
      assert {:ok, existing_ids} = OutcomeTracker.imported_fleet_ids()
      refute MapSet.member?(existing_ids, source_id)

      assert {:ok, record} =
               OutcomeTracker.record_fleet_outcome(
                 "recipe-fleet-replay-test",
                 "replay-repo",
                 ".",
                 :failure,
                 source_id,
                 "failed"
               )

      assert record["fleet_import_id"] == source_id
      assert record["origin"] == "gitbot-fleet"
      assert {:ok, imported_ids} = OutcomeTracker.imported_fleet_ids()
      assert MapSet.member?(imported_ids, source_id)
    end

    test "distinct identical fleet attempts retain distinct append-only row identities" do
      payload = ~s({"verdict":"verified","before_hits":2,"after_hits":0,"outcome":"success"})

      first = Hypatia.LearningScheduler.fleet_source_id(payload, 1)
      second = Hypatia.LearningScheduler.fleet_source_id(payload, 2)

      assert first != second
      assert first == Hypatia.LearningScheduler.fleet_source_id(payload, 1)
    end

    test "only postcondition-qualified events may advance learning" do
      refute OutcomeTracker.qualified_outcome?(%{
               "outcome" => "success",
               "verification" => "scan_failed"
             })

      refute OutcomeTracker.qualified_outcome?(%{
               "outcome" => "success",
               "verification" => "unverified"
             })

      assert OutcomeTracker.qualified_outcome?(%{
               "outcome" => "success",
               "verification" => "verified"
             })

      assert OutcomeTracker.qualified_outcome?(%{
               "outcome" => "failure",
               "verification" => "failed"
             })
    end

    test "locally observed failed fixer is qualified negative evidence" do
      recipe_id = "recipe-failed-fixer-" <> Integer.to_string(System.unique_integer([:positive]))

      assert {:ok, record, :not_verified} =
               OutcomeTracker.record_and_verify(
                 recipe_id,
                 "test-repo",
                 "src/main.rs",
                 :failure,
                 verify: false
               )

      assert record["verification"] == "failed"
      assert OutcomeTracker.qualified_outcome?(record)
    end

    test "legacy veteran maturity is invalidated by lack of qualified outcomes" do
      persisted = Hypatia.ConfidenceAnnealing.from_existing(18_640, 0, 0)
      counts = %{successes: 0, failures: 0, false_positives: 0}

      repaired = OutcomeTracker.reconcile_annealing_state(persisted, counts)
      assert repaired.outcome_count == 0
      assert repaired.stage == :nascent
      assert Hypatia.ConfidenceAnnealing.max_dispatch_tier(repaired) == :report_only

      qualified = %{successes: 5, failures: 0, false_positives: 0}
      adolescent = OutcomeTracker.reconcile_annealing_state(persisted, qualified)
      assert adolescent.outcome_count == 5
      assert adolescent.stage == :adolescent
    end

    test "batch rollback requests are negative, never evidence of success" do
      rollback = %{
        "outcome" => "false_positive",
        "verification" => "rollback_requested",
        "caused_by" => "batch_rollback",
        "batch_id" => "batch-1"
      }

      assert OutcomeTracker.qualified_outcome?(rollback)
      refute OutcomeTracker.qualified_outcome?(Map.delete(rollback, "batch_id"))
      refute OutcomeTracker.qualified_outcome?(Map.put(rollback, "outcome", "success"))
    end

    test "fleet import insists on predicate evidence and matching exit-status outcomes" do
      row = %{"repo" => "example", "pattern" => "recipe-a", "outcome" => "success"}

      # A row that is not evidence is kept as an audit row (E0-03).
      assert Hypatia.LearningScheduler.classify_fleet_record(row) ==
               {:audit, "recipe-a", "example", ".", :success, "unqualified"}

      assert Hypatia.LearningScheduler.classify_fleet_record(
               Map.merge(row, %{"verdict" => "verified", "before_hits" => 2, "after_hits" => 0})
             ) == {:ok, "recipe-a", "example", ".", :success, "verified"}

      assert Hypatia.LearningScheduler.classify_fleet_record(
               Map.merge(row, %{"verdict" => "verified", "before_hits" => 0, "after_hits" => 0})
             ) == {:audit, "recipe-a", "example", ".", :success, "unqualified"}

      assert Hypatia.LearningScheduler.classify_fleet_record(Map.put(row, "verdict", "no_op")) ==
               {:audit, "recipe-a", "example", ".", :success, "no_op"}

      assert Hypatia.LearningScheduler.classify_fleet_record(
               Map.put(row, "verdict", "unverified")
             ) == {:audit, "recipe-a", "example", ".", :success, "unverified"}

      assert Hypatia.LearningScheduler.classify_fleet_record(
               Map.merge(row, %{"verdict" => "failed", "exit_code" => 1, "outcome" => "failure"})
             ) == {:ok, "recipe-a", "example", ".", :failure, "failed"}

      assert Hypatia.LearningScheduler.classify_fleet_record(
               Map.merge(row, %{
                 "verdict" => "incomplete",
                 "after_hits" => 2,
                 "outcome" => "failure"
               })
             ) == {:ok, "recipe-a", "example", ".", :failure, "incomplete"}

      # The fleet writes the legacy outcome "success" beside "incomplete".
      assert Hypatia.LearningScheduler.classify_fleet_record(
               Map.merge(row, %{"verdict" => "incomplete", "after_hits" => 2})
             ) == {:ok, "recipe-a", "example", ".", :failure, "incomplete"}

      assert Hypatia.LearningScheduler.classify_fleet_record(
               Map.merge(row, %{
                 "verdict" => "verified",
                 "before_hits" => 1,
                 "after_hits" => 0,
                 "bot" => "hypatia"
               })
             ) == :skip
    end
  end

  describe "confidence_trend/1" do
    test "returns insufficient_data for recipe with few outcomes" do
      assert OutcomeTracker.confidence_trend("recipe-nonexistent") == :insufficient_data
    end

    # E0-03 review finding: a fleet audit row (stored, but not evidence) has
    # the outcome "success" when the fleet writes the legacy value. The trend
    # must not read it as a success, and it must not push evidence out of the
    # window of the last 10 rows.
    test "fleet audit rows do not make a recipe look like it is improving" do
      recipe = "recipe-trend-audit-#{System.system_time(:nanosecond)}"

      for n <- 1..3 do
        assert {:ok, _} =
                 OutcomeTracker.record_fleet_outcome(
                   recipe,
                   "owner/repo",
                   "a#{n}.txt",
                   :success,
                   "#{recipe}-audit-#{n}",
                   "no_op"
                 )
      end

      assert OutcomeTracker.confidence_trend(recipe) == :insufficient_data
    end

    test "fleet audit rows do not displace qualified failures from the window" do
      recipe = "recipe-trend-window-#{System.system_time(:nanosecond)}"

      for n <- 1..3 do
        assert {:ok, _} =
                 OutcomeTracker.record_fleet_outcome(
                   recipe,
                   "owner/repo",
                   "f#{n}.txt",
                   :failure,
                   "#{recipe}-failed-#{n}",
                   "failed"
                 )
      end

      for n <- 1..12 do
        assert {:ok, _} =
                 OutcomeTracker.record_fleet_outcome(
                   recipe,
                   "owner/repo",
                   "u#{n}.txt",
                   :success,
                   "#{recipe}-audit-#{n}",
                   "unverified"
                 )
      end

      assert OutcomeTracker.confidence_trend(recipe) == :declining
    end

    test "qualified rows still give the trend" do
      recipe = "recipe-trend-qualified-#{System.system_time(:nanosecond)}"

      for n <- 1..3 do
        assert {:ok, _} =
                 OutcomeTracker.record_fleet_outcome(
                   recipe,
                   "owner/repo",
                   "v#{n}.txt",
                   :success,
                   "#{recipe}-verified-#{n}",
                   "verified"
                 )
      end

      assert OutcomeTracker.confidence_trend(recipe) == :improving
    end
  end

  describe "update_recipe_confidence/1" do
    test "returns no_outcomes for recipe with no recorded outcomes" do
      assert OutcomeTracker.update_recipe_confidence("recipe-nonexistent") == :no_outcomes
    end
  end

  # ── E0-04: verification comes from a rescan, not from the caller ────

  describe "verification is set by a rescan, not by the caller" do
    # Each test writes only below a temporary data directory. A fake
    # `panic-attack` on PATH stands in for the rescan, so the result of the
    # rescan is chosen by the test.
    setup do
      keys = [:verisimdb_data_path, :annealing_state_path, :fleet_path]
      original = for key <- keys, do: {key, Application.fetch_env(:hypatia, key)}
      old_path = System.get_env("PATH")
      old_mode = System.get_env("FAKE_PA_MODE")
      old_json = System.get_env("FAKE_PA_JSON")
      old_repos = System.get_env("HYPATIA_REPOS_DIR")

      root =
        System.tmp_dir!()
        |> Path.join("hypatia_e0_04_#{:erlang.unique_integer([:positive])}")

      bin = Path.join(root, "bin")
      File.mkdir_p!(bin)
      script = Path.join(bin, "panic-attack")

      File.write!(script, """
      #!/bin/sh
      case "$FAKE_PA_MODE" in
        clean) echo '{"weak_points":[]}' ;;
        present) echo '{"weak_points":[{"category":"cat-x","file":"a.txt","line":3}]}' ;;
        json) printf '%s' "$FAKE_PA_JSON" ;;
        *) exit 1 ;;
      esac
      """)

      File.chmod!(script, 0o755)

      Application.put_env(:hypatia, :verisimdb_data_path, Path.join(root, "data"))
      Application.put_env(:hypatia, :annealing_state_path, Path.join(root, "annealing"))
      Application.put_env(:hypatia, :fleet_path, Path.join(root, "fleet"))
      System.put_env("PATH", bin <> ":" <> (old_path || ""))
      System.put_env("HYPATIA_REPOS_DIR", root)
      System.put_env("FAKE_PA_MODE", "clean")

      on_exit(fn ->
        for {key, value} <- original do
          case value do
            {:ok, previous} -> Application.put_env(:hypatia, key, previous)
            :error -> Application.delete_env(:hypatia, key)
          end
        end

        System.put_env("PATH", old_path || "")

        for {name, old} <-
              [
                {"FAKE_PA_MODE", old_mode},
                {"FAKE_PA_JSON", old_json},
                {"HYPATIA_REPOS_DIR", old_repos}
              ] do
          if old, do: System.put_env(name, old), else: System.delete_env(name)
        end

        File.rm_rf!(root)
      end)

      %{root: root}
    end

    defp stored(root) do
      dir = Path.join([root, "data", "outcomes"])

      case File.ls(dir) do
        {:ok, files} ->
          files
          |> Enum.filter(&String.ends_with?(&1, ".jsonl"))
          |> Enum.flat_map(fn f ->
            dir |> Path.join(f) |> File.read!() |> String.split("\n", trim: true)
          end)
          |> Enum.map(&Jason.decode!/1)

        {:error, _} ->
          []
      end
    end

    test "an unknown recipe with a clean scan is not verified", %{root: root} do
      # The recipe is not in the registry, so no category can be derived. A
      # scan cannot show that a weak point of no named category is gone.
      assert {:ok, record, result} =
               OutcomeTracker.record_outcome_for_fix(
                 "recipe-e0-04-unknown",
                 "owner/repo",
                 "a.txt",
                 :success
               )

      refute result == :verified
      assert result == :not_verified
      assert record["verification"] == "scan_skipped"

      assert [row] = stored(root)

      assert OutcomeTracker.qualified_outcome_counts([row]) ==
               %{successes: 0, failures: 0, false_positives: 0, ignored: 1}
    end

    test "an empty category is not verified, whatever the scan returns", %{root: root} do
      for mode <- ["clean", "present", "fail"], category <- [nil, ""] do
        System.put_env("FAKE_PA_MODE", mode)

        opts = if category, do: [verify: true, category: category], else: [verify: true]

        assert {:ok, record, :not_verified} =
                 OutcomeTracker.record_and_verify(
                   "recipe-e0-04-empty-#{mode}",
                   "owner/repo",
                   "a.txt",
                   :success,
                   opts
                 )

        assert record["verification"] == "scan_skipped"
      end

      assert OutcomeTracker.qualified_outcome_counts(stored(root)).successes == 0
    end

    test "a named category is still verified by a clean scan and refuted by a present one",
         %{root: root} do
      # The fix side knows the line of its finding (E0-22), so that a weak point that is still
      # there can be told from another finding of the same category in the same file.
      opts = [verify: true, category: "cat-x", repo_path: root, line: 3]

      assert {:ok, %{"verification" => "verified"}, :verified} =
               OutcomeTracker.record_and_verify(
                 "recipe-e0-04-a",
                 "owner/repo",
                 "a.txt",
                 :success,
                 opts
               )

      System.put_env("FAKE_PA_MODE", "present")

      assert {:ok, %{"verification" => "still_present"}, :false_positive} =
               OutcomeTracker.record_and_verify(
                 "recipe-e0-04-b",
                 "owner/repo",
                 "a.txt",
                 :success,
                 opts
               )
    end

    # E0-26 (owner ruling 8A): a fix is judged by its category AND its file. The
    # scanner names the file of a weak point in `file` (panic-attack's WeakPoint).
    defp rescan(root, file, weak_points, line \\ nil) do
      System.put_env("FAKE_PA_MODE", "json")
      System.put_env("FAKE_PA_JSON", Jason.encode!(%{"weak_points" => weak_points}))

      opts = [verify: true, category: "cat-x", repo_path: root]
      opts = if line, do: Keyword.put(opts, :line, line), else: opts

      OutcomeTracker.record_and_verify("recipe-e0-26", "owner/repo", file, :success, opts)
    end

    test "a clean scan verifies", %{root: root} do
      assert {:ok, %{"verification" => "verified"}, :verified} = rescan(root, "a.txt", [])
    end

    # E0-22 (owner ruling of 2026-11-18, fail closed): the fix side may give the line of its
    # finding. A weak point of the category at that line of that file is the finding that the
    # fix was meant to remove, so the fix did not hold. Another weak point of the category in the
    # same file, that the scan cannot tell from the fixed finding, gives NO verification: no
    # credit and no blame (`scan_skipped`). Lines move when a fix edits a file, so only a match
    # refutes; a mismatch never verifies.
    test "the same category at the same line of the same file refutes the fix", %{root: root} do
      assert {:ok, %{"verification" => "still_present"}, :false_positive} =
               rescan(
                 root,
                 "a.txt",
                 [%{"category" => "cat-x", "file" => "a.txt", "line" => 3}],
                 3
               )
    end

    test "2 findings of 1 category in one file, one fixed, the caller gives no line: no credit, no blame",
         %{root: root} do
      # The scanner still sees 1 weak point of the category in the file. It may be the finding
      # that was fixed (the fix did not hold) or the other one (the fix held). It cannot say.
      assert {:ok, record, :not_verified} =
               rescan(root, "a.txt", [%{"category" => "cat-x", "file" => "a.txt", "line" => 9}])

      assert record["verification"] == "scan_skipped"
      counts = OutcomeTracker.qualified_outcome_counts(stored(root))
      assert counts.successes == 0
      assert counts.failures == 0
      assert counts.false_positives == 0
    end

    test "a weak point of the category at ANOTHER line of the file is not the fixed finding, and is not proof that it is gone",
         %{root: root} do
      assert {:ok, record, :not_verified} =
               rescan(
                 root,
                 "a.txt",
                 [%{"category" => "cat-x", "file" => "a.txt", "line" => 9}],
                 3
               )

      assert record["verification"] == "scan_skipped"
      assert OutcomeTracker.qualified_outcome_counts(stored(root)).successes == 0
    end

    test "a weak point of the file with no line cannot be compared with the caller's line", %{
      root: root
    } do
      assert {:ok, record, :not_verified} =
               rescan(root, "a.txt", [%{"category" => "cat-x", "file" => "a.txt"}], 3)

      assert record["verification"] == "scan_skipped"
    end

    test "the fixed finding is gone and another finding of the category is in another file: verified",
         %{root: root} do
      assert {:ok, %{"verification" => "verified"}, :verified} =
               rescan(
                 root,
                 "a.txt",
                 [%{"category" => "cat-x", "file" => "b.txt", "line" => 3}],
                 3
               )
    end

    test "when the line matches, a second weak point in the file does not hide the failure", %{
      root: root
    } do
      assert {:ok, %{"verification" => "still_present"}, :false_positive} =
               rescan(
                 root,
                 "a.txt",
                 [
                   %{"category" => "cat-x", "file" => "a.txt", "line" => 9},
                   %{"category" => "cat-x", "file" => "a.txt", "line" => 3}
                 ],
                 3
               )
    end

    test "the line may arrive as text from a scanner, and still matches", %{root: root} do
      assert {:ok, %{"verification" => "still_present"}, :false_positive} =
               rescan(
                 root,
                 "a.txt",
                 [%{"category" => "cat-x", "file" => "a.txt", "line" => "3"}],
                 3
               )
    end

    test "the same category in ANOTHER file does not refute a fix of this file", %{root: root} do
      assert {:ok, %{"verification" => "verified"}, :verified} =
               rescan(root, "a.txt", [%{"category" => "cat-x", "file" => "b.txt"}])
    end

    test "another category in the same file does not refute it either", %{root: root} do
      assert {:ok, %{"verification" => "verified"}, :verified} =
               rescan(root, "a.txt", [%{"category" => "cat-y", "file" => "a.txt"}])
    end

    test "a weak point of the category that names no file gives no verification", %{root: root} do
      assert {:ok, record, :not_verified} = rescan(root, "a.txt", [%{"category" => "cat-x"}])
      assert record["verification"] == "scan_skipped"
      assert OutcomeTracker.qualified_outcome_counts(stored(root)).successes == 0
    end

    test "a weak point with no file in the scan does not hide one at the fixed line", %{
      root: root
    } do
      # Both are present: the one at this line of this file refutes the fix, whatever the other says.
      assert {:ok, %{"verification" => "still_present"}, :false_positive} =
               rescan(
                 root,
                 "a.txt",
                 [
                   %{"category" => "cat-x"},
                   %{"category" => "cat-x", "file" => "a.txt", "line" => 3}
                 ],
                 3
               )
    end

    test "a leading ./ does not make a different file", %{root: root} do
      assert {:ok, %{"verification" => "still_present"}, _} =
               rescan(
                 root,
                 "a.txt",
                 [%{"category" => "cat-x", "file" => "./a.txt", "line" => 3}],
                 3
               )

      assert {:ok, %{"verification" => "still_present"}, _} =
               rescan(
                 root,
                 "./a.txt",
                 [%{"category" => "cat-x", "file" => "a.txt", "line" => 3}],
                 3
               )
    end

    test "a fix at repository level keeps the old rule: the category alone", %{root: root} do
      for repo_level <- [".", ""] do
        assert {:ok, %{"verification" => "still_present"}, :false_positive} =
                 rescan(root, repo_level, [%{"category" => "cat-x", "file" => "b.txt"}])
      end
    end

    test "an absent scanner gives scan_failed and no credit, not a crash", %{root: root} do
      File.rm!(Path.join([root, "bin", "panic-attack"]))

      assert {:ok, record, :scan_unavailable} =
               OutcomeTracker.record_and_verify(
                 "recipe-e0-04-absent",
                 "owner/repo",
                 "a.txt",
                 :success,
                 verify: true,
                 category: "cat-x",
                 repo_path: root
               )

      assert record["verification"] == "scan_failed"
      assert OutcomeTracker.qualified_outcome_counts(stored(root)).successes == 0
    end

    test "a caller's verification of verified does not survive record_outcome/5", %{root: root} do
      assert {:ok, record} =
               OutcomeTracker.record_outcome(
                 "recipe-e0-04-forged",
                 "owner/repo",
                 "a.txt",
                 :success,
                 %{
                   "verification" => "verified"
                 }
               )

      refute record["verification"] == "verified"
      assert record["verification"] == "unverified"
      # The claim is kept, so the audit trail shows it.
      assert record["claimed_verification"] == "verified"

      assert [row] = stored(root)
      refute row["verification"] == "verified"
      assert OutcomeTracker.qualified_outcome_counts([row]).successes == 0
    end

    # Review finding: the guard compared one exact representation. A map with
    # an atom key, or an atom value, reached the log as "verified" anyway,
    # because the JSON encoder writes atoms as strings.
    test "the guard holds whatever the type of the key or the value", %{root: root} do
      variants = [
        %{verification: "verified"},
        %{"verification" => :verified},
        %{verification: :verified}
      ]

      for metadata <- variants do
        assert {:ok, record} =
                 OutcomeTracker.record_outcome(
                   "recipe-e0-04-types",
                   "owner/repo",
                   "a.txt",
                   :success,
                   metadata
                 )

        refute record["verification"] == "verified"
      end

      rows = stored(root)
      assert length(rows) == 3
      assert Enum.all?(rows, &(&1["verification"] == "unverified"))
      assert OutcomeTracker.qualified_outcome_counts(rows).successes == 0
    end

    test "a stored row has one verification field, not two", %{root: root} do
      assert {:ok, _} =
               OutcomeTracker.record_outcome(
                 "recipe-e0-04-dup",
                 "owner/repo",
                 "a.txt",
                 :success,
                 %{
                   verification: "unverified"
                 }
               )

      [file] = Path.wildcard(Path.join([root, "data", "outcomes", "*.jsonl"]))
      [line] = file |> File.read!() |> String.split("\n", trim: true)
      assert length(String.split(line, ~s("verification"))) == 2
    end

    test "two keys that name the same field are refused, and nothing is written", %{root: root} do
      assert_raise ArgumentError, fn ->
        OutcomeTracker.record_outcome("recipe-e0-04-clash", "owner/repo", "a.txt", :success, %{
          :verification => "verified",
          "verification" => "unverified"
        })
      end

      assert stored(root) == []
    end

    test "an audit map or a :metadata option with an atom key cannot stamp verified", %{
      root: root
    } do
      assert {:ok, audit} =
               OutcomeTracker.record_fleet_outcome(
                 "recipe-e0-04-audit",
                 "owner/repo",
                 "a.txt",
                 :success,
                 "source-id-types",
                 "unqualified",
                 %{verification: "verified", origin: "elsewhere", fleet_import_id: "forged"}
               )

      assert audit["verification"] == "unqualified"
      assert audit["origin"] == "gitbot-fleet"
      assert audit["fleet_import_id"] == "source-id-types"

      assert {:ok, via_metadata, _} =
               OutcomeTracker.record_and_verify(
                 "recipe-e0-04-meta",
                 "owner/repo",
                 "a.txt",
                 :success,
                 metadata: %{verification: "verified"}
               )

      refute via_metadata["verification"] == "verified"

      rows = stored(root)
      assert length(rows) == 2
      assert OutcomeTracker.qualified_outcome_counts(rows).successes == 0
    end

    # E0-27 (owner ruling 7A): only BatchRollback can write a rollback_requested row.
    test "a caller cannot write a rollback_requested row through the public entry", %{
      root: root
    } do
      forged = [
        %{
          "verification" => "rollback_requested",
          "caused_by" => "batch_rollback",
          "batch_id" => "b1"
        },
        %{
          verification: :rollback_requested,
          caused_by: "batch_rollback",
          batch_id: "b1"
        },
        %{verification: "rollback_requested", caused_by: "batch_rollback", batch_id: "b1"}
      ]

      for metadata <- forged do
        assert {:ok, record} =
                 OutcomeTracker.record_outcome(
                   "recipe-e0-27-forged",
                   "owner/repo",
                   "a.txt",
                   :false_positive,
                   metadata
                 )

        assert record["verification"] == "unverified"
        assert record["claimed_verification"] == "rollback_requested"
      end

      rows = stored(root)
      assert length(rows) == 3

      assert OutcomeTracker.qualified_outcome_counts(rows) ==
               %{successes: 0, failures: 0, false_positives: 0, ignored: 3}
    end

    test "the batch rollback entry writes a row that the gate counts as a false positive", %{
      root: root
    } do
      assert {:ok, record} =
               OutcomeTracker.record_batch_rollback(
                 "recipe-e0-27",
                 "owner/repo",
                 "a.txt",
                 "batch-1"
               )

      assert record["verification"] == "rollback_requested"
      assert record["caused_by"] == "batch_rollback"
      assert record["batch_id"] == "batch-1"
      assert record["outcome"] == "false_positive"

      assert [row] = stored(root)

      assert OutcomeTracker.qualified_outcome_counts([row]) ==
               %{successes: 0, failures: 0, false_positives: 1, ignored: 0}
    end

    test "the batch rollback entry refuses a batch id that is not a non-empty string", %{
      root: root
    } do
      for bad <- ["", nil, :batch, 42, "   "] do
        assert {:error, :invalid_batch_id} =
                 OutcomeTracker.record_batch_rollback("recipe-e0-27", "owner/repo", "a.txt", bad)
      end

      assert stored(root) == []
    end

    test "a caller's other fields and negative verifications are kept", %{root: root} do
      assert {:ok, record} =
               OutcomeTracker.record_outcome(
                 "recipe-e0-04-neg",
                 "owner/repo",
                 "a.txt",
                 :failure,
                 %{
                   "verification" => "failed",
                   "note" => "kept"
                 }
               )

      assert record["verification"] == "failed"
      assert record["note"] == "kept"
      refute Map.has_key?(record, "claimed_verification")
      assert OutcomeTracker.qualified_outcome_counts(stored(root)).failures == 1
    end
  end

  # ── E0-34: every outcome row has an id ────────────────────────────

  describe "row_id/1 and find_row/2 (E0-34)" do
    setup do
      root =
        System.tmp_dir!()
        |> Path.join("hypatia_e0_34_#{:erlang.unique_integer([:positive])}")

      outcomes = Path.join(root, "outcomes")
      File.mkdir_p!(outcomes)
      log = Path.join(outcomes, "2026-01.jsonl")

      on_exit(fn -> File.rm_rf!(root) end)

      %{root: root, log: log}
    end

    defp write_rows(log, rows) do
      File.write!(log, Enum.map_join(rows, "\n", &Jason.encode!/1) <> "\n")
    end

    test "a row with an event_id has that id" do
      event_id = Hypatia.EventId.generate()
      row = %{"event_id" => event_id, "outcome" => "success"}

      assert OutcomeTracker.row_id(row) == event_id
    end

    test "a row with none has a derived legacy id from its canonical JSON" do
      row = %{"outcome" => "success", "recipe_id" => "r1", "nested" => %{"b" => 2, "a" => 1}}

      canonical = ~s({"nested":{"a":1,"b":2},"outcome":"success","recipe_id":"r1"})
      digest = :crypto.hash(:sha256, canonical) |> Base.encode16(case: :lower)

      assert OutcomeTracker.row_id(row) == "legacy:" <> digest
    end

    test "a derived id never passes EventId.valid?/1" do
      derived = OutcomeTracker.row_id(%{"outcome" => "failure"})

      refute Hypatia.EventId.valid?(derived)
    end

    test "the id of a legacy row is the same read twice and after appends",
         %{root: root, log: log} do
      legacy = %{"outcome" => "success", "recipe_id" => "legacy-one"}
      write_rows(log, [legacy])

      id = OutcomeTracker.row_id(legacy)
      assert {:ok, ^legacy} = OutcomeTracker.find_row(id, root)
      assert {:ok, ^legacy} = OutcomeTracker.find_row(id, root)

      File.write!(log, Jason.encode!(%{"outcome" => "failure", "recipe_id" => "other"}) <> "\n", [
        :append
      ])

      assert OutcomeTracker.row_id(legacy) == id
      assert {:ok, ^legacy} = OutcomeTracker.find_row(id, root)
    end

    test "identical legacy rows share an id and find_row answers ambiguous",
         %{root: root, log: log} do
      legacy = %{"outcome" => "success", "recipe_id" => "twice"}
      write_rows(log, [legacy, legacy])

      assert {:error, {:ambiguous, 2}} =
               OutcomeTracker.find_row(OutcomeTracker.row_id(legacy), root)
    end

    test "find_row of an id no row has answers not_found", %{root: root, log: log} do
      write_rows(log, [%{"outcome" => "success", "recipe_id" => "present"}])

      assert {:error, :not_found} =
               OutcomeTracker.find_row("legacy:" <> String.duplicate("0", 64), root)
    end
  end

  describe "withdrawn evidence (E0-07)" do
    setup do
      root =
        System.tmp_dir!()
        |> Path.join("hypatia_e0_07_#{:erlang.unique_integer([:positive])}")

      File.mkdir_p!(Path.join(root, "outcomes"))
      File.mkdir_p!(Path.join(root, "recipes"))
      on_exit(fn -> File.rm_rf!(root) end)

      %{root: root}
    end

    defp e0_07_row(recipe, n, outcome \\ "success", verification \\ "verified") do
      %{
        "event_id" => "e0-07-#{recipe}-#{n}",
        "recipe_id" => recipe,
        "repo" => "repo-a",
        "bot" => "bot-a",
        "outcome" => outcome,
        "verification" => verification,
        "timestamp" => "2026-01-#{String.pad_leading("#{n}", 2, "0")}T00:00:00Z"
      }
    end

    defp e0_07_seed(root, rows) do
      log = Path.join([root, "outcomes", "2026-01.jsonl"])
      File.write!(log, Enum.map_join(rows, "\n", &Jason.encode!/1) <> "\n")
      log
    end

    defp e0_07_recipe(root, recipe) do
      path = Path.join([root, "recipes", "recipe-#{recipe}.json"])
      File.write!(path, Jason.encode!(%{"id" => recipe, "confidence" => 0.5}))
      path
    end

    defp e0_07_withdrawals(root) do
      dir = Path.join(root, "withdrawals")

      case File.ls(dir) do
        {:ok, files} ->
          Enum.flat_map(files, fn file ->
            dir
            |> Path.join(file)
            |> File.read!()
            |> String.split("\n", trim: true)
          end)

        {:error, _} ->
          []
      end
    end

    test "5 verified successes cross to adolescent/review; withdrawing 1 returns " <>
           "confidence, stage and tier to the values after 4 rows",
         %{root: root} do
      recipe = "recipe-e0-07-threshold"
      recipe_path = e0_07_recipe(root, recipe)
      rows = Enum.map(1..5, &e0_07_row(recipe, &1))

      e0_07_seed(root, Enum.take(rows, 4))

      assert {:ok, confidence_4} =
               OutcomeTracker.update_recipe_confidence_from_store(recipe, root)

      assert OutcomeTracker.annealed_strategy_from_store(recipe, :auto_execute, root) ==
               :report_only

      e0_07_seed(root, rows)

      assert {:ok, confidence_5} =
               OutcomeTracker.update_recipe_confidence_from_store(recipe, root)

      assert confidence_5 > confidence_4

      assert OutcomeTracker.annealed_strategy_from_store(recipe, :auto_execute, root) ==
               :review

      stored_5 = recipe_path |> File.read!() |> Jason.decode!()
      assert stored_5["annealing"]["stage"] == "adolescent"
      assert stored_5["annealing"]["max_tier"] == "review"

      assert {:ok, result} =
               OutcomeTracker.withdraw_outcome(
                 "e0-07-#{recipe}-5",
                 "recorded_in_error",
                 "Jonathan",
                 data_root: root
               )

      assert result.status == :withdrawn
      assert result.recipe_id == recipe
      assert {:ok, confidence_after} = result.recompute
      assert confidence_after == confidence_4

      assert OutcomeTracker.annealed_strategy_from_store(recipe, :auto_execute, root) ==
               :report_only

      stored = recipe_path |> File.read!() |> Jason.decode!()
      assert stored["annealing"]["stage"] == "nascent"
      assert stored["annealing"]["max_tier"] == "report_only"
      assert stored["successful_fixes"] == 4

      # The log still has the 5 rows; the loader and the counts do not.
      log = Path.join([root, "outcomes", "2026-01.jsonl"])
      assert log |> File.read!() |> String.split("\n", trim: true) |> length() == 5
      assert length(OutcomeTracker.load_outcome_rows(root)) == 4

      assert OutcomeTracker.qualified_outcome_counts(OutcomeTracker.load_outcome_rows(root)) == %{
               successes: 4,
               failures: 0,
               false_positives: 0,
               ignored: 0
             }

      # The withdrawal store has the one canonical record.
      assert [line] = e0_07_withdrawals(root)
      record = Jason.decode!(line)
      assert record["id"] == "e0-07-#{recipe}-5"
      assert record["grounds"] == ["recorded_in_error"]
      assert record["scope"] == "row"
      assert record["by"] == "Jonathan"
      assert is_binary(record["withdrawn_at"])

      assert line =~
               ~s({"attempted":{"grounds":["recorded_in_error"],"scope":"row"},"by":"Jonathan",)
    end

    test "a withdrawn failure row raises confidence; stage and tier follow the successes",
         %{root: root} do
      recipe = "recipe-e0-07-failure"
      e0_07_recipe(root, recipe)

      rows =
        Enum.map(1..4, &e0_07_row(recipe, &1)) ++
          [e0_07_row(recipe, 5, "failure", "failed")]

      e0_07_seed(root, rows)

      assert {:ok, confidence_before} =
               OutcomeTracker.update_recipe_confidence_from_store(recipe, root)

      # 4 successes and 1 failure: nascent. The failure does not unlock review.
      assert OutcomeTracker.annealed_strategy_from_store(recipe, :auto_execute, root) ==
               :report_only

      assert {:ok, result} =
               OutcomeTracker.withdraw_outcome(
                 "e0-07-#{recipe}-5",
                 :verification_invalid,
                 "Jonathan",
                 data_root: root
               )

      assert {:ok, confidence_after} = result.recompute
      assert confidence_after > confidence_before

      # The 4 successes remain, so the withdrawal of a failure moves no tier.
      assert OutcomeTracker.annealed_strategy_from_store(recipe, :auto_execute, root) ==
               :report_only
    end

    test "withdrawing a row that does not exist, or an ambiguous legacy id, " <>
           "returns an error and writes nothing",
         %{root: root} do
      legacy = %{"outcome" => "success", "recipe_id" => "twice", "verification" => "verified"}
      e0_07_seed(root, [legacy, legacy])

      assert {:error, :not_found} =
               OutcomeTracker.withdraw_outcome("no-such-row", "duplicate", "Jonathan",
                 data_root: root
               )

      assert {:error, {:ambiguous, 2}} =
               OutcomeTracker.withdraw_outcome(
                 OutcomeTracker.row_id(legacy),
                 "duplicate",
                 "Jonathan",
                 data_root: root
               )

      assert e0_07_withdrawals(root) == []
    end

    test "a reason outside the closed set, or a blank by, writes nothing", %{root: root} do
      recipe = "recipe-e0-07-reason"
      e0_07_seed(root, [e0_07_row(recipe, 1)])

      # Negative control: a non-lattice ground is refused, never
      # silently mapped to bottom.
      assert {:error, {:unknown_grounds, ["other"], atoms}} =
               OutcomeTracker.withdraw_outcome("e0-07-#{recipe}-1", "other", "Jonathan",
                 data_root: root
               )

      assert atoms == OutcomeTracker.withdrawal_reasons()
      refute "other" in atoms

      assert {:error, :invalid_by} =
               OutcomeTracker.withdraw_outcome("e0-07-#{recipe}-1", "duplicate", "  ",
                 data_root: root
               )

      assert e0_07_withdrawals(root) == []
      assert length(OutcomeTracker.load_outcome_rows(root)) == 1
    end

    test "double withdrawal joins: weaker changes nothing, stronger strengthens",
         %{root: root} do
      recipe = "recipe-e0-07-twice"
      e0_07_recipe(root, recipe)
      e0_07_seed(root, [e0_07_row(recipe, 1), e0_07_row(recipe, 2)])

      assert {:ok, %{status: :withdrawn}} =
               OutcomeTracker.withdraw_outcome("e0-07-#{recipe}-1", "duplicate", "Jonathan",
                 data_root: root
               )

      # Equal reason: join is the existing element, a state no-op.
      # The attempt is still audit-logged.
      assert {:ok, %{status: :already_withdrawn, element: element}} =
               OutcomeTracker.withdraw_outcome("e0-07-#{recipe}-1", "duplicate", "Jonathan",
                 data_root: root
               )

      assert element.grounds == MapSet.new(["duplicate"])
      assert length(e0_07_withdrawals(root)) == 2

      # Stronger reason: the element joins, a record carrying the
      # joined element is appended, and the row stays withdrawn.
      # There is no un-join back to the weaker element.
      assert {:ok, %{status: :strengthened, element: joined}} =
               OutcomeTracker.withdraw_outcome(
                 "e0-07-#{recipe}-1",
                 "superseded",
                 "Jonathan",
                 data_root: root,
                 evidence: "issue-984"
               )

      assert joined.grounds == MapSet.new(["duplicate", "superseded"])
      assert length(e0_07_withdrawals(root)) == 3
      assert length(OutcomeTracker.load_outcome_rows(root)) == 1

      assert {:ok, elements} = OutcomeTracker.withdrawn_elements(root)
      assert elements["e0-07-#{recipe}-1"] == joined

      # A weaker reason after strengthening still changes nothing.
      assert {:ok, %{status: :already_withdrawn, element: ^joined}} =
               OutcomeTracker.withdraw_outcome("e0-07-#{recipe}-1", "duplicate", "Jonathan",
                 data_root: root
               )

      assert length(e0_07_withdrawals(root)) == 4

      # The audit log classifies every attempt, in order, with
      # before/after elements; it never shrinks.
      assert {:ok, audit} = OutcomeTracker.withdrawal_audit(root)

      assert Enum.map(audit, & &1.classification) == [
               :withdrawn,
               :already_withdrawn,
               :strengthened,
               :already_withdrawn
             ]

      assert Enum.at(audit, 1).element_before == Enum.at(audit, 1).element_after
      assert Enum.at(audit, 2).attempted.grounds == MapSet.new(["superseded"])
      assert Enum.at(audit, 2).evidence == "issue-984"
    end

    test "identical double withdrawal: state equal, two audit entries, " <>
           "fixed point identical",
         %{root: root} do
      recipe = "recipe-e0-07-audit"
      e0_07_recipe(root, recipe)
      e0_07_seed(root, [e0_07_row(recipe, 1), e0_07_row(recipe, 2)])

      findings = [
        %{
          id: "finding-audit",
          claim: :threshold,
          evidence: [%{outcomes: ["e0-07-#{recipe}-1"]}]
        }
      ]

      fixed_point = fn ->
        {:ok, elements} = OutcomeTracker.withdrawn_elements(root)
        {:ok, graph} = Hypatia.DecisionEvidenceGraph.from_findings(findings, elements)
        {:ok, %{states: states}} = Hypatia.DecisionEvidenceGraph.propagate(graph)
        states
      end

      assert {:ok, %{status: :withdrawn}} =
               OutcomeTracker.withdraw_outcome("e0-07-#{recipe}-1", "duplicate", "Jonathan",
                 data_root: root
               )

      states_before = fixed_point.()
      {:ok, elements_before} = OutcomeTracker.withdrawn_elements(root)

      assert {:ok, %{status: :already_withdrawn, recompute: :not_retriggered}} =
               OutcomeTracker.withdraw_outcome("e0-07-#{recipe}-1", "duplicate", "Jonathan",
                 data_root: root
               )

      # State and propagation fixed point are identical; the audit
      # log grew by the no-op attempt.
      assert {:ok, ^elements_before} = OutcomeTracker.withdrawn_elements(root)
      assert fixed_point.() == states_before

      assert {:ok, audit} = OutcomeTracker.withdrawal_audit(root)
      assert length(audit) == 2
      assert Enum.map(audit, & &1.classification) == [:withdrawn, :already_withdrawn]
      assert hd(audit).element_before == Hypatia.WithdrawalReason.bottom()
    end

    test "a tampered audit entry breaks the hash chain and credits no row",
         %{root: root} do
      recipe = "recipe-e0-07-tamper"
      e0_07_seed(root, [e0_07_row(recipe, 1)])

      assert {:ok, %{status: :withdrawn}} =
               OutcomeTracker.withdraw_outcome("e0-07-#{recipe}-1", "duplicate", "Jonathan",
                 data_root: root
               )

      assert {:ok, [_entry]} = OutcomeTracker.withdrawal_audit(root)

      dir = Path.join(root, "withdrawals")
      [file] = File.ls!(dir)
      path = Path.join(dir, file)
      tampered = path |> File.read!() |> String.replace("Jonathan", "Mallory")
      File.write!(path, tampered)

      assert {:error, {:invalid_withdrawal_record, _path}} =
               OutcomeTracker.withdrawal_audit(root)

      assert {:error, _} = OutcomeTracker.withdrawn_elements(root)
      assert OutcomeTracker.load_outcome_rows(root) == []
    end

    test "a single legacy row can be withdrawn by its derived id", %{root: root} do
      legacy = %{
        "outcome" => "success",
        "recipe_id" => "legacy-recipe",
        "repo" => "repo-a",
        "verification" => "verified"
      }

      e0_07_seed(root, [legacy])

      assert {:ok, %{status: :withdrawn}} =
               OutcomeTracker.withdraw_outcome(
                 OutcomeTracker.row_id(legacy),
                 "superseded",
                 "Jonathan",
                 data_root: root
               )

      assert OutcomeTracker.load_outcome_rows(root) == []
      # Still findable for audit.
      assert {:ok, ^legacy} = OutcomeTracker.find_row(OutcomeTracker.row_id(legacy), root)
    end

    test "an unreadable withdrawal store credits no row (fail closed)", %{root: root} do
      recipe = "recipe-e0-07-corrupt"
      e0_07_seed(root, [e0_07_row(recipe, 1)])
      assert length(OutcomeTracker.load_outcome_rows(root)) == 1

      dir = Path.join(root, "withdrawals")
      File.mkdir_p!(dir)
      File.write!(Path.join(dir, "2026-01.jsonl"), "not json\n")

      assert {:error, {:invalid_withdrawal_record, _path}} =
               OutcomeTracker.withdrawn_ids(root)

      assert OutcomeTracker.load_outcome_rows(root) == []
      assert OutcomeTracker.reject_withdrawn([e0_07_row(recipe, 1)], root) == []
    end

    test "the other gate readers do not count a withdrawn row", %{root: root} do
      # Training pipeline: 10 qualified successes make a series;
      # withdrawing 1 leaves 9, below its minimum.
      recipe = "recipe-e0-07-training"
      rows = Enum.map(1..10, &e0_07_row(recipe, &1))
      e0_07_seed(root, rows)

      assert [%{recipe_id: ^recipe, count: 10}] =
               Hypatia.Neural.TrainingPipeline.build_esn_training_data(root)

      assert {:ok, %{status: :withdrawn}} =
               OutcomeTracker.withdraw_outcome("e0-07-#{recipe}-10", "duplicate", "Jonathan",
                 data_root: root
               )

      assert Hypatia.Neural.TrainingPipeline.build_esn_training_data(root) == []

      # Graph of trust: the withdrawn success creates no edge; the
      # surviving successes still do.
      graph = Hypatia.Neural.GraphOfTrust.build_from_store(root)
      assert graph.edges != []

      for n <- 1..9 do
        assert {:ok, %{status: :withdrawn}} =
                 OutcomeTracker.withdraw_outcome("e0-07-#{recipe}-#{n}", "duplicate", "Jonathan",
                   data_root: root
                 )
      end

      graph = Hypatia.Neural.GraphOfTrust.build_from_store(root)
      assert graph.edges == []
      refute Map.has_key?(graph.nodes, "repo-a")

      # Rebalancer: a withdrawn failure is not a dip template.
      failure_recipe = "recipe-e0-07-rebalancer"
      e0_07_seed(root, [e0_07_row(failure_recipe, 1, "failure", "failed")])
      assert [_template] = Hypatia.Neural.Rebalancer.load_failure_templates(root)

      assert {:ok, %{status: :withdrawn}} =
               OutcomeTracker.withdraw_outcome(
                 "e0-07-#{failure_recipe}-1",
                 "recorded_in_error",
                 "Jonathan",
                 data_root: root
               )

      assert Hypatia.Neural.Rebalancer.load_failure_templates(root) == []
    end
  end
end
