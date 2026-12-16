# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.WithdrawalReceiptTest do
  @moduledoc """
  E0-35: a withdrawal writes a revision receipt.

  The revision is a new receipt (its own `event_id`) with verdict
  `withdrawn` whose parent is the receipt of the withdrawn row, so
  the receipt log shows the withdrawal and the history is kept
  (P3). It records the lattice element before and after the join,
  the hash-chained audit entry it rests on, the fibre (the audit
  witnesses of the element) before and after, and the attempt
  classification. A row with no receipt (a legacy row) gets no
  revision receipt and the withdrawal still succeeds, with a log
  line that says why.
  """
  use ExUnit.Case, async: false

  import ExUnit.CaptureLog

  alias Hypatia.{EventId, OutcomeTracker, Receipt}

  setup do
    root =
      Path.join(System.tmp_dir!(), "withdrawal_receipt_#{System.unique_integer([:positive])}")

    File.mkdir_p!(Path.join(root, "outcomes"))
    on_exit(fn -> File.rm_rf!(root) end)
    {:ok, root: root}
  end

  # A stored row with a receipt, as the outcome log and the receipt
  # log hold them before any withdrawal.
  defp seed_row_with_receipt(root, extra \\ %{}) do
    row =
      Map.merge(
        %{
          "event_id" => EventId.generate(),
          "outcome" => "success",
          "verification" => "failed",
          "recipe_id" => "recipe-e0-35",
          "repo" => "owner/repo",
          "file" => "a.ex"
        },
        extra
      )

    File.write!(
      Path.join([root, "outcomes", "2026-12.jsonl"]),
      Jason.encode!(row) <> "\n",
      [:append]
    )

    ctx = %{
      kind: :local_caller,
      log: "outcomes/2026-12.jsonl",
      line: "1",
      row_sha256: String.duplicate("b", 64)
    }

    :ok = Receipt.write(root, row, ctx: ctx)
    row
  end

  defp withdrawn_receipts(root),
    do: Enum.filter(Receipt.all(root), &(&1["verdict"] == "withdrawn"))

  test "(a) a withdrawal appends 1 receipt: verdict withdrawn, new event_id, parent is the row's receipt",
       %{root: root} do
    row = seed_row_with_receipt(root)
    [parent] = Receipt.all(root)

    assert {:ok, result} =
             OutcomeTracker.withdraw_outcome(row["event_id"], "duplicate", "Jonathan",
               data_root: root
             )

    assert result.status == :withdrawn
    assert {:ok, revision_id} = result.revision_receipt
    assert revision_id != row["event_id"]
    assert EventId.valid?(revision_id)

    assert [revision] = withdrawn_receipts(root)
    assert revision["event_id"] == revision_id
    assert revision["parent_event_ids"] == [parent["event_id"]]
    # The claim the parent made is kept, not rewritten (P3/P4).
    assert revision["assertion"] == parent["assertion"]
    assert revision["qualification"] == parent["qualification"]
    assert revision["missing_evidence"] == parent["missing_evidence"]
    assert revision["proof_or_test_ref"] == parent["proof_or_test_ref"]
  end

  test "the revision records element before/after, audit hash-chain ref, fibre before/after, classification",
       %{root: root} do
    row = seed_row_with_receipt(root)

    assert {:ok, _} =
             OutcomeTracker.withdraw_outcome(row["event_id"], "duplicate", "Jonathan",
               data_root: root
             )

    assert {:ok, audit} = OutcomeTracker.withdrawal_audit(root)
    assert [entry] = audit
    assert [revision] = withdrawn_receipts(root)
    w = revision["withdrawal"]

    assert w["classification"] == "withdrawn"
    assert w["element_before"] == %{"grounds" => [], "scope" => "row"}
    assert w["element_after"] == %{"grounds" => ["duplicate"], "scope" => "row"}
    assert w["audit_entry_sha256"] == entry.entry_sha256
    assert w["audit_prev_sha256"] == String.duplicate("0", 64)
    # The fibre is the witness set of the element: the audit entries
    # for this row. Before: none. After: exactly the new entry, so
    # no witness is dropped or invented.
    assert w["fibre_before"] == []
    assert w["fibre_after"] == [entry.entry_sha256]
  end

  test "strengthened and already_withdrawn attempts each append a classified revision, fibre only grows",
       %{root: root} do
    row = seed_row_with_receipt(root)
    id = row["event_id"]

    assert {:ok, %{status: :withdrawn}} =
             OutcomeTracker.withdraw_outcome(id, "duplicate", "Jonathan", data_root: root)

    assert {:ok, %{status: :strengthened}} =
             OutcomeTracker.withdraw_outcome(id, "superseded", "Jonathan", data_root: root)

    assert {:ok, %{status: :already_withdrawn}} =
             OutcomeTracker.withdraw_outcome(id, "duplicate", "Jonathan", data_root: root)

    revisions = withdrawn_receipts(root)
    assert length(revisions) == 3

    assert Enum.map(revisions, & &1["withdrawal"]["classification"]) ==
             ["withdrawn", "strengthened", "already_withdrawn"]

    [first, second, third] = revisions
    assert second["withdrawal"]["element_before"]["grounds"] == ["duplicate"]
    assert second["withdrawal"]["element_after"]["grounds"] == ["duplicate", "superseded"]
    # A no-op attempt: before and after elements equal, distinctly
    # classified, still recorded.
    assert third["withdrawal"]["element_before"] == third["withdrawal"]["element_after"]

    for {earlier, later} <- [{first, second}, {second, third}] do
      assert later["withdrawal"]["fibre_before"] == earlier["withdrawal"]["fibre_after"]

      assert later["withdrawal"]["fibre_after"] ==
               later["withdrawal"]["fibre_before"] ++
                 [later["withdrawal"]["audit_entry_sha256"]]
    end

    # Every revision's parent is the row's receipt, never a revision.
    assert Enum.all?(revisions, &(&1["parent_event_ids"] == [id]))
    assert length(Enum.uniq(Enum.map(revisions, & &1["event_id"]))) == 3
  end

  test "(b) the receipt of the row is still in the log, unchanged", %{root: root} do
    row = seed_row_with_receipt(root)
    before = Receipt.all(root)

    assert {:ok, _} =
             OutcomeTracker.withdraw_outcome(row["event_id"], "duplicate", "Jonathan",
               data_root: root
             )

    after_receipts = Receipt.all(root)
    assert length(after_receipts) == length(before) + 1
    assert Enum.take(after_receipts, length(before)) == before
  end

  test "(d) a legacy row gets no revision receipt; the withdrawal succeeds and logs why",
       %{root: root} do
    legacy = %{
      "outcome" => "success",
      "verification" => "failed",
      "recipe_id" => "recipe-e0-35-legacy",
      "repo" => "owner/repo",
      "file" => "a.ex"
    }

    File.write!(Path.join([root, "outcomes", "2026-12.jsonl"]), Jason.encode!(legacy) <> "\n")
    id = OutcomeTracker.row_id(legacy)
    assert String.starts_with?(id, "legacy:")

    log =
      capture_log(fn ->
        assert {:ok, result} =
                 OutcomeTracker.withdraw_outcome(id, "duplicate", "Jonathan", data_root: root)

        assert result.status == :withdrawn
        assert result.revision_receipt == {:skipped, :no_parent_receipt}
        send(self(), :done)
      end)

    assert_received :done
    assert log =~ "withdrawal_revision_receipt_skipped"
    assert log =~ "no_parent_receipt"
    assert Receipt.all(root) == []
    # The withdrawal itself is in the audit log.
    assert {:ok, [%{classification: :withdrawn}]} = OutcomeTracker.withdrawal_audit(root)
  end

  test "a row with an event_id but no receipt also gets no revision, and says so",
       %{root: root} do
    row = %{
      "event_id" => EventId.generate(),
      "outcome" => "success",
      "verification" => "failed",
      "recipe_id" => "recipe-e0-35-noreceipt",
      "repo" => "owner/repo",
      "file" => "a.ex"
    }

    File.write!(Path.join([root, "outcomes", "2026-12.jsonl"]), Jason.encode!(row) <> "\n")

    log =
      capture_log(fn ->
        assert {:ok, result} =
                 OutcomeTracker.withdraw_outcome(row["event_id"], "duplicate", "Jonathan",
                   data_root: root
                 )

        assert result.revision_receipt == {:skipped, :no_parent_receipt}
      end)

    assert log =~ "withdrawal_revision_receipt_skipped"
    assert Receipt.all(root) == []
  end

  test "build_withdrawal/2 refuses a fibre that drops or invents a witness", %{root: root} do
    row = seed_row_with_receipt(root)
    [parent] = Receipt.all(root)
    entry = String.duplicate("c", 64)
    other = String.duplicate("d", 64)

    ctx = %{
      event_id: EventId.generate(),
      classification: :withdrawn,
      element_before: Hypatia.WithdrawalReason.bottom(),
      element_after: %{grounds: MapSet.new(["duplicate"]), scope: :row},
      audit_entry_sha256: entry,
      audit_prev_sha256: String.duplicate("0", 64),
      fibre_before: [],
      fibre_after: [entry],
      by: "Jonathan",
      source_log: "withdrawals/2026-12.jsonl",
      source_line: "1"
    }

    revision = Receipt.build_withdrawal(parent, ctx)
    assert revision["verdict"] == "withdrawn"
    assert revision["parent_event_ids"] == [row["event_id"]]

    assert_raise ArgumentError, fn ->
      Receipt.build_withdrawal(parent, %{ctx | fibre_after: [other]})
    end

    assert_raise ArgumentError, fn ->
      Receipt.build_withdrawal(parent, %{ctx | fibre_before: [other], fibre_after: [entry]})
    end

    assert_raise ArgumentError, fn ->
      Receipt.build_withdrawal(parent, %{ctx | classification: :strengthened})
    end
  end

  # (c) The Nickel contract. Needs the nickel binary; skipped,
  # loudly, without it (CI installs it).
  describe "the Nickel contract (c)" do
    @nickel System.get_env("NICKEL") || System.find_executable("nickel")

    defp check_contract(receipt) do
      dir = Path.join(System.tmp_dir!(), "receipt_ncl_#{System.unique_integer([:positive])}")
      File.mkdir_p!(dir)
      json = Path.join(dir, "r.json")
      ncl = Path.join(dir, "c.ncl")
      File.write!(json, Jason.encode!(receipt))
      schema = Path.expand("schema/receipt.ncl")
      File.write!(ncl, "let s = import \"#{schema}\" in (import \"#{json}\") | s.Receipt\n")
      result = System.cmd(@nickel, ["export", "--format", "json", ncl], stderr_to_stdout: true)
      File.rm_rf!(dir)
      result
    end

    defp reseal(receipt) do
      body = Map.delete(receipt, "receipt_sha256")
      {:ok, line} = Receipt.encode(body)
      Map.put(body, "receipt_sha256", :crypto.hash(:sha256, line) |> Base.encode16(case: :lower))
    end

    if @nickel == nil do
      @tag skip: "nickel is not installed: the contract was NOT checked"
    end

    test "a withdrawal revision receipt satisfies the contract; tampered ones do not",
         %{root: root} do
      row = seed_row_with_receipt(root)

      assert {:ok, _} =
               OutcomeTracker.withdraw_outcome(row["event_id"], "duplicate", "Jonathan",
                 data_root: root
               )

      assert [revision] = withdrawn_receipts(root)
      assert {_, 0} = check_contract(revision)

      # Classification that contradicts the elements.
      bad = revision |> put_in(["withdrawal", "classification"], "already_withdrawn") |> reseal()
      assert {_, code} = check_contract(bad)
      assert code != 0

      # A fibre that drops the audit witness.
      bad = revision |> put_in(["withdrawal", "fibre_after"], []) |> reseal()
      assert {_, code} = check_contract(bad)
      assert code != 0

      # An element that weakens.
      bad =
        revision
        |> put_in(["withdrawal", "element_after"], %{"grounds" => [], "scope" => "row"})
        |> reseal()

      assert {_, code} = check_contract(bad)
      assert code != 0

      # A withdrawal object on a non-withdrawn receipt, and a
      # withdrawn verdict with no withdrawal object.
      [parent] = Enum.reject(Receipt.all(root), &(&1["verdict"] == "withdrawn"))
      bad = parent |> Map.put("withdrawal", revision["withdrawal"]) |> reseal()
      assert {_, code} = check_contract(bad)
      assert code != 0

      bad = revision |> Map.delete("withdrawal") |> reseal()
      assert {_, code} = check_contract(bad)
      assert code != 0
    end
  end
end
