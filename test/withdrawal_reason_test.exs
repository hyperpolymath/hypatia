# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.WithdrawalReasonTest do
  @moduledoc """
  E0-07: withdrawal reasons are a hybrid lattice, not a flat enum.

  The lattice is finite (16 ground sets x 4 scopes = 64 elements),
  so the laws are checked exhaustively: every pair for idempotence,
  commutativity, absorption, bottom/top identity and the order
  characterisation, and every triple of ground sets (with each
  scope) for associativity. Exhaustion over the whole carrier is a
  proof of the laws for this lattice, not a sample. A mutant join
  that drops a ground (keeps only the first reason) fails
  absorption and monotonicity here.
  """

  use ExUnit.Case, async: true

  alias Hypatia.WithdrawalReason

  # Every element of the lattice.
  defp elements do
    atoms = WithdrawalReason.atoms()

    ground_sets =
      Enum.reduce(atoms, [[]], fn atom, sets ->
        sets ++ Enum.map(sets, &[atom | &1])
      end)

    for grounds <- ground_sets, scope <- WithdrawalReason.scopes() do
      {:ok, element} = WithdrawalReason.new(grounds, scope)
      element
    end
  end

  test "the carrier is the whole product: 16 ground sets x 4 scopes" do
    assert length(elements()) == 64
    assert length(Enum.uniq(elements())) == 64
  end

  test "join and meet are idempotent, commutative and absorbing (every pair)" do
    for a <- elements(), b <- elements() do
      assert WithdrawalReason.join(a, a) == a
      assert WithdrawalReason.meet(a, a) == a
      assert WithdrawalReason.join(a, b) == WithdrawalReason.join(b, a)
      assert WithdrawalReason.meet(a, b) == WithdrawalReason.meet(b, a)
      # Absorption: joining then meeting (and meeting then joining)
      # returns the first element. A join that dropped a ground
      # would fail this whenever the dropped ground is in a only.
      assert WithdrawalReason.meet(a, WithdrawalReason.join(a, b)) == a
      assert WithdrawalReason.join(a, WithdrawalReason.meet(a, b)) == a
    end
  end

  test "join and meet are associative (every triple of ground sets, each scope)" do
    ground_elements =
      Enum.filter(elements(), &(&1.scope == :row))

    for a <- ground_elements, b <- ground_elements, c <- ground_elements do
      assert WithdrawalReason.join(WithdrawalReason.join(a, b), c) ==
               WithdrawalReason.join(a, WithdrawalReason.join(b, c))

      assert WithdrawalReason.meet(WithdrawalReason.meet(a, b), c) ==
               WithdrawalReason.meet(a, WithdrawalReason.meet(b, c))
    end

    # The scope chain is a total order, so its join/meet (max/min)
    # are associative by the same check over scopes alone.
    scopes = for scope <- WithdrawalReason.scopes(), do: %{grounds: MapSet.new(), scope: scope}

    for a <- scopes, b <- scopes, c <- scopes do
      assert WithdrawalReason.join(WithdrawalReason.join(a, b), c) ==
               WithdrawalReason.join(a, WithdrawalReason.join(b, c))

      assert WithdrawalReason.meet(WithdrawalReason.meet(a, b), c) ==
               WithdrawalReason.meet(a, WithdrawalReason.meet(b, c))
    end
  end

  test "bottom is the join identity and meet annihilator; top conversely" do
    bottom = WithdrawalReason.bottom()
    top = WithdrawalReason.top()

    for a <- elements() do
      assert WithdrawalReason.join(a, bottom) == a
      assert WithdrawalReason.meet(a, bottom) == bottom
      assert WithdrawalReason.join(a, top) == top
      assert WithdrawalReason.meet(a, top) == a
      assert WithdrawalReason.leq?(bottom, a)
      assert WithdrawalReason.leq?(a, top)
    end
  end

  test "order is componentwise and matches join/meet (every pair)" do
    for a <- elements(), b <- elements() do
      assert WithdrawalReason.leq?(a, b) == (WithdrawalReason.join(a, b) == b)
      assert WithdrawalReason.leq?(a, b) == (WithdrawalReason.meet(a, b) == a)
      # Join is an upper bound, meet a lower bound, of both.
      assert WithdrawalReason.leq?(a, WithdrawalReason.join(a, b))
      assert WithdrawalReason.leq?(b, WithdrawalReason.join(a, b))
      assert WithdrawalReason.leq?(WithdrawalReason.meet(a, b), a)
      assert WithdrawalReason.leq?(WithdrawalReason.meet(a, b), b)
    end
  end

  test "monotonicity: joining never weakens, and a stronger element " <>
         "withdraws at least what a weaker one withdraws" do
    for a <- elements(), b <- elements() do
      joined = WithdrawalReason.join(a, b)
      # No un-join: the joined element is at least each input, in
      # grounds and in scope.
      assert MapSet.subset?(a.grounds, joined.grounds)
      assert MapSet.subset?(b.grounds, joined.grounds)
      assert WithdrawalReason.leq?(a, joined)
      assert WithdrawalReason.leq?(b, joined)

      if WithdrawalReason.leq?(a, b) do
        # Whatever a withdraws (its grounds), b withdraws too.
        assert MapSet.subset?(a.grounds, b.grounds)
        assert WithdrawalReason.join(a, b) == b
      end
    end
  end

  test "atoms are incomparable: no invented order between grounds" do
    {:ok, duplicate} = WithdrawalReason.parse("duplicate")
    {:ok, superseded} = WithdrawalReason.parse("superseded")

    refute WithdrawalReason.leq?(duplicate, superseded)
    refute WithdrawalReason.leq?(superseded, duplicate)

    assert WithdrawalReason.join(duplicate, superseded).grounds ==
             MapSet.new(["duplicate", "superseded"])

    assert WithdrawalReason.meet(duplicate, superseded) == WithdrawalReason.bottom()
  end

  test "parse: atoms joined with + are their join; scope defaults to row" do
    assert {:ok, element} = WithdrawalReason.parse("duplicate+superseded")
    assert element.grounds == MapSet.new(["duplicate", "superseded"])
    assert element.scope == :row
    assert WithdrawalReason.name(element) == "duplicate+superseded@row"

    assert {:ok, ^element} = WithdrawalReason.parse(["superseded", "duplicate"])
    assert {:ok, ^element} = WithdrawalReason.parse(element)
  end

  test "negative control: a non-lattice ground is refused, never bottom" do
    assert {:error, {:unknown_grounds, ["other"], _atoms}} =
             WithdrawalReason.parse("other")

    assert {:error, {:unknown_grounds, ["compromised"], _atoms}} =
             WithdrawalReason.parse("duplicate+compromised")

    assert {:error, {:unknown_grounds, [""], _atoms}} = WithdrawalReason.parse("")
    assert {:error, {:invalid_reason, _, _atoms}} = WithdrawalReason.parse([])

    assert {:error, {:unknown_scope, "estate", _scopes}} =
             WithdrawalReason.new(["duplicate"], "estate")
  end

  test "record fields round-trip; the single-reason form still reads" do
    {:ok, element} = WithdrawalReason.parse("duplicate+superseded")
    fields = WithdrawalReason.to_record_fields(element)
    assert fields == %{"grounds" => ["duplicate", "superseded"], "scope" => "row"}
    assert {:ok, ^element} = WithdrawalReason.from_record(fields)

    assert {:ok, single} = WithdrawalReason.from_record(%{"reason" => "duplicate"})
    assert single.grounds == MapSet.new(["duplicate"])

    assert {:error, _} =
             WithdrawalReason.from_record(%{"grounds" => ["other"], "scope" => "row"})

    assert {:error, _} =
             WithdrawalReason.from_record(%{"grounds" => [], "scope" => "row"})

    assert {:error, _} = WithdrawalReason.from_record(%{"grounds" => ["duplicate"]})
  end

  test "monotonicity at the store: appending records only grows the element " <>
         "and the withdrawn set" do
    root =
      System.tmp_dir!()
      |> Path.join("hypatia_e0_07_lattice_#{:erlang.unique_integer([:positive])}")

    File.mkdir_p!(Path.join(root, "outcomes"))
    on_exit(fn -> File.rm_rf!(root) end)

    rows =
      for n <- 1..2 do
        %{
          "event_id" => "e0-07-lattice-row-#{n}",
          "recipe_id" => "recipe-e0-07-lattice",
          "repo" => "repo-a",
          "outcome" => "success",
          "verification" => "verified"
        }
      end

    File.write!(
      Path.join([root, "outcomes", "2026-01.jsonl"]),
      Enum.map_join(rows, "\n", &Jason.encode!/1) <> "\n"
    )

    assert {:ok, %{status: :withdrawn, element: first}} =
             Hypatia.OutcomeTracker.withdraw_outcome(
               "e0-07-lattice-row-1",
               "duplicate",
               "Jonathan",
               data_root: root
             )

    assert {:ok, ids_1} = Hypatia.OutcomeTracker.withdrawn_ids(root)
    assert length(Hypatia.OutcomeTracker.load_outcome_rows(root)) == 1

    # A stronger reason for the same row, and a withdrawal of the
    # second row: elements and the withdrawn set only grow, and the
    # gate readers see a superset withdrawn.
    assert {:ok, %{status: :strengthened, element: joined}} =
             Hypatia.OutcomeTracker.withdraw_outcome(
               "e0-07-lattice-row-1",
               "superseded+verification_invalid",
               "Jonathan",
               data_root: root
             )

    assert WithdrawalReason.leq?(first, joined)
    refute WithdrawalReason.leq?(joined, first)

    assert {:ok, %{status: :withdrawn}} =
             Hypatia.OutcomeTracker.withdraw_outcome(
               "e0-07-lattice-row-2",
               "recorded_in_error",
               "Jonathan",
               data_root: root
             )

    assert {:ok, ids_2} = Hypatia.OutcomeTracker.withdrawn_ids(root)
    assert MapSet.subset?(ids_1, ids_2)
    assert Hypatia.OutcomeTracker.load_outcome_rows(root) == []
  end

  test "a scope wider than row is refused until its reach is implemented" do
    root =
      System.tmp_dir!()
      |> Path.join("hypatia_e0_07_scope_#{:erlang.unique_integer([:positive])}")

    File.mkdir_p!(Path.join(root, "outcomes"))
    on_exit(fn -> File.rm_rf!(root) end)

    row = %{
      "event_id" => "e0-07-scope-row-1",
      "recipe_id" => "recipe-e0-07-scope",
      "repo" => "repo-a",
      "outcome" => "success",
      "verification" => "verified"
    }

    File.write!(
      Path.join([root, "outcomes", "2026-01.jsonl"]),
      Jason.encode!(row) <> "\n"
    )

    for scope <- [:outcome_set, :recipe, :fleet] do
      assert {:error, {:scope_not_implemented, ^scope}} =
               Hypatia.OutcomeTracker.withdraw_outcome(
                 "e0-07-scope-row-1",
                 "duplicate",
                 "Jonathan",
                 data_root: root,
                 scope: scope
               )
    end

    refute File.exists?(Path.join(root, "withdrawals"))
    assert length(Hypatia.OutcomeTracker.load_outcome_rows(root)) == 1
  end
end
