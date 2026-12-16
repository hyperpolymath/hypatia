# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.WithdrawalReason do
  @moduledoc """
  Withdrawal reasons as a hybrid lattice (E0-07, owner direction
  2026-12-16), not a flat enum.

  An element is a pair of two dimensions, ordered componentwise:

    * **Grounds** (symbolic): a set of atomic grounds, the powerset
      lattice. Join is union, meet is intersection, order is subset,
      bottom is the empty set, top is every atom. No comparability
      between atoms is invented: `duplicate` and `superseded` are
      incomparable, and their join is the set of both.
    * **Scope** (the hybrid dimension): what the withdrawal reaches,
      the chain `row < outcome_set < recipe < fleet`. Join is the
      greater scope, meet the lesser.

  The product of two lattices is a lattice, so join/meet are
  idempotent, commutative, associative and absorbing; the test suite
  checks the laws exhaustively over this finite lattice (16 ground
  sets x 4 scopes), which is a proof by exhaustion for the laws, not
  a sample. Provenance (who withdrew, when, on what evidence) is
  data attached to a withdrawal record, not part of the order, so a
  join never loses attribution: the append-only store keeps every
  record, and the element for a row is the join of its records.

  Adding a reason can therefore never weaken a withdrawal
  (monotonicity): a second withdrawal joins with the existing
  element, a weaker or equal reason changes nothing, and there is
  no un-join. An unknown atom is refused at parse, never silently
  mapped to bottom (fail closed).

  The atomic grounds adapt the vocabulary already in the code:
  `superseded` is the stale ground, `verification_invalid` and
  `recorded_in_error` are the invalid grounds (distinct atoms: the
  verification was wrong, or the row should never have been
  recorded), and `duplicate` is the identity ground (the same event
  recorded twice). There is no `other`: a ground the set cannot
  name is a code change.

  Only `:row` scope takes effect in E0-07. Wider scopes are lattice
  elements already, so E0-33 (recipe-tier fact) and E0-35 (revision
  receipt) join onto the same structure, but
  `Hypatia.OutcomeTracker.withdraw_outcome/4` refuses a wider scope
  rather than recording a reach it does not implement.
  """

  @atoms ~w(recorded_in_error verification_invalid duplicate superseded)
  @scopes [:row, :outcome_set, :recipe, :fleet]

  @type scope :: :row | :outcome_set | :recipe | :fleet
  @type t :: %{grounds: MapSet.t(String.t()), scope: scope()}

  @doc "The closed set of atomic grounds."
  def atoms, do: @atoms

  @doc "The scope chain, least to greatest."
  def scopes, do: @scopes

  @doc "Bottom: no grounds, row scope. Not withdrawn; identity for join."
  @spec bottom() :: t()
  def bottom, do: %{grounds: MapSet.new(), scope: :row}

  @doc "Top: every ground, fleet scope."
  @spec top() :: t()
  def top, do: %{grounds: MapSet.new(@atoms), scope: :fleet}

  @doc """
  Build an element from atomic grounds and a scope. Unknown atoms
  and unknown scopes are refused.
  """
  @spec new([String.t() | atom()], scope() | String.t()) :: {:ok, t()} | {:error, term()}
  def new(grounds, scope \\ :row) when is_list(grounds) do
    grounds = Enum.map(grounds, &to_string/1)
    scope = if is_binary(scope), do: scope_atom(scope), else: scope

    cond do
      grounds -- @atoms != [] ->
        {:error, {:unknown_grounds, grounds -- @atoms, @atoms}}

      scope not in @scopes ->
        {:error, {:unknown_scope, scope, @scopes}}

      true ->
        {:ok, %{grounds: MapSet.new(grounds), scope: scope}}
    end
  end

  @doc """
  Parse a reason as written by a person: one atom, or atoms joined
  with `+` (`duplicate+superseded` is their join). An unknown atom,
  an empty part, or bottom (no grounds) is refused: a withdrawal
  with no grounds is not a withdrawal.
  """
  @spec parse(String.t() | atom() | [String.t() | atom()] | t()) ::
          {:ok, t()} | {:error, term()}
  def parse(%{grounds: grounds, scope: scope}), do: new(MapSet.to_list(grounds), scope)
  def parse(grounds) when is_list(grounds), do: parse_grounds(grounds)

  def parse(reason) when is_atom(reason), do: parse_grounds([reason])

  def parse(reason) when is_binary(reason) do
    reason
    |> String.split("+")
    |> Enum.map(&String.trim/1)
    |> parse_grounds()
  end

  def parse(other), do: {:error, {:invalid_reason, other, @atoms}}

  defp parse_grounds(grounds) do
    case new(grounds) do
      {:ok, %{grounds: set} = element} ->
        if MapSet.size(set) == 0 do
          {:error, {:invalid_reason, grounds, @atoms}}
        else
          {:ok, element}
        end

      error ->
        error
    end
  end

  defp scope_atom("row"), do: :row
  defp scope_atom("outcome_set"), do: :outcome_set
  defp scope_atom("recipe"), do: :recipe
  defp scope_atom("fleet"), do: :fleet
  defp scope_atom(other), do: other

  @doc "Join (least upper bound): union of grounds, greater scope."
  @spec join(t(), t()) :: t()
  def join(a, b) do
    %{
      grounds: MapSet.union(a.grounds, b.grounds),
      scope: Enum.max_by([a.scope, b.scope], &scope_rank/1)
    }
  end

  @doc "Meet (greatest lower bound): intersection of grounds, lesser scope."
  @spec meet(t(), t()) :: t()
  def meet(a, b) do
    %{
      grounds: MapSet.intersection(a.grounds, b.grounds),
      scope: Enum.min_by([a.scope, b.scope], &scope_rank/1)
    }
  end

  @doc "Order: `a <= b` when a's grounds are a subset and its scope no greater."
  @spec leq?(t(), t()) :: boolean()
  def leq?(a, b) do
    MapSet.subset?(a.grounds, b.grounds) and scope_rank(a.scope) <= scope_rank(b.scope)
  end

  @doc "Is this bottom (no grounds)? A bottom element withdraws nothing."
  @spec bottom?(t()) :: boolean()
  def bottom?(%{grounds: grounds}), do: MapSet.size(grounds) == 0

  defp scope_rank(scope), do: Enum.find_index(@scopes, &(&1 == scope))

  @doc "The record fields for an element: sorted grounds and the scope name."
  @spec to_record_fields(t()) :: %{String.t() => term()}
  def to_record_fields(element) do
    %{
      "grounds" => element.grounds |> MapSet.to_list() |> Enum.sort(),
      "scope" => Atom.to_string(element.scope)
    }
  end

  @doc """
  Read an element back from a withdrawal record. Accepts the
  lattice form (`grounds` + `scope`) and the single-`reason` form
  written before the lattice landed. Anything else is refused, so a
  record nobody can classify never silently counts or silently
  drops.
  """
  @spec from_record(map()) :: {:ok, t()} | {:error, term()}
  def from_record(%{"grounds" => grounds, "scope" => scope})
      when is_list(grounds) and is_binary(scope) do
    case new(grounds, scope) do
      {:ok, element} ->
        if bottom?(element), do: {:error, :bottom_grounds}, else: {:ok, element}

      error ->
        error
    end
  end

  def from_record(%{"reason" => reason}) when is_binary(reason), do: parse(reason)
  def from_record(_record), do: {:error, :invalid_withdrawal_reason}

  @doc "Display name, e.g. `duplicate+superseded@row`."
  @spec name(t()) :: String.t()
  def name(element) do
    grounds = element.grounds |> MapSet.to_list() |> Enum.sort() |> Enum.join("+")
    "#{grounds}@#{element.scope}"
  end
end
