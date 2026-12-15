# SPDX-License-Identifier: MPL-2.0
defmodule Hypatia.KyamlFuzzTest do
  @moduledoc """
  Deterministic mutation-fuzz regression gate for the KYAML reader and the
  workflow model built on it.

  This is the language-native fuzz gate for Hypatia's main parser surface
  (Elixir), rather than the dormant Rust ClusterFuzzLite workflow, which has
  no harness in this repository and therefore skips. Seeds cover block/flow
  collections, anchors/aliases, block scalars, directives and a workflow
  shape. A fixed-seed xorshift mutator applies bounded byte replacements,
  insertions, deletions, truncations and splices; every mutated input must
  produce a located `{:error, %Hypatia.Kyaml.Error{}}` or a parsed document,
  never a raise. Iteration count is bounded by default and can be raised for
  a longer local/CI run with HYPATIA_FUZZ_ITERATIONS (capped).
  """
  use ExUnit.Case, async: true

  alias Hypatia.{Kyaml, Workflow}

  @seeds [
    "name: CI\non: [push, pull_request]\njobs:\n  test:\n    runs-on: ubuntu-latest\n    timeout-minutes: 10\n    steps:\n      - uses: actions/checkout@v4\n      - run: mix test\n",
    "a: &x [1, 2.5, true, null, 'quoted', \"dq\"]\nb: *x\nc: {k: v, n: 0x10}\n",
    "%YAML 1.2\n---\nkey: |\n  literal\n  text\nother: >-\n  folded\n  scalar\n...\n",
    "- - nested\n  - seq\n- key: value\n  list: [a, b,]\n",
    "!!map {a: !!str 1, b: !!int '2'}\n",
    "a: &a [\"lol\",\"lol\",\"lol\"]\nb: &b [*a,*a,*a]\nc: [*b,*b,*b]\n"
  ]

  @interesting [
    0,
    9,
    10,
    13,
    32,
    34,
    35,
    37,
    38,
    39,
    42,
    44,
    45,
    46,
    58,
    62,
    63,
    91,
    92,
    93,
    124,
    123,
    125,
    0xEF,
    0xBB,
    0xBF
  ]

  test "mutated KYAML/workflow inputs are total: ok or located error, never a raise" do
    iterations =
      System.get_env("HYPATIA_FUZZ_ITERATIONS", "2000")
      |> String.to_integer()
      |> min(20_000)
      |> max(1)

    Enum.reduce(1..iterations, 0x9E3779B97F4A7C15, fn i, state ->
      {seed, state} = pick(state, @seeds)
      {mutated, state} = mutate(state, seed)
      assert_total(mutated, i)
      state
    end)
  end

  test "seed corpus itself parses" do
    for seed <- @seeds do
      assert {:ok, docs} = Kyaml.parse(seed)
      assert is_list(docs)
    end
  end

  defp assert_total(input, i) do
    case Kyaml.parse(input) do
      {:ok, docs} ->
        assert is_list(docs), "iteration #{i}: non-list docs for #{inspect(input)}"
        # Canonicalisation must also be total (node-budget guarded).
        for doc <- docs, do: assert(is_list(Kyaml.canonical(doc)))

      {:error, %Kyaml.Error{code: code}} ->
        assert is_binary(code) and code != ""

      other ->
        flunk(
          "iteration #{i}: unexpected Kyaml.parse result #{inspect(other)} for #{inspect(input)}"
        )
    end

    case Workflow.parse(input, "fuzz.yml") do
      {:ok, nil} ->
        :ok

      {:ok, %Workflow{}} ->
        :ok

      {:error, %Kyaml.Error{}} ->
        :ok

      other ->
        flunk(
          "iteration #{i}: unexpected Workflow.parse result #{inspect(other)} for #{inspect(input)}"
        )
    end
  end

  # xorshift64* — deterministic across runs/platforms, no :rand seed drift.
  defp next(state) do
    x = bxor(state, bsr(state, 12))
    x = bxor(x, band(bsl(x, 25), 0xFFFFFFFFFFFFFFFF))
    x = bxor(x, bsr(x, 27))
    {band(x * 0x2545F4914F6CDD1D, 0xFFFFFFFFFFFFFFFF), x}
  end

  defp pick(state, list) do
    {n, state} = next(state)
    {Enum.at(list, rem(n, length(list))), state}
  end

  defp mutate(state, seed) do
    {rounds, state} = next(state)
    rounds = 1 + rem(rounds, 8)

    Enum.reduce(1..rounds, {seed, state}, fn _, {input, st} ->
      {op, st} = next(st)
      bytes = :binary.bin_to_list(input)
      size = length(bytes)

      mutated =
        case rem(op, 5) do
          0 when size > 0 ->
            {pos, _} = next(st)
            {byte, _} = pick(st, @interesting)
            List.replace_at(bytes, rem(pos, size), byte)

          1 ->
            {pos, _} = next(st)
            {byte, _} = pick(st, @interesting)
            List.insert_at(bytes, rem(pos, size + 1), byte)

          2 when size > 1 ->
            {pos, _} = next(st)
            List.delete_at(bytes, rem(pos, size))

          3 when size > 1 ->
            {pos, _} = next(st)
            Enum.take(bytes, rem(pos, size))

          _ ->
            {other, _} = pick(st, @seeds)
            {pos, _} = next(st)
            cut = if size == 0, do: 0, else: rem(pos, size)
            Enum.take(bytes, cut) ++ :binary.bin_to_list(other)
        end

      # Hard input bound: fuzzing must stay a bounded CI gate.
      {mutated |> Enum.take(4096) |> :binary.list_to_bin(), st}
    end)
  end

  defp bxor(a, b), do: Bitwise.bxor(a, b)
  defp band(a, b), do: Bitwise.band(a, b)
  defp bsl(a, b), do: Bitwise.bsl(a, b)
  defp bsr(a, b), do: Bitwise.bsr(a, b)
end
