# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.Neural.FixOutcome do
  @moduledoc """
  The outcome head of the RBF network: will the fix of this finding hold?

  A recipe has one confidence for every finding it matches, but the same script
  removes a hardcoded temporary path from a shell file and never from a workflow
  file. This head learns that difference from outcomes that a rescan decided. It
  estimates the probability that the finding is gone after the fix, and the
  coordinator uses it as its confidence, which can only demote.

  ## Training data

  Only rescan truth counts. `training_examples/1` reads, under the data root:

    * `replay/*.jsonl`: rows of `Hypatia.Replay.Collector` (NS-05);
    * the outcome log, through `OutcomeTracker`: qualified, non-withdrawn rows
      that a rescan decided (a `verified` success, or a `still_present` false
      positive) and that also name the category and the description of their
      finding. A failure that only a producer reported is not rescan truth.

  There is no rebalancing and no synthetic row. With fewer than
  200 rows, or fewer than 20 on either side, the head stays untrained and
  says why.

  ## Features

  Everything comes from the fields that a routed pattern has in production
  (`recipe_id`, `category`, `severity`, `description`, and the `code_context` that
  `PatternAnalyzer` adds with `code_context/2`), for training and for use alike,
  through the one function `vector/2`. The file name is read out of the
  description, because the pattern has no field for it.
  """

  alias Hypatia.Neural.RadialNeuralNetwork
  alias Hypatia.OutcomeTracker

  @min_rows 200
  @min_each 20
  # A recipe or a file type needs this many training rows to get its own input.
  @min_support 5
  # Chosen by cross-validation by repository on the training part (NS-05).
  @centers 80
  @ridge 0.001
  @seed 20_261_225

  # The rows that `OutcomeTracker.record_and_verify/5` writes after a rescan.
  @rescanned [{"success", "verified"}, {"false_positive", "still_present"}]

  @kinds ~w(edge letter digit expansion quote space sign)
  @context_keys Enum.map(@kinds, &("after_" <> &1)) ++
                  Enum.map(@kinds, &("before_" <> &1)) ++ ["on_comment", "places"]

  defstruct network: nil,
            recipes: [],
            extensions: [],
            trained: false,
            reason: :no_outcomes,
            provenance: %{}

  @doc "An untrained head."
  def init, do: %__MODULE__{}

  @doc """
  Train on `{finding, held?}` examples.

  Returns a trained head, or an untrained one whose `:reason` names what is
  missing. Options `:num_centers`, `:ridge` and `:seed` go to the network.
  """
  def train(examples, opts \\ []) do
    yes = Enum.count(examples, &elem(&1, 1))
    total = length(examples)

    if total < @min_rows or yes < @min_each or total - yes < @min_each do
      %__MODULE__{reason: {:insufficient_outcomes, %{rows: total, held: yes}}}
    else
      findings = Enum.map(examples, &elem(&1, 0))

      head = %__MODULE__{
        recipes: supported(findings, &Map.get(&1, "recipe_id")),
        extensions: supported(findings, &extension(file(&1)))
      }

      counted =
        examples
        |> Enum.group_by(&vector(head, elem(&1, 0)), &elem(&1, 1))
        |> Enum.map(fn {v, outcomes} -> {v, Enum.count(outcomes, & &1), length(outcomes)} end)

      network =
        RadialNeuralNetwork.train_outcomes(
          RadialNeuralNetwork.init(),
          counted,
          Keyword.merge([num_centers: @centers, ridge: @ridge, seed: @seed], opts)
        )

      %{
        head
        | network: network,
          trained: true,
          reason: nil,
          provenance: %{rows: total, held: yes, digest: digest(examples)}
      }
    end
  end

  @doc """
  Train on the rescan-verified outcomes of a data root.

  A `previous` head that was trained on the same outcomes is returned as it is,
  so that a learning cycle without new outcomes costs only the read.
  """
  def train_from_store(data_root, previous \\ init()) do
    examples = training_examples(data_root)

    if previous.trained and previous.provenance.digest == digest(examples),
      do: previous,
      else: train(examples)
  end

  @doc """
  The prediction for a finding: `%{probability: p, is_novel: boolean}`.

  A finding whose recipe has no training outcomes is novel, and so is one that is
  far from every center. A novel finding is held for a person.
  """
  def predict(%__MODULE__{trained: true} = head, finding) do
    input = vector(head, finding)

    %{
      probability: RadialNeuralNetwork.probability(head.network, input),
      is_novel:
        Map.get(finding, "recipe_id") not in head.recipes or
          match?({:novel, _}, RadialNeuralNetwork.detect_novelty(head.network, input))
    }
  end

  @doc "The training examples under a data root, in a fixed order."
  def training_examples(data_root) do
    replay =
      for path <- data_root |> Path.join("replay/*.jsonl") |> Path.wildcard() |> Enum.sort(),
          line <- File.stream!(path),
          {:ok, row} <- [Jason.decode(line)],
          # A generator, not `held = …`: a comprehension drops an item whose
          # assignment is false, which would drop every fix that did not hold.
          held <- [replay_truth(row)],
          is_boolean(held),
          do: {row, held}

    replay ++ logged_examples(data_root)
  end

  # What an evaluation kept out of training stays out of it: the held-out rows,
  # and the near copies, which come from held-out repositories too.
  defp replay_truth(%{"part" => part}) when part != "train", do: nil
  defp replay_truth(%{"verdict" => "verified"}), do: true
  defp replay_truth(%{"verdict" => v}) when v in ["incomplete", "no_op", "failed"], do: false
  defp replay_truth(_), do: nil

  defp logged_examples(data_root) do
    for row <- OutcomeTracker.load_outcome_rows(data_root),
        is_binary(row["category"]) and is_binary(row["description"]) and
          is_binary(row["recipe_id"]),
        {row["outcome"], row["verification"]} in @rescanned,
        OutcomeTracker.qualified_outcome?(row),
        do: {row, row["outcome"] == "success"}
  end

  # ── Features ───────────────────────────────────────────

  @doc false
  def vector(head, finding) do
    description = text(finding, "description")
    file = file(finding)

    [
      severity(text(finding, "severity")),
      count(description),
      flag(String.contains?(description, "(embedded")),
      flag(String.starts_with?(description, "CONFIG:")),
      flag(String.contains?(file, ".github/workflows/")),
      flag(Regex.match?(~r{(^|/)(tests?|examples?|fixtures?|benches)/}, file))
    ] ++
      context_inputs(Map.get(finding, "code_context")) ++
      one_hot(Map.get(finding, "recipe_id"), head.recipes) ++
      one_hot(extension(file), head.extensions)
  end

  @doc """
  What surrounds the thing that a finding names, in the file it names.

  The marker is the first word of the description that the file also contains; a
  word with a sign in it (`/tmp/`, `String.to_atom`) goes before a plain one. The
  result says, for all places of the marker, which kinds of character follow it
  and precede it, how many places are on comment lines, and how many places
  there are. Nothing in it knows a category, a recipe or a fix script.

  A pattern has no field for the code, so the caller that has the file computes
  this once, at routing time, and stores it as `"code_context"`.
  """
  def code_context(text, description) when is_binary(text) and is_binary(description) do
    case marker(text, description) do
      nil ->
        nil

      marker ->
        places =
          for line <- String.split(text, "\n"),
              [before | rest] = String.split(line, marker),
              {left, right} <- Enum.zip([before | rest], rest),
              do: {kind(String.last(left)), kind(String.first(right)), comment?(line)}

        total = length(places)
        share = fn picked -> Float.round(Enum.count(places, picked) / total, 3) end

        Map.new(
          Enum.map(@kinds, &{"after_" <> &1, share.(fn {_, a, _} -> a == &1 end)}) ++
            Enum.map(@kinds, &{"before_" <> &1, share.(fn {b, _, _} -> b == &1 end)}) ++
            [
              {"on_comment", share.(&elem(&1, 2))},
              {"places", Float.round(min(:math.log10(1 + total) / 3, 1.0), 3)}
            ]
        )
    end
  end

  def code_context(_text, _description), do: nil

  defp marker(text, description) do
    [subject | _] = String.split(description, ~r/ in \S+(?: \(.*)?$/s)

    subject
    |> String.split(~r/[\s(),]+/, trim: true)
    |> Enum.filter(&(String.length(&1) > 1 and String.contains?(text, &1)))
    |> Enum.sort_by(&Regex.match?(~r/^[A-Za-z]+$/, &1))
    |> List.first()
  end

  defp kind(nil), do: "edge"
  defp kind(<<c, _::binary>>) when c in ?a..?z or c in ?A..?Z or c == ?_, do: "letter"
  defp kind(<<c, _::binary>>) when c in ?0..?9, do: "digit"
  defp kind(<<c, _::binary>>) when c in [?$, ?{, ?}, ?%], do: "expansion"
  defp kind(<<c, _::binary>>) when c in [?", ?', ?`], do: "quote"
  defp kind(<<c, _::binary>>) when c in [?\s, ?\t], do: "space"
  defp kind(_), do: "sign"

  defp comment?(line), do: Regex.match?(~r{^\s*(#|//|--|;|\*)}, line)

  defp context_inputs(%{} = context) do
    [0.0 | Enum.map(@context_keys, &(Map.get(context, &1) || 0.0))]
  end

  # The first input says that there is no context, which is not the same as zeros.
  defp context_inputs(_none), do: [1.0 | Enum.map(@context_keys, fn _ -> 0.0 end)]

  @doc false
  # "… in path/to/file (note)": the description names the file last.
  def file(finding) do
    case Regex.run(~r/ in (\S+)(?: \(.*)?$/s, text(finding, "description")) do
      [_, file] -> file
      _ -> ""
    end
  end

  defp extension(file), do: file |> Path.extname() |> String.downcase()

  defp text(finding, key) do
    case Map.get(finding, key) do
      value when is_binary(value) -> value
      _ -> ""
    end
  end

  defp supported(findings, field) do
    findings
    |> Enum.frequencies_by(field)
    |> Enum.filter(fn {value, n} -> is_binary(value) and n >= @min_support end)
    |> Enum.map(&elem(&1, 0))
    |> Enum.sort()
  end

  # The last input stands for a value without its own input.
  defp one_hot(value, known) do
    Enum.map(known, &flag(&1 == value)) ++ [flag(value not in known)]
  end

  defp flag(true), do: 1.0
  defp flag(false), do: 0.0

  # "12 HTTP (non-HTTPS) URLs in …": how many sites one fix has to remove.
  defp count(description) do
    case Regex.run(~r/^(\d+) /, description) do
      [_, digits] -> min(:math.log10(1 + String.to_integer(digits)) / 3, 1.0)
      _ -> 0.0
    end
  end

  defp severity(value) do
    case String.downcase(value) do
      "critical" -> 1.0
      "high" -> 0.8
      "low" -> 0.3
      "info" -> 0.1
      _ -> 0.5
    end
  end

  @doc "Names a set of training examples by content. The order does not matter."
  def digest(examples) do
    examples
    |> Enum.map(fn {finding, held} ->
      Enum.map_join(~w(recipe_id category severity description), <<0>>, &text(finding, &1)) <>
        <<0>> <>
        inspect(context_inputs(Map.get(finding, "code_context")), limit: :infinity) <>
        <<0>> <> to_string(held)
    end)
    |> Enum.sort()
    |> Enum.join("\n")
    |> then(&:crypto.hash(:sha256, &1))
    |> Base.encode16(case: :lower)
  end
end
