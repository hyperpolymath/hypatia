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
      that also name the category and the description of their finding.

  There is no rebalancing and no synthetic row. With fewer than
  200 rows, or fewer than 20 on either side, the head stays untrained and
  says why.

  ## Features

  Everything comes from the fields that a routed pattern has in production
  (`recipe_id`, `category`, `severity`, `description`), for training and for use
  alike, through the one function `vector/2`. The file is read out of the
  description, because the pattern has no field for it.
  """

  alias Hypatia.Neural.RadialNeuralNetwork
  alias Hypatia.OutcomeTracker

  @min_rows 200
  @min_each 20
  # A recipe or a file type needs this many training rows to get its own input.
  @min_support 5
  @centers 40
  @ridge 0.1
  @seed 20_261_225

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

  @doc "Train on the rescan-verified outcomes of a data root."
  def train_from_store(data_root), do: data_root |> training_examples() |> train()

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

  # A row that was held out from training for an evaluation stays out of it.
  defp replay_truth(%{"part" => "held_out"}), do: nil
  defp replay_truth(%{"verdict" => "verified"}), do: true
  defp replay_truth(%{"verdict" => v}) when v in ["incomplete", "no_op", "failed"], do: false
  defp replay_truth(_), do: nil

  defp logged_examples(data_root) do
    for row <- OutcomeTracker.load_outcome_rows(data_root),
        is_binary(row["category"]) and is_binary(row["description"]) and
          is_binary(row["recipe_id"]),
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
      one_hot(Map.get(finding, "recipe_id"), head.recipes) ++
      one_hot(extension(file), head.extensions)
  end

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

  defp digest(examples) do
    examples
    |> Enum.map(fn {finding, held} ->
      Enum.map_join(~w(recipe_id category severity description), <<0>>, &text(finding, &1)) <>
        <<0>> <> to_string(held)
    end)
    |> Enum.sort()
    |> Enum.join("\n")
    |> then(&:crypto.hash(:sha256, &1))
    |> Base.encode16(case: :lower)
  end
end
