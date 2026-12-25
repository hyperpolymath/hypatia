# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.Neural.RadialNeuralNetwork do
  @moduledoc """
  Radial Basis Function (RBF) Neural Network for Hypatia.

  A three-layer network using Gaussian radial basis functions for
  interpolation and classification of findings. Particularly effective
  for the "is this finding similar to known patterns?" problem.

  Architecture:
  - Input layer: finding feature vector
  - Hidden layer: RBF neurons with Gaussian activation (centers + widths)
  - Output layer: linear combination of RBF activations

  Key properties:
  - Universal approximation with fewer neurons than MLP
  - Centers learned via k-means clustering on training data
  - Widths set by average inter-center distance
  - Output weights trained via least squares (fast, no backprop needed)
  - Naturally provides confidence measure (distance to nearest center)

  This enables:
  - Finding classification (which category does this finding belong to?)
  - Novelty detection (findings far from all centers are novel)
  - Confidence estimation (closeness to centers = higher confidence)
  - Pattern similarity search (find centers closest to a query)
  """

  require Logger

  @default_num_centers 20
  @kmeans_max_iterations 50
  @newton_max_iterations 60
  # Scale factor for RBF widths
  @width_scale 1.5

  defstruct centers: [],
            widths: [],
            output_weights: [],
            num_inputs: 0,
            num_centers: 0,
            num_outputs: 1,
            trained: false,
            training_stats: %{}

  # --- Public API ---

  @doc "Initialize an RBF network with specified architecture"
  def init(opts \\ []) do
    num_centers = Keyword.get(opts, :num_centers, @default_num_centers)

    %__MODULE__{
      num_centers: num_centers,
      num_outputs: Keyword.get(opts, :num_outputs, 1)
    }
  end

  @doc "Train the RBF network on labeled data"
  def train(%__MODULE__{} = rbf, data, targets) when length(data) >= 5 do
    num_inputs = length(List.first(data, []))
    num_centers = min(rbf.num_centers, length(data))

    # Step 1: K-means clustering to find centers
    centers = kmeans(data, num_centers)

    # Step 2: Compute widths (average distance to nearest center)
    widths = compute_widths(centers)

    # Step 3: Compute hidden layer activations for all training data
    activations =
      Enum.map(data, fn input ->
        Enum.map(Enum.zip(centers, widths), fn {center, width} ->
          gaussian(input, center, width)
        end)
      end)

    # Step 4: Solve for output weights (least squares)
    output_weights = solve_least_squares(activations, targets)

    # Compute training error
    predictions =
      Enum.map(activations, fn acts ->
        Enum.zip(acts, output_weights) |> Enum.reduce(0.0, fn {a, w}, acc -> acc + a * w end)
      end)

    mse =
      Enum.zip(predictions, targets)
      |> Enum.reduce(0.0, fn {p, t}, acc -> acc + (p - t) * (p - t) end)
      |> Kernel./(length(targets))

    Logger.info(
      "RBF trained: #{num_centers} centers, #{num_inputs} inputs, MSE=#{Float.round(mse, 6)}"
    )

    %{
      rbf
      | centers: centers,
        widths: widths,
        output_weights: output_weights,
        num_inputs: num_inputs,
        num_centers: num_centers,
        trained: true,
        training_stats: %{mse: mse, samples: length(data), centers: num_centers}
    }
  end

  def train(%__MODULE__{} = rbf, _data, _targets) do
    Logger.warning("RBF: insufficient training data (need >= 5 samples)")
    rbf
  end

  @doc "Predict output for an input vector"
  def predict(%__MODULE__{trained: false}, _input), do: {0.5, 0.0}

  def predict(%__MODULE__{} = rbf, input) do
    activations =
      Enum.map(Enum.zip(rbf.centers, rbf.widths), fn {center, width} ->
        gaussian(input, center, width)
      end)

    output =
      Enum.zip(activations, rbf.output_weights)
      |> Enum.reduce(0.0, fn {a, w}, acc -> acc + a * w end)

    # Confidence = max activation (how close to a known center)
    confidence = Enum.max(activations, fn -> 0.0 end)

    {sigmoid(output), confidence}
  end

  @doc """
  Fit the network to counted yes/no outcomes, with a logistic output.

  `examples` is a list of `{vector, yes, total}` with distinct vectors. Unlike
  `train/3`, which regresses a raw target and then squashes it (so an output
  never leaves 0.5..0.74 for targets in 0..1), the output weights here maximise
  the penalised likelihood of the outcomes, so `probability/2` estimates the
  share of yes. The first weight is the intercept and is not penalised.

  The same examples and options always give the same network. Options:
  `:num_centers` (default 20), `:ridge` (default 1.0), `:seed` (default 1).
  """
  def train_outcomes(%__MODULE__{} = rbf, [_ | _] = examples, opts \\ []) do
    examples = Enum.sort(examples)
    vectors = Enum.map(examples, &elem(&1, 0))
    k = min(Keyword.get(opts, :num_centers, @default_num_centers), length(vectors))
    seed = Keyword.get(opts, :seed, 1)

    centers = vectors |> spread_centers(k, seed) |> refine_centers(vectors)
    widths = compute_widths(centers)
    fitted = %{rbf | centers: centers, widths: widths}

    rows =
      Enum.map(examples, fn {vector, yes, total} -> {activations(fitted, vector), yes, total} end)

    weights = fit_logistic(rows, length(centers) + 1, Keyword.get(opts, :ridge, 1.0))
    samples = Enum.reduce(examples, 0, fn {_, _, total}, acc -> acc + total end)

    %{
      fitted
      | output_weights: weights,
        num_inputs: length(hd(vectors)),
        num_centers: length(centers),
        trained: true,
        training_stats: %{samples: samples, distinct: length(vectors), centers: length(centers)}
    }
  end

  @doc "The estimated share of yes for an input of a `train_outcomes/3` network."
  def probability(%__MODULE__{trained: true} = rbf, input) do
    rbf |> activations(input) |> dot(rbf.output_weights) |> sigmoid()
  end

  # The intercept, then one activation for each center.
  defp activations(rbf, input) do
    [1.0 | Enum.zip_with(rbf.centers, rbf.widths, &gaussian(input, &1, &2))]
  end

  # k-means++ on the distinct vectors: each next center is drawn with a chance
  # in proportion to its squared distance from the centers so far.
  defp spread_centers(vectors, k, seed) do
    state = :rand.seed_s(:exsss, {seed, seed + 1, seed + 2})
    {first, state} = :rand.uniform_s(length(vectors), state)
    start = Enum.at(vectors, first - 1)
    distances = Enum.map(vectors, &(euclidean_distance(&1, start) ** 2))

    {centers, _, _} =
      Enum.reduce(2..k//1, {[start], distances, state}, fn _, {centers, distances, state} ->
        {draw, state} = :rand.uniform_s(state)
        next = Enum.at(vectors, pick(distances, draw * Enum.sum(distances)))

        distances =
          Enum.zip_with(vectors, distances, &min(euclidean_distance(&1, next) ** 2, &2))

        {[next | centers], distances, state}
      end)

    Enum.reverse(centers)
  end

  defp pick(distances, target) do
    distances
    |> Enum.with_index()
    |> Enum.reduce_while(0.0, fn {d, i}, acc ->
      if d > 0.0 and acc + d >= target, do: {:halt, {:at, i}}, else: {:cont, acc + d}
    end)
    |> case do
      {:at, i} -> i
      _ -> length(distances) - 1
    end
  end

  defp refine_centers(centers, vectors) do
    Enum.reduce_while(1..@kmeans_max_iterations, centers, fn _, centers ->
      indexed = Enum.with_index(centers)

      clusters =
        Enum.group_by(vectors, fn v ->
          indexed |> Enum.min_by(fn {c, _} -> euclidean_distance(v, c) end) |> elem(1)
        end)

      moved =
        Enum.map(indexed, fn {center, i} ->
          case clusters do
            %{^i => members} -> centroid(members)
            _ -> center
          end
        end)

      if moved == centers, do: {:halt, moved}, else: {:cont, moved}
    end)
  end

  # Newton steps for ridge logistic regression on counted outcomes.
  defp fit_logistic(rows, size, ridge) do
    start = List.duplicate(0.0, size)

    Enum.reduce_while(1..@newton_max_iterations, start, fn _, weights ->
      penalty = [1.0e-9 | List.duplicate(ridge, size - 1)]

      gradient0 = Enum.zip_with(penalty, weights, &(-&1 * &2))
      hessian0 = for {p, i} <- Enum.with_index(penalty), do: unit(size, i, p)

      {gradient, hessian} =
        Enum.reduce(rows, {gradient0, hessian0}, fn {x, yes, total}, {g, h} ->
          p = sigmoid(dot(x, weights))
          residual = yes - total * p
          curvature = max(total * p * (1.0 - p), 1.0e-12)

          {axpy(g, x, residual),
           Enum.zip_with(h, x, fn row, xi -> axpy(row, x, curvature * xi) end)}
        end)

      step = solve(hessian, gradient)
      # A bounded step keeps separable data from overshooting.
      scale = min(1.0, 4.0 / max(Enum.max(Enum.map(step, &abs/1)), 1.0e-12))
      updated = axpy(weights, step, scale)

      if Enum.all?(step, &(abs(&1) < 1.0e-8)), do: {:halt, updated}, else: {:cont, updated}
    end)
  end

  # Gaussian elimination with partial pivoting.
  defp solve(matrix, vector) do
    rows = Enum.zip_with(matrix, vector, fn row, b -> row ++ [b] end)
    rows |> eliminate([]) |> back_substitute()
  end

  defp eliminate([], done), do: done

  defp eliminate(rows, done) do
    pivot = Enum.max_by(rows, &abs(hd(&1)))
    [head | tail] = pivot

    rest =
      for [h | t] <- List.delete(rows, pivot), do: axpy(t, tail, -h / head)

    eliminate(rest, [[head | tail] | done])
  end

  # `rows` is the triangle, last unknown first.
  defp back_substitute(rows) do
    Enum.reduce(rows, [], fn [head | tail], solved ->
      {coefficients, [b]} = Enum.split(tail, length(solved))
      [(b - dot(coefficients, solved)) / head | solved]
    end)
  end

  defp axpy([y | ys], [x | xs], a), do: [y + a * x | axpy(ys, xs, a)]
  defp axpy([], _, _a), do: []

  defp dot(a, b), do: dot(a, b, 0.0)
  defp dot([a | as], [b | bs], acc), do: dot(as, bs, acc + a * b)
  defp dot(_, _, acc), do: acc
  defp unit(size, i, value), do: for(j <- 0..(size - 1), do: if(i == j, do: value, else: 0.0))

  @doc "Find the nearest center to an input (for classification / similarity)"
  def nearest_center(%__MODULE__{trained: false}, _input), do: nil

  def nearest_center(%__MODULE__{centers: centers}, input) do
    centers
    |> Enum.with_index()
    |> Enum.min_by(fn {center, _idx} -> euclidean_distance(input, center) end)
    |> then(fn {center, idx} ->
      %{index: idx, center: center, distance: euclidean_distance(input, center)}
    end)
  end

  @doc "Detect novel findings (far from all centers)"
  def detect_novelty(%__MODULE__{trained: false}, _input), do: :untrained

  def detect_novelty(%__MODULE__{} = rbf, input) do
    distances = Enum.map(rbf.centers, fn center -> euclidean_distance(input, center) end)
    min_distance = Enum.min(distances, fn -> 999.0 end)

    # Threshold based on average width
    avg_width = Enum.sum(rbf.widths) / max(length(rbf.widths), 1)
    threshold = avg_width * 3.0

    if min_distance > threshold do
      {:novel, min_distance}
    else
      {:known, min_distance}
    end
  end

  @doc "Extract features from a finding for RBF input"
  def finding_to_vector(finding) do
    [
      severity_score(Map.get(finding, "severity", "medium")),
      Map.get(finding, "confidence", 0.5),
      Map.get(finding, "complexity", 0.5),
      Map.get(finding, "frequency", 0.5),
      Map.get(finding, "fix_rate", 0.5),
      category_score(Map.get(finding, "category", "")),
      # Normalize to ~[0,1]
      Map.get(finding, "age_days", 30) / 365.0,
      # Normalize
      Map.get(finding, "affected_files", 1) / 100.0
    ]
  end

  # --- K-Means Clustering ---

  defp kmeans(data, k) do
    # Initialize centers randomly from data points
    initial_centers = data |> Enum.shuffle() |> Enum.take(k)

    Enum.reduce_while(1..@kmeans_max_iterations, initial_centers, fn _iter, centers ->
      # Assign each point to nearest center
      clusters =
        Enum.group_by(data, fn point ->
          centers
          |> Enum.with_index()
          |> Enum.min_by(fn {center, _} -> euclidean_distance(point, center) end)
          |> elem(1)
        end)

      # Recompute centers
      new_centers =
        Enum.map(0..(k - 1), fn i ->
          cluster = Map.get(clusters, i, [])

          if cluster == [] do
            Enum.at(centers, i)
          else
            centroid(cluster)
          end
        end)

      # Check convergence
      max_shift =
        Enum.zip(centers, new_centers)
        |> Enum.map(fn {old, new} -> euclidean_distance(old, new) end)
        |> Enum.max(fn -> 0.0 end)

      if max_shift < 0.001 do
        {:halt, new_centers}
      else
        {:cont, new_centers}
      end
    end)
  end

  defp centroid(points) do
    n = length(points)
    dim = length(List.first(points, []))

    sums =
      Enum.reduce(points, List.duplicate(0.0, dim), fn point, acc ->
        Enum.zip(acc, point) |> Enum.map(fn {a, p} -> a + p end)
      end)

    Enum.map(sums, fn s -> s / n end)
  end

  defp compute_widths(centers) do
    Enum.map(centers, fn center ->
      # A center without another one says nothing about how wide it reaches, so it
      # reaches no further than itself: everything else is novel.
      others = for other <- centers, other != center, do: euclidean_distance(center, other)
      max(Enum.min(others, fn -> 0.0 end) * @width_scale, 0.01)
    end)
  end

  # --- RBF Kernel ---

  defp gaussian(input, center, width) do
    :math.exp(-squared_distance(input, center, 0.0) / (2.0 * width * width))
  end

  # --- Linear Algebra ---

  defp euclidean_distance(a, b), do: a |> squared_distance(b, 0.0) |> :math.sqrt()

  # Plain recursion: this is the inner loop of the clustering, and a zipped list
  # for each call made training several times slower. Like a zip, it stops at the
  # end of the shorter list.
  defp squared_distance([a | as], [b | bs], acc),
    do: squared_distance(as, bs, acc + (a - b) * (a - b))

  defp squared_distance(_, _, acc), do: acc

  defp solve_least_squares(activations, targets) do
    # Gradient descent for output weights
    size = length(List.first(activations, []))
    weights = List.duplicate(0.0, size)
    lr = 0.01
    epochs = 300

    Enum.reduce(1..epochs, weights, fn _epoch, w ->
      Enum.zip(activations, targets)
      |> Enum.reduce(w, fn {acts, target}, w_acc ->
        pred = Enum.zip(acts, w_acc) |> Enum.reduce(0.0, fn {a, wi}, acc -> acc + a * wi end)
        error = target - pred
        Enum.zip(w_acc, acts) |> Enum.map(fn {wi, ai} -> wi + lr * error * ai end)
      end)
    end)
  end

  defp sigmoid(x), do: 1.0 / (1.0 + :math.exp(-max(min(x, 500), -500)))

  # Match severity strings case-insensitively.
  # The verisim-data registry uses title-case ("Medium", "High") while
  # other callers may use lowercase.
  defp severity_score(sev) when is_binary(sev) do
    case String.downcase(sev) do
      "critical" -> 1.0
      "high" -> 0.8
      "medium" -> 0.5
      "low" -> 0.3
      "info" -> 0.1
      _ -> 0.5
    end
  end

  defp severity_score(_), do: 0.5

  defp category_score(cat) do
    cat = String.downcase(cat)

    cond do
      String.contains?(cat, "security") -> 0.9
      String.contains?(cat, "quality") -> 0.7
      String.contains?(cat, "license") -> 0.5
      String.contains?(cat, "doc") -> 0.3
      String.contains?(cat, "style") -> 0.1
      true -> 0.5
    end
  end
end
