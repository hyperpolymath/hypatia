# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.Replay.Store do
  @moduledoc "A throwaway data store with the shipped recipes and the neural processes on it."

  alias Hypatia.Neural.{
    Blackboard,
    Coordinator,
    GraphNeuralNetwork,
    SequenceModel,
    VariationalAutoencoder
  }

  @doc "Run `fun` with the path of the store, and remove the store."
  def with_store(name, fun) do
    # `unique_integer` repeats between VMs, so two runs could share a store. `mkdir!`
    # stops when the directory is there already.
    store = Path.join(System.tmp_dir!(), "hypatia-#{name}-#{System.pid()}")
    File.mkdir!(store)

    try do
      File.cp_r!(Hypatia.Paths.recipes(), Path.join(store, "recipes"))
      Application.put_env(:hypatia, :verisimdb_data_path, store)

      for process <- [Blackboard, GraphNeuralNetwork, VariationalAutoencoder, SequenceModel],
          do: {:ok, _} = process.start_link([])

      {:ok, _} = Coordinator.start_link([])
      fun.(store)
    after
      File.rm_rf!(store)
    end
  end
end
