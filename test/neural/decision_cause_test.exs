# SPDX-License-Identifier: MPL-2.0
# The cause in a decision record names what lowered the tier. The replies here are
# written by hand: they test the record, and say nothing about a network.

defmodule Hypatia.Neural.DecisionCauseTest do
  use ExUnit.Case, async: true

  alias Hypatia.PatternAnalyzer

  defmodule Reply do
    use GenServer
    def init(reply), do: {:ok, reply}
    def handle_call({:dispatch_rec, _, _}, _, reply), do: {:reply, reply, reply}
  end

  defp decision(confidence, reply) do
    base = %{
      strategy: :review,
      is_novel: false,
      confidence: 0.9,
      confidence_readiness: %{confidence_source: :fix_outcome},
      advisory_clamped: false,
      annealing_clamped: false
    }

    {:ok, server} = GenServer.start_link(Reply, Map.merge(base, reply))

    action =
      {:eliminate, %{"id" => "recipe-x", "confidence" => confidence, "auto_fixable" => true},
       %{"id" => "PA016-x", "match_kind" => "exact", "description" => "x in a.sh"}}

    [{_, _, pattern}] = PatternAnalyzer.enhance_with_neural([action], server)
    Map.take(pattern["neural_decision"], ["from", "to", "cause"])
  end

  test "a probability in the review tier that lowers an automatic fix is a cause" do
    assert decision(0.99, %{raw_strategy: :review}) ==
             %{"from" => "auto_execute", "to" => "review", "cause" => "fix_outcome_probability"}
  end

  test "the review ceiling is not the network" do
    assert decision(0.99, %{raw_strategy: :auto_execute, confidence: 0.97, advisory_clamped: true}) ==
             %{"from" => "auto_execute", "to" => "review", "cause" => "review_ceiling"}
  end

  test "a finding that was in the review tier already has no cause" do
    for reply <- [
          %{raw_strategy: :review},
          %{raw_strategy: :auto_execute, confidence: 0.97, advisory_clamped: true}
        ] do
      assert decision(0.9, reply) == %{"from" => "review", "to" => "review", "cause" => "none"}
    end
  end
end
