# SPDX-License-Identifier: MPL-2.0
# One action may stand for several files. The neural step reads each of them.

defmodule Hypatia.Neural.PerFileDecisionTest do
  use ExUnit.Case, async: true

  alias Hypatia.PatternAnalyzer

  # Holds as novel any finding in `held.sh`, and passes every other one.
  defmodule Stub do
    use GenServer

    def init(arg), do: {:ok, arg}

    def handle_call({:recommend, pattern}, _from, state) do
      held = String.ends_with?(pattern["description"], "held.sh")
      {:reply, %{is_novel: held, strategy: :review}, state}
    end

    def handle_call(request, _from, state) do
      pattern = request |> Tuple.to_list() |> Enum.find(&is_map/1)
      held = String.ends_with?(pattern["description"], "held.sh")
      {:reply, %{is_novel: held, strategy: :review}, state}
    end
  end

  setup do
    {:ok, server} = GenServer.start_link(Stub, nil)
    %{server: server}
  end

  defp action(files) do
    all = for file <- files, do: "Hardcoded /tmp/ path without mktemp in #{file}"

    {:eliminate, %{"id" => "recipe-x", "confidence" => 0.9},
     %{"id" => "PA016-x", "description" => Enum.at(all, 0), "finding_descriptions" => all}}
  end

  test "one file that is held holds the action, in either order", %{server: server} do
    for files <- [["a.sh", "held.sh"], ["held.sh", "a.sh"]] do
      assert [{:control, pattern}] = PatternAnalyzer.enhance_with_neural([action(files)], server)
      assert pattern["description"] =~ "held.sh"
      refute Map.has_key?(pattern, "finding_descriptions")
    end
  end

  test "control: with no held file the action stands", %{server: server} do
    assert [{:eliminate, _, pattern}] =
             PatternAnalyzer.enhance_with_neural([action(["a.sh", "b.sh"])], server)

    refute Map.has_key?(pattern, "finding_descriptions")
  end
end
