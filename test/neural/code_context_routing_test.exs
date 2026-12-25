# SPDX-License-Identifier: MPL-2.0
# PatternAnalyzer reads the file that a finding names, inside the scanned tree
# and nowhere else. No coordinator runs here, so each action is only annotated.

defmodule Hypatia.Neural.CodeContextRoutingTest do
  use ExUnit.Case, async: true

  alias Hypatia.PatternAnalyzer

  setup do
    root = Path.join(System.tmp_dir!(), "code-context-#{System.unique_integer([:positive])}")
    tree = Path.join(root, "tree")
    File.mkdir_p!(tree)
    File.write!(Path.join(tree, "a.sh"), "x=/tmp/name\n")
    File.write!(Path.join(root, "outside.sh"), "x=/tmp/name\n")
    File.ln_s!(Path.join(root, "outside.sh"), Path.join(tree, "link.sh"))
    on_exit(fn -> File.rm_rf!(root) end)
    %{tree: tree}
  end

  defp context(tree, file, extra \\ %{}) do
    pattern =
      Map.merge(
        %{
          "id" => "PA016-x",
          "routed_repo" => "r",
          "repo_paths" => %{"r" => tree},
          "description" => "Hardcoded /tmp/ path without mktemp in #{file}"
        },
        extra
      )

    [{:control, annotated}] =
      PatternAnalyzer.enhance_with_neural([{:control, pattern}], :no_such_coordinator)

    annotated
  end

  test "the file in the scanned tree gives the context", %{tree: tree} do
    assert %{"after_letter" => 1.0} = context(tree, "a.sh")["code_context"]
  end

  test "a name that leaves the tree is not read", %{tree: tree} do
    for file <- ["../outside.sh", Path.join(Path.dirname(tree), "outside.sh"), "link.sh"],
        do: assert(context(tree, file)["code_context"] == nil)
  end

  test "no tree or no file is no context, and a context that is there is kept", %{tree: tree} do
    assert context(tree, "gone.sh")["code_context"] == nil
    assert context(".", "a.sh")["code_context"] == nil
    assert context(nil, "a.sh")["code_context"] == nil

    assert context(tree, "a.sh", %{"code_context" => %{"places" => 1.0}})["code_context"] == %{
             "places" => 1.0
           }
  end

  test "without a coordinator the record says so", %{tree: tree} do
    assert %{"cause" => "coordinator_unavailable", "from" => "report_only", "to" => "report_only"} =
             context(tree, "a.sh")["neural_decision"]
  end
end
