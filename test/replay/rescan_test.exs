# SPDX-License-Identifier: MPL-2.0
# "Gone" needs a scan that looked. The scans here are written by hand.

defmodule Hypatia.Replay.RescanTest do
  use ExUnit.Case, async: true

  alias Hypatia.Replay.Collector

  defp scan(points, status \\ "analyzed") do
    %{
      "weak_points" =>
        for({file, category} <- points, do: %{"file" => file, "category" => category}),
      "coverage" => %{"inputs" => [%{"path" => "/t/a.sh", "status" => status}]}
    }
  end

  defp left(scan), do: Collector.left_in_file(scan, "/t", "./a.sh", "X")

  test "a finding in the file counts, and one in another file or category does not" do
    assert left(scan([{"a.sh", "X"}, {"./a.sh", "X"}, {"b.sh", "X"}])) == 2
    assert left(scan([{"b.sh", "X"}, {"a.sh", "Y"}])) == 0
  end

  test "a file that the scan did not analyse is not clean" do
    for status <- ["parse_error", "unreadable", "unsupported", "excluded"],
        do: assert(left(scan([], status)) == nil)

    assert left(%{"weak_points" => []}) == nil
    # What it did find still counts.
    assert left(scan([{"a.sh", "X"}], "parse_error")) == 1
  end

  test "a finding of the category without a file leaves the question open" do
    assert left(scan([{nil, "X"}])) == nil
    assert left(scan([{nil, "Y"}])) == 0
  end

  test "an open question is no verdict, whatever changed" do
    assert Collector.verdict(nil, true, true, 0) == "unjudged"
    assert Collector.verdict(nil, true, true, 1) == "unjudged"
  end

  test "a scanner that stopped is no scan, also when it left a report" do
    root = Path.join(System.tmp_dir!(), "rescan-#{System.unique_integer([:positive])}")
    File.mkdir_p!(Path.join(root, "tree"))
    on_exit(fn -> File.rm_rf!(root) end)

    for {code, wanted} <- [{0, :ok}, {2, :error}, {124, :error}] do
      scanner = Path.join(root, "scanner-#{code}")
      # The last argument is the path of the report.
      File.write!(
        scanner,
        "#!/bin/sh\nfor o; do :; done\necho '{\"weak_points\":[]}' > \"$o\"\nexit #{code}\n"
      )

      File.chmod!(scanner, 0o755)
      assert {^wanted, _} = Collector.scan(Path.join(root, "tree"), scanner: scanner)
    end
  end
end
