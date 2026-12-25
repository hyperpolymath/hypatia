# SPDX-License-Identifier: MPL-2.0
# The clones have a directory of their own. The work directory also holds a copy of
# the fleet's scripts (`--ported`) and the store, and a repository may be called
# `scripts`: its clone replaced that copy, and every later repository then looked as
# if no script existed for its findings.

defmodule Hypatia.Replay.CollectorTest do
  use ExUnit.Case, async: true

  alias Hypatia.Replay.Collector

  setup do
    work = Path.join(System.tmp_dir!(), "collector-#{System.unique_integer([:positive])}")
    on_exit(fn -> File.rm_rf!(work) end)
    %{work: work}
  end

  for name <- ["scripts", "store"] do
    test "a repository called #{name} leaves the #{name} of the run alone", %{work: work} do
      kept = Path.join([work, unquote(name), "kept"])
      File.mkdir_p!(Path.dirname(kept))
      File.write!(kept, "x")

      # The clone fails, after the collector has prepared the place for it.
      assert {:error, _} =
               Collector.collect(unquote(name),
                 url: Path.join(work, "no-such-repository"),
                 work_dir: work
               )

      assert File.read(kept) == {:ok, "x"}
    end
  end
end
