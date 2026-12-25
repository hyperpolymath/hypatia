# SPDX-License-Identifier: MPL-2.0
defmodule Hypatia.Rules.RogueBannedFileTest do
  use ExUnit.Case, async: true
  alias Hypatia.Rules.RogueBannedFile, as: R

  test "single rogue python" do
    assert {:rogue_single, "tools/check.py"} = R.classify(["lib/a.ex", "tools/check.py"])
    assert :port_or_delete_single_file_no_exemption = R.remediation({:rogue_single, "x.py"})
  end

  test "host-required single is not deleted, exemption is owner decision" do
    assert {:host_required, "plugin.py"} = R.classify(["plugin.py"], ["plugin.py"])
    assert :named_exemption_jonathan_decision_only = R.remediation({:host_required, "plugin.py"})
  end

  test "population and none" do
    assert {:population, _} = R.classify(["a.py", "b.py"])
    assert :none = R.classify(["a.ex", "b.rs"])
  end
end
