# SPDX-License-Identifier: MPL-2.0
defmodule Hypatia.StandardsPagesTest do
  use ExUnit.Case, async: true
  alias Hypatia.StandardsPages

  test "requires exact successful HTTPS response bytes for a pass" do
    expected = "Contact: mailto:security@example.org\n"
    assert StandardsPages.compare_record(expected, expected <> "\n200") == :pass
    assert StandardsPages.compare_record(expected, "different\n200") == :fail
    assert StandardsPages.compare_record(expected, "missing\n404") == :fail
    assert StandardsPages.compare_record(expected, expected <> "\n302") == :unverified
    assert StandardsPages.compare_record(expected, "unavailable\n503") == :unverified
    assert StandardsPages.verify(".", nil) == :unverified
  end
end
