# SPDX-License-Identifier: MPL-2.0
defmodule Hypatia.RsrManualAssessmentTest do
  use ExUnit.Case, async: true
  alias Hypatia.RsrManualAssessment, as: Assessment

  setup do
    {public, private} = :crypto.generate_key(:eddsa, :ed25519)

    expected = %{
      "repository" => "example/demo",
      "source-commit" => String.duplicate("a", 40),
      "criteria-sha256" => String.duplicate("b", 64),
      "policy-sha256" => String.duplicate("c", 64),
      "evidence-sha256" => String.duplicate("d", 64),
      "reviewer" => "example-reviewer"
    }

    fields =
      Map.merge(expected, %{
        "criterion-id" => "7.1.1",
        "verdict" => "pass",
        "reason" => "Reviewed the identified licence evidence.",
        "issued-at" => "2026-01-01T00:00:00Z",
        "expires-at" => "2026-02-01T00:00:00Z"
      })

    text = Enum.map_join(fields, "\n", fn {k, v} -> ~s(:#{k} "#{v}") end)

    receipt = """
    ;; SPDX-License-Identifier: MPL-2.0
    (praxis-deed :schema-version "1.0.0" :canonical-name "rsr-manual-assessment"
      (assessment
      #{text}))
    """

    %{public: public, private: private, expected: expected, receipt: receipt}
  end

  defp sign(text, key),
    do:
      :crypto.sign(:eddsa, :none, "hyperpolymath:rsr-manual-assessment:v1\0" <> text, [
        key,
        :ed25519
      ])

  defp verify(c, text, now \\ ~U[2026-01-15 00:00:00Z]),
    do: Assessment.verify(text, sign(text, c.private), c.public, c.expected, now)

  test "distinguishes both signed verdicts", c do
    assert {:ok, "pass"} = verify(c, c.receipt)
    assert {:ok, "fail"} = verify(c, String.replace(c.receipt, ~s("pass"), ~s("fail")))
  end

  test "requires the original bytes, domain and authorized key", c do
    sig = sign(c.receipt, c.private)
    {other, _} = :crypto.generate_key(:eddsa, :ed25519)
    raw = :crypto.sign(:eddsa, :none, c.receipt, [c.private, :ed25519])

    for {bytes, signature, key} <- [
          {c.receipt <> "\n", sig, c.public},
          {c.receipt, sig, other},
          {c.receipt, raw, c.public},
          {c.receipt, <<0>>, c.public},
          {c.receipt, sig, <<0>>}
        ] do
      assert {:error, _} =
               Assessment.verify(bytes, signature, key, c.expected, ~U[2026-01-15 00:00:00Z])
    end
  end

  test "requires every independently supplied binding", c do
    for key <- Map.keys(c.expected) do
      assert {:error, _} = verify(%{c | expected: Map.put(c.expected, key, "other")}, c.receipt)
    end
  end

  test "checks the start inclusively and expiry exclusively", c do
    assert {:ok, "pass"} = verify(c, c.receipt, ~U[2026-01-01 00:00:00Z])

    for time <- [~U[2025-12-31 23:59:59Z], ~U[2026-02-01 00:00:00Z]] do
      assert {:error, _} = verify(c, c.receipt, time)
    end

    assert {:error, _} = verify(c, String.replace(c.receipt, "2026-02-01", "2025-02-01"))
  end

  test "rejects ambiguous or unsupported signed statements", c do
    for {original, replacement} <- [
          {":verdict", ~s(:verdict "pass" :verdict)},
          {":reason", ":unknown"},
          {"7.1.1", "7.1.2"},
          {~s("pass"), ~s("pending")},
          {"1.0.0", "2.0.0"},
          {"Reviewed the identified licence evidence.", " "},
          {"T00:00:00Z", "T00:00:00+00:00"},
          {"(assessment", "(assessment (extra)"}
        ] do
      assert {:error, _} = verify(c, String.replace(c.receipt, original, replacement))
    end

    assert {:error, _} = verify(c, String.duplicate(" ", Assessment.max_size() + 1))
  end
end
