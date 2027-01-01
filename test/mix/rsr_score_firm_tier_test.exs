# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Mix.Tasks.Hypatia.RsrScoreFirmTierTest do
  # Mix.shell is process-global, so not async.
  use ExUnit.Case, async: false

  alias Hypatia.RsrAttestation
  alias Hypatia.Rules.RsrCriteria

  @moduletag :tmp_dir

  # Everything bronze..gold is detectable except 7.2.1 (manual, gold);
  # 10.1.2 is manual and rhodium.
  @catalogue """
  [meta]
  version = "2.0.0-test"
  status = "draft"

  [tiers]
  bronze = 50
  silver = 75
  gold = 100
  rhodium = 100

  [[category]]
  id = 1
  key = "docs"
  name = "Docs"
  weight = 10
  criteria = [
    { id = "2.1.1", name = "readme-adoc", desc = "README.adoc", tier = "bronze", gate = "universal", detect = "root_hygiene/readme", template_ref = "README.adoc" },
    { id = "7.2.1", name = "dco", desc = "DCO or CLA", tier = "gold", gate = "universal", detect = "manual", template_ref = ".github/CONTRIBUTING.md" },
    { id = "10.1.2", name = "succession", desc = "Succession plan", tier = "rhodium", gate = "universal", detect = "manual", template_ref = "GOVERNANCE.adoc" },
  ]
  """

  setup %{tmp_dir: tmp} do
    Mix.shell(Mix.Shell.Process)
    on_exit(fn -> Mix.shell(Mix.Shell.IO) end)

    repo = Path.join(tmp, "repo")
    File.mkdir_p!(Path.join(repo, ".github"))
    File.write!(Path.join(repo, "README.adoc"), "= Demo\n")
    File.write!(Path.join(repo, ".github/CONTRIBUTING.md"), "Sign off.\n")
    ssot = Path.join(tmp, "criteria.a2ml")
    File.write!(ssot, @catalogue)
    {:ok, cat} = RsrCriteria.load_text(@catalogue)
    c = Enum.find(cat.criteria, &(&1.id == "7.2.1"))

    deed = Path.join(tmp, "attestations.deed")

    stamp = fn days ->
      DateTime.utc_now()
      |> DateTime.add(days, :day)
      |> DateTime.truncate(:second)
      |> DateTime.to_iso8601()
    end

    File.write!(deed, """
    ;; SPDX-License-Identifier: MPL-2.0
    (praxis-deed :schema-version "1.0.0" :canonical-name "rsr-attestations"
      (attestation :criterion-id "7.2.1" :verdict "pass" :repository "example/demo"
        :reviewer "owner" :criterion-sha256 "#{RsrAttestation.criterion_digest(c)}"
        :evidence-sha256 "#{RsrAttestation.evidence_digest(c, repo)}"
        :reason "Reviewed the contribution policy."
        :issued-at "#{stamp.(-1)}" :expires-at "#{stamp.(30)}"))
    """)

    %{repo: repo, ssot: ssot, deed: deed}
  end

  defp run(args) do
    Mix.Task.rerun("hypatia.rsr_score", args)
    :ok
  catch
    :exit, {:shutdown, 1} -> :failed
  end

  defp output do
    Stream.repeatedly(fn ->
      receive do
        {:mix_shell, _, [line]} -> line
      after
        0 -> nil
      end
    end)
    |> Enum.take_while(& &1)
    |> Enum.join("\n")
  end

  test "an unverified gold criterion blocks --fail-under gold", c do
    assert :failed = run([c.repo, "--ssot", c.ssot, "--fail-under", "gold"])
    assert output() =~ "firm only through silver"
  end

  test "the same criterion does not block --fail-under silver", c do
    assert :ok = run([c.repo, "--ssot", c.ssot, "--fail-under", "silver"])
    assert output() =~ "PASS: tier gold >= silver"
  end

  test "an attestation with its authority makes gold firm; the rhodium gap does not block", c do
    assert :ok =
             run([
               c.repo,
               "--ssot",
               c.ssot,
               "--attestations",
               c.deed,
               "--attestation-repository",
               "example/demo",
               "--attestation-reviewer",
               "owner",
               "--fail-under",
               "gold"
             ])

    out = output()
    assert out =~ "attested (by owner, not detected): 7.2.1=pass"
    assert out =~ "firm-through=gold"
    assert out =~ "PASS: tier gold >= gold"

    assert :failed = run([c.repo, "--ssot", c.ssot, "--fail-under", "rhodium"])
  end

  test "attestations without an authority are reported, never counted", c do
    assert :failed =
             run([c.repo, "--ssot", c.ssot, "--attestations", c.deed, "--fail-under", "gold"])

    assert output() =~ "attestation ignored: 7.2.1:"
  end

  test "half an authority is refused", c do
    assert_raise Mix.Error, fn ->
      run([c.repo, "--ssot", c.ssot, "--attestations", c.deed, "--attestation-reviewer", "owner"])
    end
  end
end
