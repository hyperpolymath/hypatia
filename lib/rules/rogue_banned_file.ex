# SPDX-License-Identifier: MPL-2.0
defmodule Hypatia.Rules.RogueBannedFile do
  @moduledoc """
  Rogue banned-language single-file rule (18/12/2026).

  Evidence: Hypatia governance reds were both caused by exactly one
  banned Python checker; porting it (PR #1313) cleared the language
  policy red. The Validate Baseline red remained: this module's own
  syntax error broke the scanner build, so the scan never ran.
  Estate survey: remaining single .py files are host-required
  (Sublime/Nautilus/Ansible plugins) and must NOT be deleted.

  Classification only -- this module never weakens the ban, never
  grants an exemption, and never deletes anything:
    * :none -- no banned-language files
    * :rogue_single -- exactly one, not host-required: port or delete
      that one file; do not add a baseline/ignore exemption
    * :host_required -- exactly one, host requires the language:
      named exemption is Jonathan's decision only; until then red stands
    * :population -- more than one: intentional bindings/fixtures or a
      real migration; not the rogue class, handle as population
  """
  @banned_exts [".py", ".go", ".ts", ".tsx", ".res"]
  @banned_names ["Makefile", "package-lock.json"]

  def banned?(path) do
    String.ends_with?(path, @banned_exts) or Path.basename(path) in @banned_names
  end

  def classify(paths, host_required \\ []) do
    banned = Enum.filter(paths, &banned?/1)

    case banned do
      [] -> :none
      [one] -> if one in host_required, do: {:host_required, one}, else: {:rogue_single, one}
      many -> {:population, many}
    end
  end

  def remediation({:rogue_single, _}), do: :port_or_delete_single_file_no_exemption
  def remediation({:host_required, _}), do: :named_exemption_jonathan_decision_only
  def remediation({:population, _}), do: :population_migration_not_rogue
  def remediation(:none), do: :none
end
