# SPDX-License-Identifier: MPL-2.0

defmodule Hypatia.CompilerMiscompileGuardTest do
  @moduledoc """
  The destructive-update pass of the Erlang compiler (CVE-2026-133560) turns
  some `acc <> x` accumulators into an unsafe in-place append, and the VM
  segfaults in garbage collection: estate scans and the RSR oracle exited 139.
  Seen on OTP 27.3.4.19 (`PinSites.take_quoted/3`), 28.3 and 28.5.0.8
  (`PinSites.walk/4`). OTP 27.3.4.21, 28.5.0.11 and 29.2.1 turn the pass off
  by default; on older releases each affected module has to turn it off.
  """
  use ExUnit.Case, async: true

  # A segfault cannot be asserted from inside the VM it kills, so the loop runs
  # in a child VM. Without the guard on PinSites this exits 139 on OTP
  # 27.3.4.19. On a release with the pass off by default it cannot fail.
  @tag timeout: 120_000
  test "PinSites.mask/1 does not crash the VM on escaped quoted scalars" do
    script = ~S"""
    Enum.reduce(1..600_000, [], fn i, keep ->
      line = "  - run: \"" <> String.duplicate("a\\\"é", rem(i, 40)) <> "\" # x"
      masked = Hypatia.Rules.PinSites.mask(line)
      if rem(i, 50) == 0, do: [masked | Enum.take(keep, 100)], else: keep
    end)

    IO.write("survived")
    """

    ebin = Application.app_dir(:hypatia, "ebin")

    {output, status} =
      System.cmd(System.find_executable("elixir"), ["-pa", ebin, "-e", script],
        # LC_ALL outranks LANG and LC_CTYPE: with LANG alone a caller's locale
        # wins and the VM's latin1 warning lands in the compared output.
        env: [{"LC_ALL", "C.UTF-8"}],
        stderr_to_stdout: true
      )

    assert {status, output} == {0, "survived"}
  end

  # The guard is per module, so a new accumulator elsewhere would bring the
  # crash back. This reads the compiled code of every module in the app.
  test "no Hypatia module is compiled with an in-place binary append" do
    Mix.ensure_application!(:compiler)

    unsafe =
      for module <- Application.spec(:hypatia, :modules),
          beam = Path.join(Application.app_dir(:hypatia, "ebin"), "#{module}.beam"),
          {:beam_file, _, _, _, _, functions} = :beam_disasm.file(String.to_charlist(beam)),
          {:function, name, arity, _, instructions} <- functions,
          # Binary comprehensions append in place by construction, with the
          # pass on or off (`Hypatia.Receipt.ascii/1`), so they are not it.
          not String.contains?(Atom.to_string(name), "-lbc$"),
          Enum.any?(instructions, &private_append?/1),
          do: "#{inspect(module)}.#{name}/#{arity}"

    assert unsafe == [], "add `@compile :no_ssa_opt_destructive_update` to these modules"
  end

  defp private_append?({:bs_create_bin, _, _, _, _, _, {:list, operands}}),
    do: {:atom, :private_append} in operands

  defp private_append?(_), do: false
end
