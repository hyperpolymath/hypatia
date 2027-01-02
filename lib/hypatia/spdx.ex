# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>

defmodule Hypatia.SPDX do
  @moduledoc """
  SPDX licence and exception identifiers, from a vendored copy of the
  SPDX License List.

  The lists live in `priv/spdx/license-ids.txt` and
  `priv/spdx/exception-ids.txt` and are read at compile time, so the
  escript carries them without needing `priv/` at run time. Refresh them
  with `scripts/refresh-spdx-license-ids.sh <tag>` when SPDX publishes a new
  release; the first line of each file names the version in use. Licence
  and exception identifiers are separate lists: `MIT WITH Apache-2.0` is
  malformed because Apache-2.0 is a licence, not an exception.
  """

  @list_path Path.expand("../../priv/spdx/license-ids.txt", __DIR__)
  @exception_list_path Path.expand("../../priv/spdx/exception-ids.txt", __DIR__)
  @external_resource @list_path
  @external_resource @exception_list_path

  {header, ids} =
    @list_path
    |> File.read!()
    |> String.split("\n", trim: true)
    |> Enum.split_with(&String.starts_with?(&1, "#"))

  if length(ids) < 500 do
    raise "#{@list_path} holds only #{length(ids)} identifiers; regenerate it"
  end

  {_exception_header, exception_ids} =
    @exception_list_path
    |> File.read!()
    |> String.split("\n", trim: true)
    |> Enum.split_with(&String.starts_with?(&1, "#"))

  if length(exception_ids) < 50 do
    raise "#{@exception_list_path} holds only #{length(exception_ids)} " <>
            "identifiers; regenerate it"
  end

  @ids MapSet.new(ids)
  @exception_ids MapSet.new(exception_ids)
  @version_line hd(header)

  @doc """
  Whether `id` is an SPDX licence identifier on the vendored list, or a
  REUSE custom licence (`LicenseRef-` followed by letters, digits, `.` or
  `-`). Matching is exact, as REUSE requires for `LICENSES/` file names.
  Deprecated identifiers count: they still name a licence.
  """
  def licence_id?(id) when is_binary(id) do
    MapSet.member?(@ids, id) or Regex.match?(~r/\ALicenseRef-[A-Za-z0-9.\-]+\z/, id)
  end

  @doc """
  Whether `id` is an SPDX exception identifier on the vendored list —
  the only identifiers allowed after `WITH` in a licence expression.
  Matching is exact. Deprecated identifiers count: they still name an
  exception.
  """
  def exception_id?(id) when is_binary(id) do
    MapSet.member?(@exception_ids, id)
  end

  @doc "The header line naming the SPDX License List version in use."
  def list_version, do: @version_line
end
