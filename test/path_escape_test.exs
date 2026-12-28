# SPDX-License-Identifier: MPL-2.0

defmodule Hypatia.PathEscapeTest do
  # Mirror of src/Hypatia/ABI/PathEscape.idr over the code itself.
  use ExUnit.Case, async: true

  alias Hypatia.{FileNames, PathEscape, SARIF}

  # Every character that matters to either escape, and one bad byte.
  @alphabet ["\\", "x", "E", "9", "%", "2", "5", "#", "é", <<0xE9>>]

  defp names(0), do: [""]
  defp names(n), do: for(c <- @alphabet, rest <- names(n - 1), do: c <> rest)

  defp all_names, do: Enum.flat_map(0..5, &names/1)

  for function <- [:path, :uri] do
    test "#{function}/1 is valid UTF-8 and injective on every short name" do
      names = all_names()
      encoded = Enum.map(names, &apply(PathEscape, unquote(function), [&1]))

      assert Enum.all?(encoded, &String.valid?/1)
      assert length(Enum.uniq(encoded)) == length(names)
    end
  end

  test "ordinary names are unchanged" do
    for name <- ["src/a.py", "a b/é—.ex", "C:\\dir\\a.py", "100%.md", "\\xe9"] do
      assert PathEscape.path(name) == name
      assert PathEscape.uri(name) == name
    end
  end

  test "bad bytes, and names that spell an escape, are escaped" do
    assert PathEscape.path(<<"bad", 0xE9, ".py">>) == "bad\\xE9.py"
    assert PathEscape.path("bad\\xE9.py") == "bad\\\\xE9.py"
    assert PathEscape.uri(<<"bad", 0xE9, ".py">>) == "bad%E9.py"
    assert PathEscape.uri("bad%E9.py") == "bad%25E9.py"
    assert PathEscape.uri(<<"a\\", 0xE9>>) == "a%5C%E9"
  end

  test "an encoded URI keeps the whole name in its path" do
    for name <- [<<"src/a#", 0xE9, ".py">>, <<"a?b", 0xE9>>, <<"c:d ", 0xE9>>, "x#%41.py"] do
      assert %URI{scheme: nil, query: nil, fragment: nil, path: path} =
               URI.parse(PathEscape.uri(name))

      assert URI.decode(path) == name
    end
  end

  test "a finding is marked only when its file was escaped" do
    bad = <<"b", 0xE9>>

    assert PathEscape.finding(%{file: bad, evidence: [%{span: %{file: bad}}]}) == %{
             file: "b\\xE9",
             file_escaped: true,
             evidence: [%{span: %{file: "b\\xE9"}}]
           }

    assert PathEscape.finding(%{file: "a", line: 1}) == %{file: "a", line: 1}
  end

  test "SARIF renders a finding on a bad name" do
    finding = %{
      rule_module: "m",
      type: "t",
      severity: "high",
      file: <<"b", 0xE9>>,
      reason: <<0xE9>>
    }

    assert %{"runs" => [%{"results" => [result]}]} = Jason.decode!(SARIF.render([finding]))

    assert [%{"physicalLocation" => %{"artifactLocation" => %{"uri" => "b%E9"}}}] =
             result["locations"]

    assert result["message"]["text"] == "\\xE9"
  end

  @tag :tmp_dir
  test "FileNames lists a name File.ls drops", %{tmp_dir: dir} do
    name = <<"w", 0xE9, ".yml">>
    File.write!(Path.join(dir, name), "")

    assert {:ok, [^name]} = FileNames.ls(dir)
    assert FileNames.with_suffix(dir, [".yml"]) == [Path.join(dir, name)]
  end
end
