# SPDX-License-Identifier: MPL-2.0
# A recipe is dispatched only for findings that its script can do something about
# (NS-06). The recipes here are the shipped ones.

defmodule Hypatia.FixScopeTest do
  use ExUnit.Case, async: false

  alias Hypatia.{DispatchManifest, RecipeMatcher}
  alias Hypatia.Replay.Collector

  @shipped Path.expand("../data/verisim/recipes", __DIR__)

  setup do
    original = Application.fetch_env!(:hypatia, :verisimdb_data_path)
    store = Path.join(System.tmp_dir!(), "fix-scope-#{System.unique_integer([:positive])}")
    File.mkdir_p!(Path.join(store, "patterns"))
    File.cp_r!(@shipped, Path.join(store, "recipes"))
    Application.put_env(:hypatia, :verisimdb_data_path, store)

    on_exit(fn ->
      Application.put_env(:hypatia, :verisimdb_data_path, original)
      File.rm_rf!(store)
    end)
  end

  defp decide(category, description, language \\ "unknown") do
    finding = %{"category" => category, "description" => description, "severity" => "Medium"}
    action = Collector.routed_action(finding, "r", ".", language)
    {:ok, [step]} = DispatchManifest.compile([action])
    {step["strategy"], step["recipe_id"]}
  end

  defp tmp(file, note \\ ""), do: "Hardcoded /tmp/ path without mktemp in #{file}#{note}"
  @embedded " (embedded Shell input at configuration field document[0]/jobs/x/steps/1/run)"

  test "a temporary path goes to the script that can edit the file" do
    assert decide("PathTraversal", tmp("scripts/a.sh")) ==
             {"review", "recipe-fix-proven-substitute"}

    assert decide("PathTraversal", tmp(".github/workflows/ci.yml", @embedded)) ==
             {"review", "recipe-fix-workflow-tmp"}
  end

  test "a temporary path that no script can edit goes to a person" do
    for {file, note} <- [
          {"Justfile", @embedded},
          {".gitlab-ci.yml", @embedded},
          {"Containerfile", ""},
          {"scripts/a.sh", @embedded}
        ] do
      assert decide("PathTraversal", tmp(file, note)) == {"report_only", nil}, file
    end
  end

  test "a category whose scripts removed nothing goes to a person" do
    for {category, description} <- [
          {"PanicPath", "3 panic sites and 4 unwrap/expect calls in src/a.rs"},
          {"CommandInjection", "25 potentially unquoted variable expansions in a.sh"},
          {"CommandInjection", "System command execution in lib/a.jl"},
          {"UnsafeFFI", "3 FFI/external bindings in src/a.idr"},
          {"AtomExhaustion", "2 String.to_atom calls in lib/a.ex (use String.to_existing_atom)"},
          {"UnsafeDeserialization", "JSON.parseExn in src/a.res"}
        ],
        language <- ["unknown", "rust", "elixir", "rescript"] do
      assert {"report_only", _} = decide(category, description, language),
             "#{category} #{language}"
    end
  end

  test "secrets and Deno permissions go only to files where a fix has held" do
    assert {"review", "recipe-fix-hardcoded-secrets"} =
             decide("HardcodedSecret", "Possible hardcoded secret in config/dev.exs")

    assert {"report_only", _} = decide("HardcodedSecret", "Possible hardcoded secret in src/a.rs")

    deno = "Deno -A (all permissions) in "
    assert {"review", _} = decide("ExcessivePermissions", deno <> "run.sh", "shell")

    assert {"review", _} =
             decide("ExcessivePermissions", deno <> "Justfile" <> @embedded, "shell")

    assert {"report_only", _} =
             decide("ExcessivePermissions", deno <> "a.yml" <> @embedded, "shell")
  end

  test "a recipe without a scope matches as before, and an unnamed file is outside a scope" do
    pattern = %{"description" => "Something odd"}
    assert RecipeMatcher.in_fix_scope?(%{"id" => "x"}, pattern)
    refute RecipeMatcher.in_fix_scope?(%{"fix_scope" => %{"files" => "."}}, pattern)
    refute RecipeMatcher.in_fix_scope?(%{"fix_scope" => %{"hold" => "why"}}, pattern)
  end

  test "every scope is one of the two forms, and a hold gives its measurement" do
    recipes =
      for path <- Path.wildcard(Path.join(@shipped, "recipe-*.json")),
          %{"fix_scope" => scope} = recipe <- [path |> File.read!() |> Jason.decode!()],
          do: {recipe["id"], scope}

    assert length(recipes) >= 12

    for {id, scope} <- recipes do
      case scope do
        %{"hold" => reason} -> assert reason =~ ~r/removed/, id
        %{"files" => files} -> assert {:ok, _} = Regex.compile(files), id
      end
    end
  end
end
