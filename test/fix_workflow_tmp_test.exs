# SPDX-License-Identifier: MPL-2.0
# scripts/fix-scripts/fix-workflow-tmp.sh. The fixture is a real workflow of the
# estate (hyperpolymath/iseriser, a training repository of E5) with a real finding.

defmodule Hypatia.FixWorkflowTmpTest do
  use ExUnit.Case, async: true

  @script Path.expand("../scripts/fix-scripts/fix-workflow-tmp.sh", __DIR__)
  @fixture Path.expand("fixtures/fix_workflow_tmp/abi-ffi-gate.yml", __DIR__)
  @scanner System.find_executable("panic-attack")
  # The name of the shared directory, in parts, so that this file has no finding.
  @shared "/t" <> "mp"

  setup do
    repo = Path.join(System.tmp_dir!(), "workflow-tmp-#{System.unique_integer([:positive])}")
    File.mkdir_p!(Path.join(repo, ".github/workflows"))
    on_exit(fn -> File.rm_rf!(repo) end)
    %{repo: repo}
  end

  defp write(repo, files) do
    for {name, text} <- files do
      File.mkdir_p!(Path.dirname(Path.join(repo, name)))
      File.write!(Path.join(repo, name), text)
    end

    {_, 0} = System.cmd("git", ["-C", repo, "init", "-q"])
    {_, 0} = System.cmd("git", ["-C", repo, "add", "-A"])
  end

  defp fix(repo) do
    {out, 0} = System.cmd("bash", [@script, repo], stderr_to_stdout: true)
    out
  end

  defp workflow(steps, job \\ "") do
    """
    on: push
    jobs:
      a:
        runs-on: ubuntu-latest
    #{job}    steps:
    #{steps}
    """
  end

  defp left_alone(repo, text, reason, others \\ %{}) do
    write(repo, Map.put(others, ".github/workflows/a.yml", text))
    assert fix(repo) =~ reason
    assert File.read!(Path.join(repo, ".github/workflows/a.yml")) == text
  end

  test "the real workflow: every use moves together, and nothing else changes", %{repo: repo} do
    original = File.read!(@fixture)
    other = "#!/bin/sh\necho ok\n"
    write(repo, %{".github/workflows/abi-ffi-gate.yml" => original, "run.sh" => other})
    assert fix(repo) =~ "1 workflow(s) fixed, 0 left"

    fixed = File.read!(Path.join(repo, ".github/workflows/abi-ffi-gate.yml"))
    refute fixed =~ @shared
    # The bare directory of `tar -C` too: leaving it would take the job apart.
    assert fixed =~ "zig.tar.xz -C ${{ runner.temp }}\n"
    assert String.replace(fixed, "${{ runner.temp }}", @shared) == original
    assert File.read!(Path.join(repo, "run.sh")) == other

    # A second run finds nothing to do.
    assert fix(repo) =~ "0 workflow(s) fixed, 0 left"
  end

  @tag skip: is_nil(@scanner) && "panic-attack is not installed: the rescan was NOT run"
  test "the finding of the real workflow is gone after a rescan", %{repo: repo} do
    write(repo, %{".github/workflows/abi-ffi-gate.yml" => File.read!(@fixture)})

    findings = fn ->
      out = repo <> ".json"

      System.cmd(@scanner, ["assail", repo, "--output-format", "json", "--quiet", "--output", out])

      points = out |> File.read!() |> Jason.decode!() |> Map.fetch!("weak_points")
      File.rm!(out)
      points |> Enum.map(& &1["category"]) |> Enum.sort()
    end

    before = findings.()
    assert "PathTraversal" in before
    fix(repo)
    assert findings.() == List.delete(before, "PathTraversal")
  end

  test "it is right in quotes, in `with:` and next to a comment", %{repo: repo} do
    text =
      workflow("""
            # see #{@shared}/note
            - run: echo 'x' > '#{@shared}/a b' && cd #{@shared}
            - uses: x/y@v1
              with:
                path: #{@shared}/a
      """)

    write(repo, %{".github/workflows/a.yml" => text})
    assert fix(repo) =~ "FIXED"
    fixed = File.read!(Path.join(repo, ".github/workflows/a.yml"))
    assert fixed =~ "> '${{ runner.temp }}/a b' && cd ${{ runner.temp }}\n"
    assert fixed =~ "path: ${{ runner.temp }}/a\n"
    assert fixed =~ "# see #{@shared}/note"
  end

  test "a line of a script that starts with `#` moves with the others", %{repo: repo} do
    text =
      workflow("""
            - run: |
                cat > probe.c <<'EOF'
                #define DATA "#{@shared}/data"
                EOF
                echo x > #{@shared}/data
            # see #{@shared}/note
            - name: b
              run: |
                # reads #{@shared}/data
                cat #{@shared}/data
              # see #{@shared}/note
      """)

    write(repo, %{".github/workflows/a.yml" => text})
    assert fix(repo) =~ "FIXED"
    fixed = File.read!(Path.join(repo, ".github/workflows/a.yml"))
    assert fixed =~ ~S(#define DATA "${{ runner.temp }}/data")
    assert fixed =~ "# reads ${{ runner.temp }}/data"
    assert length(String.split(fixed, "# see #{@shared}/note")) == 3
    assert length(String.split(fixed, @shared)) == 3
  end

  test "a name that cannot be read here is no conflict without another user of the directory",
       %{repo: repo} do
    text = workflow("      - run: echo x > #{@shared}/$NAME && cd #{@shared}")
    write(repo, %{".github/workflows/a.yml" => text, "README.md" => "uses #{@shared}/x\n"})
    assert fix(repo) =~ "FIXED"
  end

  test "a use next to an expression moves", %{repo: repo} do
    text = workflow("      - run: cat ${{ x }} #{@shared}/a ${{ y }}")
    write(repo, %{".github/workflows/a.yml" => text})
    assert fix(repo) =~ "FIXED"
    fixed = File.read!(Path.join(repo, ".github/workflows/a.yml"))
    assert fixed =~ "cat ${{ x }} ${{ runner.temp }}/a ${{ y }}"
  end

  describe "a workflow is left alone when" do
    test "a use is outside the steps", %{repo: repo} do
      left_alone(
        repo,
        workflow("      - run: cat #{@shared}/a", "    env:\n      OUT: #{@shared}/a\n"),
        "outside steps"
      )
    end

    test "a use after the steps of a job", %{repo: repo} do
      text = workflow("      - run: cat #{@shared}/a") <> "    env:\n      OUT: #{@shared}/a\n"
      left_alone(repo, text, "outside steps")
    end

    test "a container is involved", %{repo: repo} do
      left_alone(repo, workflow("      - run: docker run -v #{@shared}/a:/b x"), "container")
    end

    test "the job runs in a container", %{repo: repo} do
      text = workflow("      - run: cat #{@shared}/a", "    container: x\n")
      left_alone(repo, text, "container")
    end

    test "a step is a docker action", %{repo: repo} do
      for prefix <- ["- uses: docker://alpine:3", "- uses: 'docker://alpine:3'"] do
        steps = "      #{prefix}\n        with:\n          args: -c \"cat #{@shared}/a\"\n"
        left_alone(repo, workflow(steps), "a step in a container")
      end

      named =
        "      - name: x\n        uses: docker://a\n        with:\n          args: #{@shared}/a\n"

      left_alone(repo, workflow(named), "a step in a container")
    end

    test "a use is inside an expression", %{repo: repo} do
      for step <- [
            "- run: cat ${{ '#{@shared}/a' }}",
            "- run: cat ${{ x }} ${{ format('#{@shared}/a') }}",
            "- run: |\n          cat ${{ format(\n            '#{@shared}/a') }}",
            "- if: hashFiles('#{@shared}/a') != ''\n        run: x"
          ] do
        left_alone(repo, workflow("      " <> step), "inside an expression")
      end
    end

    test "a use is part of a longer path or a pattern", %{repo: repo} do
      left_alone(repo, workflow("      - run: ls /var#{@shared}/a"), "longer path")
    end

    test "a name cannot be read here and a helper uses the directory", %{repo: repo} do
      for use <- ["#{@shared}/$NAME", "#{@shared}/${{ x }}", "#{@shared}/", "#{@shared}"] do
        text = workflow("      - run: ls #{use} #{@shared}/b\n      - run: ./run.sh")
        left_alone(repo, text, "another file", %{"run.sh" => "cat #{@shared}/artifact\n"})
      end
    end

    test "a file that is not a workflow uses the same name", %{repo: repo} do
      others = %{"run.sh" => "cat #{@shared}/shared.log\n"}

      left_alone(
        repo,
        workflow("      - run: ./run.sh > #{@shared}/shared.log"),
        "another file",
        others
      )
    end
  end
end
