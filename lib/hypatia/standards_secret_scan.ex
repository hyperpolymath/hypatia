# SPDX-License-Identifier: MPL-2.0
defmodule Hypatia.StandardsSecretScan do
  @moduledoc "GitHub Actions evidence for the standards full-history secret scan."
  @repo "metadatastician/standards"
  @api "https://api.github.com/repos/" <> @repo <> "/actions"
  @workflow ".github/workflows/secret-scanner.yml"
  # The reviewed revisions of the two workflow files. An unreviewed one supplies no
  # evidence, so a change to either file in standards needs its digest added here
  # after someone has read the change and found the same scans still gate.
  @policy %{
    @workflow => ["2e0567aa3b09032c5b7053fb8c9b26a74a8d78efe8a025858720bedc60fb394b"],
    ".github/workflows/secret-scanner-reusable.yml" => [
      "78313b53ff2958390264b356aef62368fbb4c737c8c96fe1b9c598423dcc093f",
      # standards 0d8cfdb9 (#1887): adds one step that checks the staged baseline.
      "eac4b7aa97c081306d8e10d58f63b95469109ae4287cd564d030894e9478939e"
    ]
  }
  @jobs %{
    "scan / rust-secrets" => ["Check for hardcoded secrets in Rust"],
    "scan / shell-secrets" => ["Check for hardcoded secrets in shell scripts"],
    "scan / gitleaks" => [
      "History scope",
      "Gitleaks secret scan (gating)",
      "Gitleaks secret scan — git history (gating)",
      "Gitleaks secret scan — AsciiDoc mirror (gating)"
    ]
  }

  def verify(repo, revision) do
    with true <- Hypatia.ScorecardIngestor.assessed_revision?(repo, @repo, revision),
         true <-
           Enum.all?(@policy, fn {path, digests} ->
             case System.cmd("git", ["show", revision <> ":" <> path],
                    cd: repo,
                    stderr_to_stdout: true
                  ) do
               {bytes, 0} -> Base.encode16(:crypto.hash(:sha256, bytes), case: :lower) in digests
               _ -> false
             end
           end),
         {:ok, %{"workflow_runs" => [run]}} <-
           get(
             "/workflows/secret-scanner.yml/runs?event=push&branch=main&per_page=1&head_sha=" <>
               revision
           ),
         {:ok, id, attempt} <- identify(run, revision),
         {:ok, payload} <- get("/runs/#{id}/attempts/#{attempt}/jobs?per_page=100") do
      verdict(run, payload, revision)
    else
      _ -> :unverified
    end
  rescue
    ErlangError -> :unverified
  end

  defp get(path) do
    case System.cmd("curl", [
           "--disable",
           "--fail",
           "--silent",
           "--proto",
           "=https",
           "--max-time",
           "20",
           "--max-filesize",
           "1048576",
           @api <> path
         ]) do
      {body, 0} -> Jason.decode(body)
      _ -> :unavailable
    end
  end

  defp identify(
         %{
           "id" => id,
           "run_attempt" => attempt,
           "event" => "push",
           "path" => @workflow,
           "head_branch" => "main",
           "head_sha" => sha,
           "repository" => %{"full_name" => @repo},
           "head_repository" => %{"full_name" => @repo},
           "status" => "completed"
         },
         sha
       )
       when is_integer(id) and id > 0 and is_integer(attempt) and attempt > 0,
       do: {:ok, id, attempt}

  defp identify(_, _), do: :unavailable

  @doc false
  def verdict(run, %{"total_count" => count, "jobs" => jobs}, revision) when is_list(jobs) do
    with {:ok, id, attempt} <- identify(run, revision),
         true <- count == length(jobs) and count == map_size(@jobs),
         true <-
           Enum.all?(jobs, fn job ->
             is_map(job) and is_list(job["steps"]) and Enum.all?(job["steps"], &is_map/1)
           end),
         true <- Enum.sort(Enum.map(jobs, & &1["name"])) == Enum.sort(Map.keys(@jobs)),
         true <-
           Enum.all?(
             jobs,
             &match?(
               %{
                 "run_id" => ^id,
                 "run_attempt" => ^attempt,
                 "head_sha" => ^revision,
                 "status" => "completed"
               },
               &1
             )
           ) do
      results =
        Enum.flat_map(jobs, fn job ->
          Enum.map(Map.fetch!(@jobs, job["name"]), fn name ->
            case Enum.filter(job["steps"] || [], &(&1["name"] == name)) do
              [%{"status" => "completed", "conclusion" => result}] -> result
              _ -> nil
            end
          end)
        end)

      cond do
        "failure" in results ->
          :fail

        run["conclusion"] == "success" and Enum.all?(jobs, &(&1["conclusion"] == "success")) and
            Enum.all?(results, &(&1 == "success")) ->
          :pass

        true ->
          :unverified
      end
    else
      _ -> :unverified
    end
  end

  def verdict(_, _, _), do: :unverified
end
