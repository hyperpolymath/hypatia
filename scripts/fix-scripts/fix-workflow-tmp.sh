#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# fix-workflow-tmp.sh: use the runner's own temporary directory in GitHub workflows
# Recipe: recipe-fix-workflow-tmp
#
# A fixed name in the shared temporary directory becomes `${{ runner.temp }}/name`.
# The runner gives each job that directory and empties it. The expression is
# expanded before the shell starts, so it is right inside any kind of quotes.
#
# A workflow is changed as a whole or not at all. It is left alone when:
#   * a use is outside `steps:` (GitHub has no `runner` context there);
#   * a use sits in a longer path or a pattern, or on a line that also names
#     docker, podman or a mount, where the name means something else;
#   * a job runs on Windows or in a container;
#   * a tracked file that is not a workflow uses one of the same names. Another
#     workflow is no conflict: its jobs run on other machines.
#
# Usage: fix-workflow-tmp.sh <repo-path> [<finding-json>]
set -euo pipefail

repo="${1:?Usage: fix-workflow-tmp.sh <repo-path> [<finding-json>]}"
shared="/t""mp/"
fixed=0 left=0

# Print the rewritten workflow, or exit 3 and name the reason on stderr.
rewrite() {
  awk -v bare="${shared%/}" '
    function refuse(why) { print why > "/dev/stderr"; refused = 1; exit 3 }
    {
      line = $0
      match(line, /^ */); indent = RLENGTH
      body = substr(line, indent + 1)
      if (body == "" || body ~ /^#/) { print line; next }
      if (body ~ /^runs-on:.*[Ww]indows/) refuse("a Windows job")
      if (body ~ /^container:/) refuse("a job in a container")
      if (in_steps && (indent < steps || (indent == steps && body !~ /^- /))) in_steps = 0
      if (!in_steps && body ~ /^steps: *(#.*)?$/) { in_steps = 1; steps = indent; print line; next }
      if (!index(line, bare)) { print line; next }
      if (!in_steps) refuse("a use outside steps")
      if (line ~ /docker|podman|--volume|--mount/) refuse("a use with a container")
      # Every use moves, also the bare directory (`-C`, `cd`): moving only the
      # names in it would take the parts of one job to different places.
      out = ""; rest = line
      while ((at = index(rest, bare)) > 0) {
        before = (at > 1) ? substr(rest, at - 1, 1) : " "
        after = substr(rest, at + length(bare), 1)
        if (after == "/") {
          after = substr(rest, at + length(bare) + 1, 1)
          if (after !~ /[A-Za-z0-9_$]/) refuse("a use inside a longer path or a pattern")
        } else if (after !~ /^([ \t"\047)`;,]|$)/) refuse("a use inside a longer path or a pattern")
        if (before !~ /[ \t"\047=><(`,]/) refuse("a use inside a longer path or a pattern")
        out = out substr(rest, 1, at - 1) "${{ runner.temp }}"
        rest = substr(rest, at + length(bare))
      }
      print out rest
    }' "$1"
}

# The names that a workflow uses, one on each line.
names() { grep -oE "${shared}[A-Za-z0-9_.-]+" "$1" | sort -u || true; }

used_elsewhere() {
  local name
  while IFS= read -r name; do
    if git -C "$repo" grep -qF -e "$name" -- . ":(exclude).github/workflows" 2>/dev/null; then return 0; fi
  done < <(names "$repo/$1")
  return 1
}

while IFS= read -r -d '' file; do
  path="$repo/$file"
  if [ ! -f "$path" ] || [ -L "$path" ] || ! grep -qF "$shared" "$path"; then continue; fi
  if used_elsewhere "$file"; then
    echo "[fix-workflow-tmp] LEFT $file: another file uses the same name"
    left=$((left + 1))
    continue
  fi
  new=$(mktemp)
  if why=$(rewrite "$path" 2>&1 >"$new"); then
    cat "$new" >"$path" # keeps the mode of the file
    echo "[fix-workflow-tmp] FIXED $file"
    fixed=$((fixed + 1))
  else
    echo "[fix-workflow-tmp] LEFT $file: ${why:-not understood}"
    left=$((left + 1))
  fi
  rm -f "$new"
done < <(git -C "$repo" ls-files -z -- '.github/workflows/*.yml' '.github/workflows/*.yaml')

echo "[fix-workflow-tmp] $fixed workflow(s) fixed, $left left for a person"
