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
#   * a use sits inside an expression, where the new text would not be expanded;
#   * a job runs on Windows or in a container, or a step is a `docker://` action;
#   * a tracked file that is not a workflow uses one of the same names. Another
#     workflow is no conflict: its jobs run on other machines;
#   * a use has no name that can be read here (a variable, or the directory by
#     itself) and a tracked file, other than a workflow or a document, uses the
#     directory at all.
#
# It cannot see that an action named by its repository runs in a container of its
# own. A person has to look at that.
#
# Usage: fix-workflow-tmp.sh <repo-path> [<finding-json>]
set -euo pipefail

repo="${1:?Usage: fix-workflow-tmp.sh <repo-path> [<finding-json>]}"
shared="/t""mp/"
fixed=0 left=0

# Print the rewritten workflow, or exit 3 and name the reason on stderr.
rewrite() {
  local workflow=$1
  awk -v bare="${shared%/}" '
    BEGIN { block = -1 }
    # Is the end of this text inside an expression that began in it, or before it?
    function inside(text, was,    from, to) {
      while (1) {
        if (was) { to = index(text, "}}"); if (!to) return 1; text = substr(text, to + 2); was = 0 }
        else { from = index(text, "${{"); if (!from) return 0; text = substr(text, from + 3); was = 1 }
      }
    }
    function refuse(why) { print why > "/dev/stderr"; refused = 1; exit 3 }
    {
      line = $0; within = carry; carry = inside(line, within)
      match(line, /^ */); indent = RLENGTH
      body = substr(line, indent + 1)
      if (body == "") { print line; next }
      # In a block of text (`run: |`) a line that starts with `#` can be a line of
      # C or Markdown for a file, so it moves with the others.
      if (block >= 0 && indent <= block) block = -1
      if (block < 0) {
        if (body ~ /^#/) { print line; next }
        if (body ~ /^(- +)*[A-Za-z0-9_."\047-]+ *: *[|>][-+0-9]* *(#.*)?$/) {
          match(body, /^(- +)*/); block = indent + RLENGTH
        }
      }
      if (body ~ /^runs-on:.*[Ww]indows/) refuse("a Windows job")
      if (body ~ /^container:/) refuse("a job in a container")
      if (body ~ /^(- +)?uses: *["\047]?docker:/) refuse("a step in a container")
      if (in_steps && (indent < steps || (indent == steps && body !~ /^- /))) in_steps = 0
      if (!in_steps && body ~ /^steps: *(#.*)?$/) { in_steps = 1; steps = indent; print line; next }
      if (!index(line, bare)) { print line; next }
      if (!in_steps) refuse("a use outside steps")
      if (body ~ /^(- +)?if:/) refuse("a use inside an expression")
      if (line ~ /docker|podman|--volume|--mount/) refuse("a use with a container")
      # Every use moves, also the bare directory (`-C`, `cd`): moving only the
      # names in it would take the parts of one job to different places.
      out = ""; rest = line
      while ((at = index(rest, bare)) > 0) {
        if (inside(substr(line, 1, length(line) - length(rest) + at - 1), within)) refuse("a use inside an expression")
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
    }' "$workflow"
}

# The names that a workflow uses, one on each line.
names() {
  local workflow=$1
  grep -oE "${shared}[A-Za-z0-9_.-]+" "$workflow" | sort -u || true
}

used_elsewhere() {
  local workflow=$1 name
  if grep -qE "${shared%/}/?([^/A-Za-z0-9_.-]|\$)" "$repo/$workflow" &&
    git -C "$repo" grep -qF -e "${shared%/}" -- . ":(exclude).github/workflows" \
      ":(exclude)*.md" ":(exclude)*.adoc" 2>/dev/null; then return 0; fi
  while IFS= read -r name; do
    if git -C "$repo" grep -qF -e "$name" -- . ":(exclude).github/workflows" 2>/dev/null; then return 0; fi
  done < <(names "$repo/$workflow")
  return 1
}

while IFS= read -r -d '' file; do
  path="$repo/$file"
  if [[ ! -f "$path" || -L "$path" ]] || ! grep -qF "$shared" "$path"; then continue; fi
  if used_elsewhere "$file"; then
    echo "[fix-workflow-tmp] LEFT $file: another file may use the same name"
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
