#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
#
# check-codeql-recipes.sh - prove each CodeQL recipe against its falsifier pair.
#
# A recipe in data/verisim/recipes/ that carries a `verification` block with
# `"tool": "codeql"` names one CodeQL query and a directory holding two samples:
#
#   <falsifier>/bad/   code the query MUST report (the defect)
#   <falsifier>/good/  the same code with the recipe's fix: the query MUST NOT
#                      report it
#
# This script builds one CodeQL database per recipe from that directory, runs
# the suite the recipe names, and fails unless the query reports at least one
# result under bad/ and none under good/. A recipe that passes is a fix the
# exact reasoner (CodeQL) confirms; one that fails is not a fix.
#
# It fails loudly when it cannot decide: no CodeQL CLI, no CodeQL recipe at
# all, a missing sample directory, or a recipe block without a required field.
# A run that checked nothing is never green.
#
# Usage: scripts/check-codeql-recipes.sh [RECIPES_DIR]
#   CODEQL   path to the codeql CLI (default: `codeql` on PATH)
#   WORK_DIR scratch directory for databases and SARIF (default: mktemp -d)

set -euo pipefail

RECIPES_DIR="${1:-data/verisim/recipes}"
CODEQL="${CODEQL:-codeql}"

if ! command -v "$CODEQL" >/dev/null 2>&1; then
    echo "::error::CodeQL CLI not found (CODEQL=$CODEQL); cannot check CodeQL recipes" >&2
    exit 2
fi
if [ ! -d "$RECIPES_DIR" ]; then
    echo "::error::recipes directory $RECIPES_DIR does not exist" >&2
    exit 2
fi

WORK_DIR="${WORK_DIR:-$(mktemp -d)}"
mkdir -p "$WORK_DIR"

checked=0
failed=0

for recipe in "$RECIPES_DIR"/*.json; do
    if ! jq -e '.verification.tool == "codeql"' "$recipe" >/dev/null 2>&1; then
        continue
    fi

    id="$(jq -r '.id' "$recipe")"
    language="$(jq -r '.verification.language // empty' "$recipe")"
    suite="$(jq -r '.verification.suite // empty' "$recipe")"
    query="$(jq -r '.verification.query_id // empty' "$recipe")"
    falsifier="$(jq -r '.verification.falsifier // empty' "$recipe")"

    if [ -z "$language" ] || [ -z "$suite" ] || [ -z "$query" ] || [ -z "$falsifier" ]; then
        echo "::error file=$recipe::$id: verification needs language, suite, query_id and falsifier"
        failed=$((failed + 1))
        continue
    fi
    if [ ! -d "$falsifier/bad" ] || [ ! -d "$falsifier/good" ]; then
        echo "::error file=$recipe::$id: falsifier $falsifier needs both bad/ and good/"
        failed=$((failed + 1))
        continue
    fi

    db="$WORK_DIR/db-$id"
    sarif="$WORK_DIR/$id.sarif"
    "$CODEQL" database create "$db" --language="$language" --build-mode=none \
        --source-root="$falsifier" --overwrite --quiet >/dev/null
    "$CODEQL" database analyze "$db" \
        "codeql/${language}-queries:codeql-suites/${suite}.qls" \
        --format=sarif-latest --output="$sarif" --quiet >/dev/null

    # Paths in the SARIF are relative to the source root, i.e. bad/... and good/...
    count() {
        jq --arg q "$query" --arg dir "$1/" \
            '[.runs[].results[]
              | select(.ruleId == $q)
              | select(.locations[0].physicalLocation.artifactLocation.uri | startswith($dir))]
             | length' "$sarif"
    }
    bad_hits="$(count bad)"
    good_hits="$(count good)"

    checked=$((checked + 1))
    if [ "$bad_hits" -gt 0 ] && [ "$good_hits" -eq 0 ]; then
        echo "PASS $id: $query reports bad/ ($bad_hits) and not good/"
    else
        echo "::error file=$recipe::$id: $query reported bad/=$bad_hits good/=$good_hits (need bad>0, good=0)"
        failed=$((failed + 1))
    fi
done

if [ "$checked" -eq 0 ] && [ "$failed" -eq 0 ]; then
    echo "::error::no recipe in $RECIPES_DIR declares a CodeQL verification; nothing was checked" >&2
    exit 2
fi

echo "checked=$checked failed=$failed"
[ "$failed" -eq 0 ]
