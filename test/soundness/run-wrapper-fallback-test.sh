#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# Regression test: escript VM crash (SIGSEGV, exit 139) must fall back
# loudly to the bash scanner, emit usable findings, and preserve the
# crash status when the fallback output is unusable. A crash must never
# read as a clean scan.
set -uo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
TMP="$(mktemp -d)"; trap 'rm -rf "$TMP"' EXIT
cp "$ROOT/hypatia-cli.sh" "$TMP/hypatia-cli.sh"
export HYPATIA_NO_STALE_REBUILD=1 HYPATIA_FORMAT=json
fail=0
check() { if [[ "$2" == "$3" ]]; then echo "ok: $1"; else echo "FAIL: $1 (got [$2] want [$3])"; fail=1; fi; }

# 1. Crashing escript + usable fallback envelope -> bare array, exit 0
#    under --exit-zero, loud warning, marker written.
printf '#!/usr/bin/env bash\necho partial-corrupt-output\nkill -SEGV $$\n' > "$TMP/hypatia"
printf '#!/usr/bin/env bash\necho %s\nexit 1\n' "'{\"findings\":[{\"severity\":\"high\",\"file\":\"x\"}]}'" > "$TMP/hypatia-cli-bash.sh"
chmod +x "$TMP/hypatia" "$TMP/hypatia-cli-bash.sh"
out="$(HYPATIA_CRASH_MARKER="$TMP/marker" "$TMP/hypatia-cli.sh" scan . --exit-zero 2>"$TMP/err")"; rc=$?
check "fallback usable exit" "$rc" "0"
check "fallback findings array" "$out" '[{"severity":"high","file":"x"}]'
grep -q "WARNING: escript crashed" "$TMP/err" && echo "ok: loud warning" || { echo "FAIL: loud warning"; fail=1; }
[[ -s "$TMP/marker" ]] && echo "ok: crash marker" || { echo "FAIL: crash marker"; fail=1; }

# 2. Crashing escript + garbage fallback -> crash status preserved.
printf '#!/usr/bin/env bash\necho not-json\nexit 0\n' > "$TMP/hypatia-cli-bash.sh"; chmod +x "$TMP/hypatia-cli-bash.sh"
out="$("$TMP/hypatia-cli.sh" scan . --exit-zero 2>/dev/null)"; rc=$?
check "unusable fallback preserves 139" "$rc" "139"
check "unusable fallback emits nothing" "$out" ""

# 3. Healthy escript passes through unchanged.
printf '#!/usr/bin/env bash\necho %s\nexit 0\n' "'[]'" > "$TMP/hypatia"; chmod +x "$TMP/hypatia"
out="$("$TMP/hypatia-cli.sh" scan . --exit-zero 2>/dev/null)"; rc=$?
check "healthy exit" "$rc" "0"
check "healthy output" "$out" "[]"

exit "$fail"
