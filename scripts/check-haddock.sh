#!/usr/bin/env bash
# Builds the documentation of every library in the project and fails unless
# Haddock reports 100% coverage for every module and no reference in a
# comment is ambiguous or out of scope.
#
# Haddock's "could not find link destinations" warnings are not checked:
# they name the unexported helpers (type families such as Grid's Length,
# and generic Rep_ types) that appear in exported declarations, which stay
# unexported on purpose.
#
# Arguments are passed to cabal haddock (CI passes its build flags).
set -euo pipefail

cd "$(dirname "$0")/.."

log=$(mktemp)
trap 'rm -f "$log"' EXIT

# -j1: haddocking the libraries in parallel can run out of memory.
cabal haddock all -j1 "$@" 2>&1 | tee "$log"

# Every library: plotlyhs, plotlyhs:lucid, plotlyhs:blaze, plotlyhs-gen and
# plotlyhs-jupyter. Haddock skips a component cabal thinks is up to date, so
# its coverage would go unchecked.
expected=5
reports=$(grep -c '^Haddock coverage:' "$log" || true)

status=0
if ((reports < expected)); then
  echo "check-haddock: expected $expected coverage reports, got $reports" >&2
  status=1
fi
if grep -E '^ *[0-9]+% \(' "$log" | grep -vE '^ *100% \(' >&2; then
  echo "check-haddock: the modules above are not fully documented" >&2
  status=1
fi
if grep -E -A1 'is ambiguous|is out of scope' "$log" >&2; then
  echo "check-haddock: references above are ambiguous or out of scope" >&2
  status=1
fi
exit $status
