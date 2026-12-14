#!/usr/bin/env bash
# Runs artmc-run ($ARTMC_RUN, default: artmc-run on PATH) on the problems below and
# checks that stdout is exactly the expected `result:` line and an `operation:` line.
# The expected verdicts are those of the original OCaml API on the same problems
# (tests/original_api.ml, see README.md).
set -o nounset -o pipefail

cd "$(dirname "$0")" || exit 2
run=${ARTMC_RUN:-artmc-run}
failed=0

# file expected-result flags...
while read -r file expected flags; do
	# shellcheck disable=SC2086 # flags are split on purpose
	out=$("$run" $flags "$file" 2>/dev/null)
	status=$?
	if [[ $status -eq 0 && $out =~ ^result:\ ${expected}$'\n'operation:\ [0-9]+\.[0-9]+$ ]]; then
		echo "ok   $file${flags:+ $flags}: $expected"
	else
		echo "FAIL $file${flags:+ $flags}: expected $expected, exit $status, stdout: ${out//$'\n'/ | }"
		failed=1
	fi
done <<'EOF'
token_passing_unary.artmc safe
token_copying_unary.artmc unsafe
token_passing_unary.artmc safe --direction backward
token_copying_unary.artmc unsafe --direction backward
token_passing_binary.artmc safe
token_passing_binary_sigstar.artmc safe
token_passing_binary.artmc safe --direction backward --determinism deterministic
token_passing_binary_sigstar.artmc safe --direction backward --determinism deterministic
token_passing_binary.artmc safe --direction backward --predicates initial-states --determinism deterministic
token_passing_binary.artmc unknown --predicates initial-states
token_passing_binary_sigstar.artmc unknown --direction backward --predicates initial-states --determinism deterministic
EOF

exit $failed
