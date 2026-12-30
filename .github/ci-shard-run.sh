#!/bin/bash
# ci-shard-run.sh <shard csv> [error-warnings=false]: the job's Tests step (copied into the tested branch by ci-spec.sh / ci-pair.sh).
# The shard's files ($SHARD) run in 4 R processes with .github/run-tests.R; the RESULT lines are the ones ci-pair-result.sh / ci-fail.sh read.
csv=$1
files=$(awk -F, -v k="$SHARD" 'NR>1 && $2==k {print $1}' "$csv" | tr '\n' ' ')
n=$(wc -w <<<"$files" | tr -d " ")
export TEST_FILES="$files" TEST_PROCS=${TEST_PROCS:-4} TEST_ERROR_WARNINGS=${2:-false}
Rscript .github/run-tests.R 2>&1 | tee /tmp/run-tests.log
st=${PIPESTATUS[0]}
s=$(grep -E '^[0-9]+ files, [0-9]+ checks' /tmp/run-tests.log | tail -1)
if [ -n "$s" ]; then
  echo "$s" | sed -E "s/^([0-9]+) files, ([0-9]+) checks, ([0-9]+) failed, ([0-9]+) errors, ([0-9]+) skipped.*/RESULT shard $SHARD: \1 of $n files, \2 checks, \3 failed, \4 errors, \5 skipped/"
else
  echo "RESULT shard $SHARD: 0 of $n files, 0 checks, 0 failed, 1 errors, 0 skipped (no summary: the run did not finish)"
fi
sed -n '/^==== problems ====/,$p' /tmp/run-tests.log | sed -E -n \
  -e 's/^(FAILED|ERROR|HIDDEN): ([^ ]+) \| (.*)$/RESULT FAILED \2 | \3/p' \
  -e 's/^NO RESULT: (.*)$/RESULT NOTHING \1/p' \
  -e 's/^((TIMEOUT|FILE-ERROR|WORKER).*)$/RESULT FAILED \1/p'
sed -E -n 's/^SKIPPED: (.*)$/RESULT SKIPPED \1/p' /tmp/run-tests.log
exit $st
