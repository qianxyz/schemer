#!/bin/sh
# Run each program in tests/ and compare its output with the expected output,
# which is in a comment on the last line: "; => OUTPUT".

cd "$(dirname "$0")" || exit 1
cabal build -v0 exe:schemer || exit 1
schemer=$(cabal list-bin exe:schemer)

failed=0
for file in tests/*.scm; do
  expected=$(tail -n 1 "$file" | sed -n 's/^; => //p')
  actual=$(timeout 10 "$schemer" "$file" 2>&1)
  status=$?
  if [ "$status" -eq 0 ] && [ -n "$expected" ] && [ "$actual" = "$expected" ]; then
    echo "ok    $file"
  else
    echo "FAIL  $file (exit code $status)"
    echo "  expected: $expected"
    echo "  actual:   $actual"
    failed=1
  fi
done
exit $failed
