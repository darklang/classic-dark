#!/usr/bin/env bash
# Run the repo's Playwright integration tests against the local one-VM stack ONE AT A TIME, each with
# a hard timeout (Playwright 1.29 sometimes hangs a whole worker; that's a harness problem).
# Prints "PASS|FAIL|HANG name" per test.
cd "$(dirname "$0")/../../.." || exit 1
mkdir -p rundir/itest-logs # not under rundir/integration-tests: Playwright empties that
./deployment/vm/loadtest/clear-test-canvases.sh > /dev/null
grep -o '^  test("[a-z_0-9-]*"' integration-tests/tests.ts | cut -d'"' -f2 | while read -r t; do
  BASE_URL="https://darklang.localhost:18443" BWD_BASE_URL=".builtwithdark.localhost:18080" \
    timeout 150 integration-tests/node_modules/.bin/playwright test --workers 1 --browser chromium \
    --output rundir/integration-tests/ --config integration-tests/playwright.vm.config.ts \
    --reporter line -g "Integration Tests $t\$" > "rundir/itest-logs/$t.log" 2>&1
  case $? in 0) echo "PASS $t";; 124) echo "HANG $t";; *) echo "FAIL $t";; esac
done
