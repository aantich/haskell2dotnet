#!/bin/bash
# E2E test runner for hsdotnet compiler
# Usage: ./test/run-tests.sh [test-name]
# If test-name is given, only run that test. Otherwise run all.

set -e

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_DIR="$(dirname "$SCRIPT_DIR")"
CASES_DIR="$SCRIPT_DIR/cases"
EXPECTED_DIR="$SCRIPT_DIR/expected"
OUTPUT_DIR="$PROJECT_DIR/output"

# Colors
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[0;33m'
NC='\033[0m' # No Color

PASS=0
FAIL=0
SKIP=0

run_test() {
    local test_name="$1"
    local test_file="$CASES_DIR/${test_name}.hs"
    local expected_file="$EXPECTED_DIR/${test_name}.txt"

    if [ ! -f "$test_file" ]; then
        echo -e "${RED}MISSING${NC}: $test_name — no test file $test_file"
        SKIP=$((SKIP + 1))
        return
    fi

    if [ ! -f "$expected_file" ]; then
        echo -e "${RED}MISSING${NC}: $test_name — no expected output $expected_file"
        SKIP=$((SKIP + 1))
        return
    fi

    echo -n "  $test_name ... "

    # Backup current Example.hs
    cp "$PROJECT_DIR/Example.hs" "$PROJECT_DIR/Example.hs.bak"

    # Copy test case to Example.hs
    cp "$test_file" "$PROJECT_DIR/Example.hs"

    # Run compiler
    if ! stack exec hsdotnet-exe 2>/dev/null 1>/dev/null; then
        echo -e "${RED}FAIL${NC} (compilation error)"
        cp "$PROJECT_DIR/Example.hs.bak" "$PROJECT_DIR/Example.hs"
        FAIL=$((FAIL + 1))
        return
    fi

    # Run generated program (C# or JS depending on --js flag)
    local actual
    if [ "$USE_JS" = "1" ]; then
        # Copy JS RTS files
        cp "$PROJECT_DIR/rts-js"/*.mjs "$OUTPUT_DIR/" 2>/dev/null
        actual=$(cd "$OUTPUT_DIR" && node generated.mjs 2>/dev/null) || true
    else
        actual=$(cd "$OUTPUT_DIR" && dotnet run --no-build 2>/dev/null || cd "$OUTPUT_DIR" && dotnet run 2>/dev/null) || true
    fi

    # Compare output
    local expected
    expected=$(cat "$expected_file")

    if [ "$actual" = "$expected" ]; then
        echo -e "${GREEN}PASS${NC}"
        PASS=$((PASS + 1))
    else
        echo -e "${RED}FAIL${NC}"
        echo "    Expected: $(head -3 "$expected_file")"
        echo "    Actual:   $(echo "$actual" | head -3)"
        FAIL=$((FAIL + 1))
    fi

    # Restore Example.hs
    cp "$PROJECT_DIR/Example.hs.bak" "$PROJECT_DIR/Example.hs"
}

# Parse --js flag
USE_JS=0
SPECIFIC_TEST=""
for arg in "$@"; do
    if [ "$arg" = "--js" ]; then
        USE_JS=1
    elif [ ! "$arg" = "--js" ]; then
        SPECIFIC_TEST="$arg"
    fi
done

BACKEND_NAME="C#"
[ "$USE_JS" = "1" ] && BACKEND_NAME="JavaScript"

echo "=== hsdotnet E2E Test Suite ($BACKEND_NAME backend) ==="
echo ""

# Build the compiler first
echo "Building compiler..."
if ! stack build 2>&1 | tail -1; then
    echo -e "${RED}ERROR${NC}: stack build failed"
    exit 1
fi
echo ""

# Build the output project once (restores packages)
echo "Restoring .NET packages..."
(cd "$OUTPUT_DIR" && dotnet restore 2>/dev/null 1>/dev/null) || true
echo ""

echo "Running tests:"

if [ -n "$SPECIFIC_TEST" ]; then
    # Run specific test
    run_test "$SPECIFIC_TEST"
else
    # Run all tests in alphabetical order
    for test_file in "$CASES_DIR"/*.hs; do
        test_name=$(basename "$test_file" .hs)
        run_test "$test_name"
    done
fi

echo ""
echo "=== Results: ${GREEN}${PASS} passed${NC}, ${RED}${FAIL} failed${NC}, ${YELLOW}${SKIP} skipped${NC} ==="

# Cleanup backup
rm -f "$PROJECT_DIR/Example.hs.bak"

# Exit with failure if any tests failed
[ $FAIL -eq 0 ]
