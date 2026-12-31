#!/usr/bin/env bash
# Run Playwright tests against a local instance of the app.
# Starts PostgreSQL, creates test DB, builds & launches the app, runs tests.
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
cd "$SCRIPT_DIR/.."  # Go to project root (parent of scripts/)

TEST_DB_NAME="events_test"
TEST_DB_PORT=5433
APP_PORT=8080

cleanup() {
  echo "Cleaning up..."
  # Stop the app
  if [ -n "${APP_PID:-}" ]; then
    kill "$APP_PID" 2>/dev/null || true
  fi
  # Stop PostgreSQL (before removing data dir)
  pg_ctl -D /tmp/pg-test-data stop -m fast 2>/dev/null || true
  # Also kill any leftover postgres binary processes
  for pid in $(ps aux | grep '/nix/store.*postgres.*bin/postgres' | grep -v grep | awk '{print $2}'); do
    kill -9 $pid 2>/dev/null || true
  done
  rm -f /tmp/.s.PGSQL.5433* 2>/dev/null || true
  rm -rf /tmp/pg-test-data
}
trap cleanup EXIT

echo "=== Setting up test database ==="
# Clean up any leftover test data and processes first
pg_ctl -D /tmp/pg-test-data stop -m fast 2>/dev/null || true
for pid in $(ps aux | grep '/nix/store.*postgres.*bin/postgres' | grep -v grep | awk '{print $2}'); do
  kill -9 $pid 2>/dev/null || true
done
rm -f /tmp/.s.PGSQL.5433* 2>/dev/null || true
sleep 1
rm -rf /tmp/pg-test-data

# Initialize a fresh PostgreSQL data directory
initdb -D /tmp/pg-test-data -U postgres --auth=trust
# Start with socket-only (no TCP) to avoid port conflicts
pg_ctl -D /tmp/pg-test-data -o "-p $TEST_DB_PORT -k /tmp -c listen_addresses=''" -l /tmp/pg-test.log start

# Wait for PostgreSQL to be ready
for i in $(seq 1 30); do
  if pg_isready -h /tmp -p $TEST_DB_PORT 2>/dev/null; then
    break
  fi
  sleep 1
done

# Create test database
createdb -h /tmp -p $TEST_DB_PORT -U postgres "$TEST_DB_NAME" 2>/dev/null || true

# Run migrations using the Haskell migration executable
echo "=== Running migrations ==="
export DB_HOST=/tmp DB_PORT=$TEST_DB_PORT DB_USER=postgres DB_PASSWORD="" DB_NAME=$TEST_DB_NAME
cabal run haskell-events-migrate

echo "=== Building app ==="
# Compile Tailwind first
tailwindcss -i css/input.css -o static/app.css --minify 2>/dev/null

# Build the Haskell app (capture output to a file to avoid SIGPIPE issues)
cabal build > /tmp/cabal-build.log 2>&1 || {
  echo "Build failed!"
  tail -20 /tmp/cabal-build.log
  exit 1
}

echo "=== Starting app ==="
# Start the app with test database connection
export DB_HOST=/tmp
export DB_PORT=$TEST_DB_PORT
export DB_USER=postgres
export DB_PASSWORD=""
export DB_NAME=$TEST_DB_NAME
export PORT=$APP_PORT
export ADMIN_EMAIL="admin@test.com"
export ADMIN_PASSWORD="admin123"

# Get the binary path from cabal and run it directly (more reliable than cabal run)
BIN_PATH=$(cabal list-bin haskell-events 2>/dev/null || echo "")
if [ -z "$BIN_PATH" ]; then
  echo "Could not find binary path, using cabal run"
  cabal run haskell-events > /tmp/app.log 2>&1 &
else
  "$BIN_PATH" > /tmp/app.log 2>&1 &
fi
APP_PID=$!

# Wait for app to be ready
READY=0
for i in $(seq 1 60); do
  if curl -s "http://localhost:$APP_PORT/healthz" 2>/dev/null | grep -q "ok"; then
    echo "App is ready!"
    READY=1
    break
  fi
  sleep 1
done

if [ "$READY" != "1" ]; then
  echo "App failed to start! Log output:"
  cat /tmp/app.log
  exit 1
fi

echo "=== Installing Playwright browsers ==="
npx playwright install chromium --with-deps 2>&1 | tail -3

echo "=== Running Playwright tests ==="
npx playwright test "$@"
