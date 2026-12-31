#!/usr/bin/env bash
# Apply pending database migrations from db/migrations/
# Usage: ./scripts/migrate.sh [db_host] [db_port] [db_user] [db_password] [db_name]
# Defaults use environment variables or local test database.
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_DIR="$(cd "$SCRIPT_DIR/.." && pwd)"
MIGRATIONS_DIR="$PROJECT_DIR/db/migrations"

DB_HOST="${1:-${DB_HOST:-localhost}}"
DB_PORT="${2:-${DB_PORT:-5432}}"
DB_USER="${3:-${DB_USER:-postgres}}"
DB_PASSWORD="${4:-${DB_PASSWORD:-}}"
DB_NAME="${5:-${DB_NAME:-events}}"

export PGPASSWORD="$DB_PASSWORD"

# Ensure schema_migrations table exists
psql -h "$DB_HOST" -p "$DB_PORT" -U "$DB_USER" -d "$DB_NAME" -c \
  "CREATE TABLE IF NOT EXISTS schema_migrations (version TEXT PRIMARY KEY, applied_at TIMESTAMP DEFAULT NOW());" \
  2>/dev/null || {
    echo "Error: could not connect to database $DB_NAME at $DB_HOST:$DB_PORT"
    exit 1
  }

# Apply each migration file in order
for migration in "$MIGRATIONS_DIR"/[0-9]*.sql; do
  [ -e "$migration" ] || continue
  version=$(basename "$migration" .sql)

  # Check if already applied
  applied=$(psql -h "$DB_HOST" -p "$DB_PORT" -U "$DB_USER" -d "$DB_NAME" -tAc \
    "SELECT 1 FROM schema_migrations WHERE version = '$version';" 2>/dev/null)

  if [ "$applied" = "1" ]; then
    echo "  ⏭  $version (already applied)"
    continue
  fi

  echo "  →  Applying $version..."
  psql -h "$DB_HOST" -p "$DB_PORT" -U "$DB_USER" -d "$DB_NAME" -v ON_ERROR_STOP=1 -f "$migration"
  psql -h "$DB_HOST" -p "$DB_PORT" -U "$DB_USER" -d "$DB_NAME" -c \
    "INSERT INTO schema_migrations (version) VALUES ('$version');"
  echo "     ✓ $version applied"
done

echo "Migrations complete."
