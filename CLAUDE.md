# Project Context: haskell-events

## Database Migrations

This project uses SQL migration files for database schema changes. **Never run schema initialization code in the application at startup.**

### Migration files

- Location: `db/migrations/`
- Naming: `NNN_description.sql` (e.g., `001_initial.sql`, `002_add_x.sql`)
- The initial schema is in `001_initial.sql` — do NOT modify it after it's been deployed. Add new migration files for changes.
- Future PRs should add new migration files (e.g., `002_add_column.sql`) rather than modifying existing ones.

### Migration runner

- Haskell executable: `haskell-events-migrate` (source: `app/Migrate.hs`)
- Just recipes:
  - `just migrate` — apply pending migrations to the database
  - `just db-reset` — drop all tables and run ALL migrations from scratch (for PR deployments)
- Supports `--reset` flag to drop all tables before migrating

### Rules for database changes

1. **Always create a new migration file** for schema changes. Never modify `001_initial.sql` or previously deployed migrations.
2. **Never add `CREATE TABLE`, `ALTER TABLE`, or schema init code to the Haskell application** (Database.hs, Main.hs). The app assumes the schema already exists.
3. **PR deployments reset the database**: the deploy workflow drops and recreates the database, then runs all migrations. This ensures PR deployments always have a clean, consistent schema.
4. **Production deployments run only pending migrations** — do NOT reset the production database.
5. When adding a new table or column, create a migration file like `002_your_change.sql` with the `CREATE TABLE` or `ALTER TABLE` statements.

### Workflow for adding a migration

1. Create `db/migrations/NNN_description.sql` with your SQL
2. Test locally: `just db-reset` (drops + recreates + migrates)
3. Run tests: `just test`
4. The PR deployment workflow will reset the DB and run all migrations automatically
