set dotenv-load := true

default:
    @just --list

# Compile Tailwind once (needed before the first cabal build)
css:
    tailwindcss -i css/input.css -o static/app.css --minify

css-watch:
    tailwindcss -i css/input.css -o static/app.css --watch

run: css
    cabal run haskell-events

# Auto-reload loop on Haskell changes
dev: css
    ghcid --command "cabal repl exe:haskell-events" --test ":main"

# Build the OCI image with Nix (Linux only)
image:
    nix build .#container -o result-image

# Push to Scaleway Container Registry, e.g. `just push my-namespace`
push namespace tag="latest": image
    skopeo copy --policy ./policy.json --dest-creds "nologin:$SCW_SECRET_KEY" docker-archive:result-image docker://rg.fr-par.scw.cloud/{{namespace}}/next-culture-now-website:{{tag}}

# Create a Serverless SQL database on Scaleway (idempotent: skips if exists)
# Usage: just db-create <db-name> [cpu-min=1] [cpu-max=2]
db-create db_name cpu_min="1" cpu_max="2":
    #!/usr/bin/env bash
    set -euo pipefail
    EXISTING=$(scw sdb-sql database list name="{{db_name}}" --output json | jq -r '.[0].id // empty')
    if [ -n "$EXISTING" ]; then
        echo "Database {{db_name}} already exists: $EXISTING" >&2
        scw sdb-sql database get "$EXISTING" --output json
    else
        OUTPUT=$(scw sdb-sql database create \
            name="{{db_name}}" \
            cpu-min="{{cpu_min}}" \
            cpu-max="{{cpu_max}}" \
            --output json)
        if echo "$OUTPUT" | jq -e '.error' > /dev/null 2>&1; then
            echo "Error creating database: $OUTPUT" >&2
            exit 1
        fi
        echo "$OUTPUT"
    fi

# Deploy or update a serverless container on Scaleway (idempotent)
# Usage: just deploy-container <namespace-id> <container-name> <image> <db-host> <db-port> <db-user> <db-password> <db-name> [admin-email] [admin-password]
deploy-container namespace_id container_name image db_host db_port db_user db_password db_name admin_email="" admin_password="":
    #!/usr/bin/env bash
    set -euo pipefail
    EXISTING=$(scw container container list namespace-id="{{namespace_id}}" name="{{container_name}}" --output json | jq -r '.[0].id // empty')
    ADMIN_ARGS=""
    if [ -n "{{admin_email}}" ]; then
        ADMIN_ARGS="environment-variables.ADMIN_EMAIL=\"{{admin_email}}\" secret-environment-variables.ADMIN_PASSWORD=\"{{admin_password}}\""
    fi
    if [ -n "$EXISTING" ]; then
        echo "Container {{container_name}} already exists: $EXISTING, updating..." >&2
        OUTPUT=$(scw container container update "$EXISTING" \
            image="{{image}}" \
            mvcpu-limit=250 \
            memory-limit-bytes=0.25GB \
            environment-variables.DB_HOST="{{db_host}}" \
            environment-variables.DB_PORT="{{db_port}}" \
            secret-environment-variables.DB_USER="{{db_user}}" \
            secret-environment-variables.DB_PASSWORD="{{db_password}}" \
            environment-variables.DB_NAME="{{db_name}}" \
            $ADMIN_ARGS \
            --output json)
    else
        OUTPUT=$(scw container container create \
            namespace-id="{{namespace_id}}" \
            name="{{container_name}}" \
            image="{{image}}" \
            mvcpu-limit=250 \
            memory-limit-bytes=0.25GB \
            environment-variables.DB_HOST="{{db_host}}" \
            environment-variables.DB_PORT="{{db_port}}" \
            secret-environment-variables.DB_USER="{{db_user}}" \
            secret-environment-variables.DB_PASSWORD="{{db_password}}" \
            environment-variables.DB_NAME="{{db_name}}" \
            $ADMIN_ARGS \
            min-scale=0 \
            max-scale=1 \
            --output json)
    fi
    if echo "$OUTPUT" | jq -e '.error' > /dev/null 2>&1; then
        echo "Error deploying container: $OUTPUT" >&2
        exit 1
    fi
    echo "$OUTPUT"

# Run pending database migrations
# Usage: just migrate [db-host] [db-port] [db-user] [db-password] [db-name]
migrate db_host="${DB_HOST:-localhost}" db_port="${DB_PORT:-5432}" db_user="${DB_USER:-postgres}" db_password="${DB_PASSWORD:-}" db_name="${DB_NAME:-events}":
    ./scripts/migrate.sh {{db_host}} {{db_port}} {{db_user}} {{db_password}} {{db_name}}

# Reset database: drop, recreate, and run all migrations from scratch
# Usage: just db-reset [db-host] [db-port] [db-user] [db-password] [db-name]
db-reset db_host="${DB_HOST:-localhost}" db_port="${DB_PORT:-5432}" db_user="${DB_USER:-postgres}" db_password="${DB_PASSWORD:-}" db_name="${DB_NAME:-events}":
    #!/usr/bin/env bash
    set -euo pipefail
    export PGPASSWORD="{{db_password}}"
    echo "Dropping database {{db_name}}..."
    dropdb -h {{db_host}} -p {{db_port}} -U {{db_user}} --if-exists {{db_name}}
    echo "Creating database {{db_name}}..."
    createdb -h {{db_host}} -p {{db_port}} -U {{db_user}} {{db_name}}
    echo "Running migrations..."
    ./scripts/migrate.sh {{db_host}} {{db_port}} {{db_user}} {{db_password}} {{db_name}}
    echo "Database reset complete."

# Run Playwright tests (starts local PostgreSQL + app automatically)
test *args="":
    ./scripts/run-tests.sh {{args}}

# Install Playwright browsers only
test-install:
    npx playwright install chromium --with-deps

# Delete a serverless container on Scaleway
# Usage: just container-delete <container-id>
container-delete container_id:
    #!/usr/bin/env bash
    set -euo pipefail
    OUTPUT=$(scw container container delete "{{container_id}}" --output json)
    if echo "$OUTPUT" | jq -e '.error' > /dev/null 2>&1; then
        echo "Error deleting container: $OUTPUT" >&2
        exit 1
    fi

# Delete a Serverless SQL database on Scaleway
# Usage: just db-delete <database-id>
db-delete database_id:
    #!/usr/bin/env bash
    set -euo pipefail
    OUTPUT=$(scw sdb-sql database delete "{{database_id}}" --output json)
    if echo "$OUTPUT" | jq -e '.error' > /dev/null 2>&1; then
        echo "Error deleting database: $OUTPUT" >&2
        exit 1
    fi
