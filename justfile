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

# Create a PostgreSQL database on Scaleway serverless SQL
# Usage: just db-create <instance-id> <db-name>
db-create instance_id db_name:
    scw rdb database create \
        --name "{{db_name}}" \
        --instance-id "{{instance_id}}" \
        --db-name "{{db_name}}" \
        --output json

# Deploy a serverless container on Scaleway
# Usage: just deploy-container <namespace-id> <container-name> <image> <db-host> <db-port> <db-user> <db-password> <db-name>
deploy-container namespace_id container_name image db_host db_port db_user db_password db_name:
    scw container namespace container create "{{container_name}}" \
        --namespace-id "{{namespace_id}}" \
        --image "{{image}}" \
        --min-scale 0 \
        --max-scale 1 \
        --env "PORT=8080" \
        --env "DB_HOST={{db_host}}" \
        --env "DB_PORT={{db_port}}" \
        --env "DB_USER={{db_user}}" \
        --env "DB_PASSWORD={{db_password}}" \
        --env "DB_NAME={{db_name}}" \
        --output json

# Delete a serverless container on Scaleway
# Usage: just container-delete <container-id>
container-delete container_id:
    scw container namespace container delete "{{container_id}}"

# Delete a PostgreSQL database on Scaleway serverless SQL
# Usage: just db-delete <instance-id> <db-name>
db-delete instance_id db_name:
    scw rdb database delete \
        --instance-id "{{instance_id}}" \
        --db-name "{{db_name}}"
