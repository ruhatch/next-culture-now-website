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
