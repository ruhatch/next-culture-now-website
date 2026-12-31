{
  description = "haskell-events: Scotty + htmx + hyperscript + Tailwind, built with Nix, run on Scaleway Serverless Containers";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";
    flake-parts.url = "github:hercules-ci/flake-parts";
    haskell-flake.url = "github:srid/haskell-flake";
  };

  outputs = inputs@{ self, nixpkgs, flake-parts, ... }:
    flake-parts.lib.mkFlake { inherit inputs; } {
      systems = [ "x86_64-linux" "aarch64-linux" "aarch64-darwin" "x86_64-darwin" ];
      imports = [ inputs.haskell-flake.flakeModule ];

      perSystem = { self', config, pkgs, lib, ... }: {
        haskellProjects.default = {
          # Default package set (pkgs.haskellPackages) and GHC from the pinned nixpkgs.
          # To pin a specific GHC instead: basePackages = pkgs.haskell.packages.ghc984;

          settings.haskell-events = {
            # Ship only the executable, not the GHC closure.
            justStaticExecutables = true;

            # Compile Tailwind CSS before Haskell compiles, so file-embed can
            # bake static/app.css into the binary.
            custom = pkg:
              pkgs.haskell.lib.compose.overrideCabal
                (drv: {
                  buildTools = (drv.buildTools or [ ]) ++ [ pkgs.tailwindcss_4 ];
                  preBuild = ''
                    ${drv.preBuild or ""}
                    tailwindcss -i css/input.css -o static/app.css --minify
                  '';
                })
                pkg;
          };

          # HLS, cabal-install, ghcid etc. come from haskell-flake defaults.
          devShell.hlsCheck.enable = false;
          autoWire = [ "packages" "apps" "checks" ];
        };

        packages = {
          default = self'.packages.haskell-events;
        } // lib.optionalAttrs pkgs.stdenv.isLinux {
          # OCI image (docker-archive tarball) for Scaleway Serverless Containers.
          container = pkgs.dockerTools.buildLayeredImage {
            name = "haskell-events";
            tag = "latest";
            contents = [ pkgs.cacert ]; # TLS roots for Stripe / Postgres sslmode=require
            config = {
              Cmd = [ "${self'.packages.haskell-events}/bin/haskell-events" ];
              Env = [
                "PORT=8080"
                "SSL_CERT_FILE=${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt"
              ];
              ExposedPorts."8080/tcp" = { };
            };
          };
        };

        devShells.default = pkgs.mkShell {
          name = "haskell-events";
          inputsFrom = [ config.haskellProjects.default.outputs.devShell ];
          nativeBuildInputs = with pkgs; [
            tailwindcss_4 # standalone CLI, no Node
            just
            curl
            skopeo # push the image to Scaleway Container Registry
            scaleway-cli # scw CLI for Scaleway API
            postgresql # psql client + server for local test database
            nodejs_22 # for Playwright testing
            nixpkgs-fmt
          ];
          # Playwright browsers path
          shellHook = ''
            export PLAYWRIGHT_BROWSERS_PATH="$PWD/.playwright-browsers"
          '';
        };
      };
    };
}
