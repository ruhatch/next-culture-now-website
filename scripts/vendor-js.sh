#!/usr/bin/env bash
# Re-vendor pinned htmx and _hyperscript into static/ (run, review diff, commit).
set -euo pipefail
HTMX_VERSION=2.0.4
HYPERSCRIPT_VERSION=0.9.14   # note: the _hyperscript git tag has no "v" prefix
mkdir -p static
curl -fsSL "https://raw.githubusercontent.com/bigskysoftware/htmx/v${HTMX_VERSION}/dist/htmx.min.js" -o static/htmx.min.js
curl -fsSL "https://raw.githubusercontent.com/bigskysoftware/_hyperscript/${HYPERSCRIPT_VERSION}/dist/_hyperscript.min.js" -o static/hyperscript.min.js
sha256sum static/*.min.js
