<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# tools/pencil/web: Pencil static wiring map and audit viewer

Static HTML, CSS, and ES module front end for Pencil, with zero build step and zero external packages.

## Local use

Serve this folder with any static HTTP server:

```sh
python3 -m http.server 8080 --directory tools/pencil/web
```

Then open `http://localhost:8080/`.

Without generated data, Pencil loads the bundled hand-written `sample.json` (which matches the kit and
`follow-*.json` schemas documented in `tools/pencil/README.md`, including a live base64 WebAssembly `add`
module). When `tools/pencil` writes generated JSON under `data/` (`data/index.json`, per-kit
`data/<kit>.json`, `data/follow-*.json`, and optional `data/audit.json`), Pencil loads those files
automatically and computes cross-kit loose comparisons across all loaded kits.

## Site integration

`scarletnx.github.io` copies `tools/pencil/web/` into `manual/pencil/` during `tools/build-site.sh` and
validates it with `tools/check-site.py` (no inline `<style>`, no `style="..."` attributes, no inline
`<script>`, and script/CSS size caps recorded in `MANUAL_CAPS`).
