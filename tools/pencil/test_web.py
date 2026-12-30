#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Unit tests for tools/pencil/web/app.js schema handling and empty-state rendering."""

from __future__ import annotations

import json
import re
import shutil
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent / "web"

NODE_HARNESS = r"""
const fs = require('fs');
const vm = require('vm');
const appPath = process.argv[1];
const src = fs.readFileSync(appPath, 'utf8');

function makeEl(tag) {
  return {
    tagName: String(tag || 'DIV').toUpperCase(),
    textContent: '',
    innerHTML: '',
    value: '',
    checked: false,
    dataset: {},
    style: {},
    children: [],
    classList: { toggle() {}, add() {}, remove() {} },
    addEventListener() {},
    setAttribute() {},
    getBoundingClientRect() { return { left: 0, top: 0, width: 800, height: 600 }; },
    appendChild(c) { this.children.push(c); return c; },
    get lastElementChild() { return this.children[this.children.length - 1] || makeEl('td'); },
    querySelector() { return makeEl('div'); },
  };
}

const byId = new Map();
function getEl(sel) {
  const key = sel.startsWith('#') ? sel.slice(1) : sel;
  if (!byId.has(key)) byId.set(key, makeEl('div'));
  return byId.get(key);
}

const ctx = {
  console,
  Map, Set, Array, Object, Number, Math, String, Boolean, JSON, BigInt, Uint8Array, Promise,
  URLSearchParams,
  atob: (s) => Buffer.from(s, 'base64').toString('binary'),
  localStorage: { getItem: () => null, setItem() {} },
  location: { search: '', hash: '', pathname: '/manual/pencil/' },
  window: { addEventListener() {}, matchMedia: () => ({ matches: false }) },
  document: {
    documentElement: { setAttribute() {}, getAttribute: () => 'dark' },
    activeElement: { tagName: 'BODY' },
    querySelector: getEl,
    querySelectorAll: () => [],
    createElement: makeEl,
    createElementNS: (_ns, tag) => makeEl(tag),
  },
  fetch: async () => ({ ok: false }),
};

// Strip the trailing auto-boot line so we can invoke helpers directly.
const stripped = src.replace(/\nmain\(\)\.catch\([\s\S]*?\);\s*$/, '\n');
const sandbox = vm.createContext(ctx);
vm.runInContext(stripped, sandbox, { filename: appPath });

const out = vm.runInContext(`(() => {
  const intKit = normalizeKitGraph({ kit: 'ps3', mode: 'hle', files: 84, nodes: [], links: [] });
  const arrKit = normalizeKitGraph({ kit: 'ps3', mode: 'hle', files: ['a.lisp', 'b.lisp'], nodes: [], links: [] });
  const zeroKit = normalizeKitGraph({ kit: 'ps3', mode: 'hle', files: 0, nodes: [], links: [] });

  state.graph = intKit;
  renderGraph(false);
  const metricsInt = document.querySelector('#graph-metrics').textContent;

  state.graph = arrKit;
  renderGraph(false);
  const metricsArr = document.querySelector('#graph-metrics').textContent;

  state.graph = zeroKit;
  renderGraph(false);
  const metricsZero = document.querySelector('#graph-metrics').textContent;

  state.presenters = [];
  state.instructionPaths = [];
  state.follows = [];
  state.kits = [{ kit: 'ps3', mode: 'hle' }, { kit: 'n64', mode: 'hle' }];
  state.kitCache = new Map([['ps3', intKit]]);
  state.audit = [{ certainty: 'to_be_checked', area: 'Loose in this kit', code: 'LOOSE_IN_KIT', kit: 'ps3', targetId: 'loose:a', targetLabel: 'src/core/a.lisp', message: 'msg' }];
  renderAudit();
  const auditRowHtml = document.querySelector('#audit-tbody').children.map((c) => c.innerHTML).join('\\n');
  const auditKpiHtml = document.querySelector('#audit-kpis').innerHTML;
  renderPresenters();
  renderInstructionPaths();
  const emptyPres = document.querySelector('#presenters-grid').children.map((c) => c.innerHTML).join('\\n');
  const emptyPaths = document.querySelector('#paths-tbody').children.map((c) => c.innerHTML).join('\\n');

  // Direct 1-hop hover trace: A -> B -> C highlights A->B on hover of A, dimming B->C
  const mkNode = (id) => {
    const cls = new Set();
    return { dataset: { id }, classList: { toggle(k, on) { if (on) cls.add(k); else cls.delete(k); }, remove(...ks) { ks.forEach((k) => cls.delete(k)); }, has(k) { return cls.has(k); } } };
  };
  const mkWire = (from, to) => {
    const cls = new Set();
    return { dataset: { from, to }, classList: { toggle(k, on) { if (on) cls.add(k); else cls.delete(k); }, remove(...ks) { ks.forEach((k) => cls.delete(k)); }, has(k) { return cls.has(k); } } };
  };
  const nA = mkNode('a'), nB = mkNode('b'), nC = mkNode('c');
  const wAB = mkWire('a', 'b'), wBC = mkWire('b', 'c');
  const origQSA = document.querySelectorAll;
  document.querySelectorAll = (sel) => (sel === '#layer-nodes .node-group' ? [nA, nB, nC] : sel === '#layer-edges .wire' ? [wAB, wBC] : []);
  state.layout.edges = [{ from: 'a', to: 'b' }, { from: 'b', to: 'c' }];
  highlightTrace('a');
  document.querySelectorAll = origQSA;

  // GPU CSS transform on #graph-svg (no SVG attribute churn) + viewport-aligned layout orientation
  window.innerWidth = 1080; window.innerHeight = 800;
  state.wrapRect = { left: 0, top: 0, width: 650, height: 800 }; // narrow canvas with desktop inspector open
  const sampleNodes = [
    { id: 'n1', layer: 'console', label: 'CPU' },
    { id: 'n2', layer: 'own', label: 'Main' },
  ];
  const deskLayout = computeLayout(sampleNodes);
  window.innerWidth = 390; window.innerHeight = 844;
  state.wrapRect = { left: 0, top: 0, width: 390, height: 700 };
  const phoneLayout = computeLayout(sampleNodes);
  state.layout = { nodes: phoneLayout.positions, edges: [], orientation: phoneLayout.orientation, width: phoneLayout.width, height: phoneLayout.height };
  const origRect = document.querySelector('#graph-canvas-wrap').getBoundingClientRect;
  document.querySelector('#graph-canvas-wrap').getBoundingClientRect = () => ({ left: 0, top: 0, width: 390, height: 700 });
  fitGraph();
  document.querySelector('#graph-canvas-wrap').getBoundingClientRect = origRect;
  const svgTransform = document.querySelector('#graph-svg').style.transform || '';
  const phoneZoom = state.transform.k;

  return {
    intFileCount: intKit.fileCount,
    arrFileCount: arrKit.fileCount,
    zeroFileCount: zeroKit.fileCount,
    metricsInt,
    metricsArr,
    metricsZero,
    emptyPres,
    emptyPaths,
    auditRowHtml,
    auditKpiHtml,
    defaultFromReal: pickDefaultKit([{ kit: '2600' }, { kit: 'gba' }, { kit: 'n64' }]),
    defaultFromSample: pickDefaultKit([{ kit: 'example-a' }]),
    traceOneHop: {
      abHi: wAB.classList.has('highlighted'),
      bcDim: wBC.classList.has('dimmed'),
      cDim: nC.classList.has('dimmed'),
    },
    deskOrient: deskLayout.orientation,
    phoneOrient: phoneLayout.orientation,
    svgTransform,
    phoneZoom,
  };
})()`, sandbox);

console.log(JSON.stringify(out));
"""


def main() -> int:
    app_js = ROOT / "app.js"
    styles_css = ROOT / "styles.css"
    index_html = ROOT / "index.html"
    errors: list[str] = []

    app_bytes = app_js.stat().st_size
    if app_bytes > 65536:
        errors.append(f"app.js is {app_bytes} bytes (> 65536 cap)")
    css_bytes = styles_css.stat().st_size
    if css_bytes > 32768:
        errors.append(f"styles.css is {css_bytes} bytes (> 32768 cap)")
    html_bytes = index_html.stat().st_size
    if html_bytes > 16384:
        errors.append(f"index.html is {html_bytes} bytes (> 16384 cap)")

    html = index_html.read_text(encoding="utf-8")
    if re.search(r"<style\b|style\s*=|<script(?![^>]*\bsrc=)", html, re.IGNORECASE):
        errors.append("index.html contains inline style or inline script")
    css = styles_css.read_text(encoding="utf-8")
    if "white-space: nowrap" not in css or "@media (max-width: 1320px)" not in css:
        errors.append("styles.css missing nowrap / 1320px compact topbar breakpoint")

    node = shutil.which("node")
    if not node:
        print("tools_pencil_web: skipped (node not found)")
        return 77

    proc = subprocess.run(
        [node, "-e", NODE_HARNESS, str(app_js)],
        capture_output=True,
        text=True,
        check=False,
    )
    if proc.returncode != 0:
        errors.append(f"node harness failed ({proc.returncode}): {proc.stderr.strip()}")
    else:
        got = json.loads(proc.stdout)
        if got.get("intFileCount") != 84 or "· 84 files" not in got["metricsInt"]:
            errors.append(f"integer files not rendered: {got['metricsInt']!r}")
        if got.get("arrFileCount") != 2 or "· 2 files" not in got["metricsArr"]:
            errors.append(f"array files not rendered: {got['metricsArr']!r}")
        if got.get("zeroFileCount") != 0 or "files" in got["metricsZero"]:
            errors.append(f"zero files should be omitted: {got['metricsZero']!r}")
        if "Not known yet" not in got["emptyPres"]:
            errors.append(f"empty presenters missing placeholder: {got['emptyPres']!r}")
        if "Not known yet" not in got["emptyPaths"]:
            errors.append(f"empty instruction_paths missing placeholder: {got['emptyPaths']!r}")
        for cls in ('col-status', 'col-cat', 'col-target', 'col-finding', 'col-actions'):
            if cls not in (got.get("auditRowHtml") or ""):
                errors.append(f"audit row missing {cls} cell class")
        if 'kpi-sep' not in (got.get("auditKpiHtml") or ""):
            errors.append(f"audit KPI missing tight kpi-sep divider: {got.get('auditKpiHtml')!r}")
        if got.get("defaultFromReal") != "n64":
            errors.append(f"default kit expected n64, got {got.get('defaultFromReal')!r}")
        if got.get("defaultFromSample") != "example-a":
            errors.append(f"sample fallback expected example-a, got {got.get('defaultFromSample')!r}")
        tr = got.get("traceOneHop") or {}
        if not (tr.get("abHi") and tr.get("bcDim") and tr.get("cDim")):
            errors.append(f"hover trace should keep 1-hop direct wires only: {tr!r}")
        if got.get("deskOrient") != "horizontal" or got.get("phoneOrient") != "vertical":
            errors.append(f"layout orientation mismatch: desk={got.get('deskOrient')!r} phone={got.get('phoneOrient')!r}")
        if "translate3d(" not in (got.get("svgTransform") or ""):
            errors.append(f"expected GPU translate3d transform on #graph-svg, got {got.get('svgTransform')!r}")
        if (got.get("phoneZoom") or 0) < 0.5:
            errors.append(f"phone fit zoom too small: {got.get('phoneZoom')!r}")

    if errors:
        raise SystemExit("test_web: " + "; ".join(errors))
    print("test_web: ok")
    return 0


if __name__ == "__main__":
    sys.exit(main())
