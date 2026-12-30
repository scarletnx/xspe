/* SPDX-License-Identifier: GPL-3.0-or-later */
/* Pencil — Static Wiring Map & Audit Viewer (zero build step, zero packages) */

const LAYERS = [
  { key: 'console', label: 'Console', col: 0, colorVar: '--layer-machine-bd', bgVar: '--layer-machine-bg' },
  { key: 'own', label: 'Own / Machine', col: 1, colorVar: '--layer-isa-bd', bgVar: '--layer-isa-bg' },
  { key: 'shared', label: 'Shared / Core', col: 2, colorVar: '--layer-isel-bd', bgVar: '--layer-isel-bg' },
  { key: 'pc', label: 'Host / PC', col: 3, colorVar: '--layer-present-bd', bgVar: '--layer-present-bg' },
  { key: 'registered', label: 'Registered', col: 4, colorVar: '--layer-rec-bd', bgVar: '--layer-rec-bg' },
  { key: 'loose', label: 'Loose in kit', col: 5, colorVar: '--layer-tests-bd', bgVar: '--layer-tests-bg' },
];

const COL_HEADERS = ['Console', 'Own / Machine', 'Shared / Core', 'Host / PC', 'Registered', 'Loose in this kit'];
const SVG_NS = 'http://www.w3.org/2000/svg';

const state = {
  source: 'sample',
  commit: 'example',
  indexComplete: false,
  kits: [],
  kitCache: new Map(),
  crossLoose: new Map(), // file/id -> Set(kitId)
  presenters: [],
  audit: [],
  follows: [],
  activeFollowIdx: 0,
  wasmInstances: new Map(),
  instructionPaths: [],
  activeTab: 'graph',
  consoleId: 'ps3',
  mode: 'hle',
  graph: null,
  graphSearch: '',
  onlyFindings: false,
  enabledLayers: new Set(['console', 'own', 'shared', 'pc', 'registered', 'loose']),
  selectedNodeId: null,
  transform: { x: 40, y: 40, k: 1 },
  layout: { nodes: new Map(), edges: [], width: 1200, height: 640 },
  auditSev: 'all',
  auditCat: 'all',
  auditSearch: '',
  showVariants: false,
  machineLayout: 'cards',
  machineSearch: '',
  machineMaker: '',
  machineKind: '',
  machineMode: '',
  pathsSearch: '',
  pathsKind: 'all',
  cmdkIndex: 0,
  cmdkItems: [],
};

const $ = (s) => document.querySelector(s);
const $$ = (s) => [...document.querySelectorAll(s)];

function el(tag, attrs = {}, text = null) {
  const n = document.createElement(tag);
  for (const [k, v] of Object.entries(attrs)) {
    if (k === 'class') n.className = v;
    else n.setAttribute(k, v);
  }
  if (text !== null) n.textContent = text;
  return n;
}

function svgEl(tag, attrs = {}) {
  const n = document.createElementNS(SVG_NS, tag);
  for (const [k, v] of Object.entries(attrs)) n.setAttribute(k, String(v));
  return n;
}

function esc(s) {
  return String(s ?? '')
    .replaceAll('&', '&amp;')
    .replaceAll('<', '&lt;')
    .replaceAll('>', '&gt;')
    .replaceAll('"', '&quot;');
}

function normalizeGroup(kind, group, isLoose, isReg) {
  if (isLoose || group === 'loose') return 'loose';
  if (isReg || group === 'registered') return 'registered';
  const g = String(group || kind || '').toLowerCase();
  if (g === 'console' || g === 'machine' || g === 'processor' || g === 'memory' || g === 'device') return 'console';
  if (g === 'own' || g === 'sys') return 'own';
  if (g === 'pc' || g === 'resolute' || g === 'host' || g === 'present') return 'pc';
  return 'shared';
}

function countKitFiles(files) {
  if (typeof files === 'number' && Number.isFinite(files) && files > 0) return Math.floor(files);
  return Array.isArray(files) ? files.length : 0;
}

function normalizeKitGraph(raw) {
  const looseSet = new Set(raw.loose || []);
  const regSet = new Set(raw.registered || []);
  const nodes = (raw.nodes || []).map((n) => {
    const loose = looseSet.has(n.id) || n.group === 'loose';
    const registered = regSet.has(n.id) || n.group === 'registered';
    return {
      id: n.id,
      layer: normalizeGroup(n.kind, n.group, loose, registered),
      group: n.group || n.kind || 'shared',
      kind: n.kind || 'file',
      label: n.label || n.id,
      subtitle: n.subtitle || (n.name ? `${n.name}${n.by ? ` via ${n.by}` : ''}` : n.file ? `${n.file}${n.line ? `:${n.line}` : ''}` : n.kind || ''),
      file: n.file || null,
      line: n.line ?? null,
      name: n.name || null,
      by: n.by ?? null,
      ownMacro: Boolean(n.own_macro),
      loose,
      registered,
    };
  });
  const edges = (raw.links || raw.edges || []).map((e, i) => {
    const how = e.how || e.kind || 'declared';
    const isLoose = looseSet.has(e.to) || looseSet.has(e.from);
    const kind = isLoose ? 'finding' : how === 'called' || how === 'active' ? 'active' : 'optional';
    return { id: `e${i + 1}`, from: e.from, to: e.to, how, n: e.n ?? 0, kind };
  });
  const layerCounts = { console: 0, own: 0, shared: 0, pc: 0, registered: 0, loose: 0 };
  for (const n of nodes) if (layerCounts[n.layer] !== undefined) layerCounts[n.layer]++;
  return {
    kit: raw.kit || 'ps3',
    title: raw.title || raw.name || raw.kit || 'ps3',
    mode: raw.mode || 'hle',
    commit: raw.commit || state.commit,
    files: raw.files ?? 0,
    fileCount: countKitFiles(raw.files),
    nodes,
    edges,
    loose: [...looseSet],
    registered: [...regSet],
    layerCounts,
  };
}

function rebuildCrossKitLoose() {
  state.crossLoose.clear();
  const kitsLoaded = [...state.kitCache.values()];
  for (const g of kitsLoaded) {
    for (const n of g.nodes) {
      if (!n.loose) continue;
      const key = n.file || n.id;
      if (!state.crossLoose.has(key)) state.crossLoose.set(key, new Set());
      state.crossLoose.get(key).add(g.kit);
    }
  }
  const derived = [];
  const totalLoaded = kitsLoaded.length;
  const totalIndexed = state.kits.length || totalLoaded;
  const allIndexedLoaded = state.indexComplete && totalIndexed > 0 && totalLoaded >= totalIndexed;
  for (const g of kitsLoaded) {
    for (const n of g.nodes) {
      if (!n.loose) continue;
      const key = n.file || n.id;
      const hits = state.crossLoose.get(key)?.size || 1;
      const inAll = allIndexedLoaded && hits === totalIndexed;
      const cert = !n.ownMacro && inAll ? 'certain' : 'to_be_checked';
      const looked = `${totalLoaded} of ${totalIndexed} kits looked at`;
      const note = n.ownMacro
        ? `Nothing in this kit (${g.kit}) calls it, and it calls a macro of its own as it loads (own_macro). It may still be in use (${looked}).`
        : inAll
          ? `Nothing in any kit (${hits}/${totalIndexed}, complete index) calls it. Loaded is not the same as used in a game; tests may still use it.`
          : `Nothing in this kit (${g.kit}) calls it (${hits} of ${totalLoaded} loaded; ${looked}). Another console's kit or tests may use the file.`;
      derived.push({
        id: `L-${g.kit}-${n.id}`,
        certainty: cert,
        area: inAll ? 'Loose across every kit' : 'Loose in this kit',
        code: n.ownMacro ? 'LOOSE_OWN_MACRO' : inAll ? 'LOOSE_ALL_KITS' : 'LOOSE_IN_KIT',
        targetId: n.id,
        targetLabel: n.file || n.label,
        kit: g.kit,
        file: n.file,
        line: n.line,
        message: note,
      });
    }
    for (const n of g.nodes) {
      if (!n.registered) continue;
      derived.push({
        id: `R-${g.kit}-${n.id}`,
        certainty: 'to_be_checked',
        area: 'Registered at load',
        code: 'REGISTERED_LOAD',
        targetId: n.id,
        targetLabel: n.file || n.label,
        kit: g.kit,
        file: n.file,
        line: n.line,
        message: n.by
          ? `Registers ${n.name || 'a function'} through ${n.by} as the file loads.`
          : `Runs ${n.name || 'a function'} directly as the file loads.`,
      });
    }
  }
  state.audit = [...derived, ...state.extraAudit];
  $('#badge-audit').textContent = String(state.audit.length);
  renderAudit();
}

async function fetchJson(url) {
  const r = await fetch(url);
  if (!r.ok) return null;
  return r.json();
}

function normalizeFollow(f) {
  if (!f) return null;
  const steps = (f.steps || []).map((s) => ({
    title: s.title || s.stage || 'Step',
    text: Array.isArray(s.text) ? s.text : s.detail ? [s.detail] : [],
    file: s.file || null,
    line: s.line ?? null,
  }));
  return {
    instruction: f.instruction || f.insn || 'add',
    guest: f.guest || 'isa.ppc::ppu',
    host: f.host || 'wasm',
    commit: f.commit || state.commit,
    steps,
    wasm: f.wasm || null,
  };
}

async function loadDataset() {
  state.extraAudit = [];
  const [index, sample] = await Promise.all([
    fetchJson('data/index.json').catch(() => null),
    fetchJson('sample.json').catch(() => null),
  ]);
  if (index && Array.isArray(index.kits)) {
    state.source = 'generated';
    state.commit = index.commit || 'main';
    state.indexComplete = Boolean(index.complete);
    state.kits = index.kits;
    state.presenters = index.presenters || [];
    state.instructionPaths = index.instruction_paths || [];
    const audit = await fetchJson('data/audit.json').catch(() => null);
    state.extraAudit = Array.isArray(audit) ? audit : audit?.findings || index.audit || [];
    const follows = [];
    if (Array.isArray(index.follows)) {
      for (const entry of index.follows) {
        const raw = typeof entry === 'string' ? await fetchJson(entry).catch(() => null) : entry;
        if (raw) follows.push(normalizeFollow(raw));
      }
    } else {
      for (const cand of ['data/follow-wasm.json', 'data/follow-x86.json', 'data/follow-a64.json', 'data/paths.json']) {
        const raw = await fetchJson(cand).catch(() => null);
        if (raw && raw.steps) follows.push(normalizeFollow(raw));
      }
    }
    state.follows = follows;
  } else {
    if (!sample) throw new Error('Could not load data/index.json or sample.json');
    state.source = 'sample';
    state.commit = sample.commit || 'example';
    state.indexComplete = false;
    state.kits = sample.kits || [];
    for (const k of state.kits) {
      if (k.nodes) state.kitCache.set(`${k.kit}:${k.mode || 'hle'}`, normalizeKitGraph(k));
    }
    state.presenters = sample.presenters || [];
    state.extraAudit = sample.audit || [];
    state.follows = (sample.follows || (sample.instruction_trace ? [sample.instruction_trace] : [])).map(normalizeFollow).filter(Boolean);
    state.instructionPaths = sample.instruction_paths || [];
  }

  const isSample = state.source === 'sample';
  $('#source-label').textContent = isSample ? 'example data' : state.source;
  $('#commit-hash').textContent = state.commit;
  $('#sample-banner').classList.toggle('hidden', !isSample);
  const dot = $('#repo-pill .status-dot');
  if (dot) dot.classList.toggle('sample', isSample);
  $('#badge-machines').textContent = String(countAllMachines());
  $('#badge-presenters').textContent = state.presenters.length ? String(state.presenters.length) : '—';

  populateConsoleSelect();
  populateMachineFilters();
  rebuildCrossKitLoose();
  renderMachines();
  renderPresenters();
  renderInstructionPaths();
  initWasmModules().then(() => renderInstructionTrace());
}

function countAllMachines() {
  let n = 0;
  for (const k of state.kits) {
    n += 1;
    if (Array.isArray(k.boards) && k.boards.length > 1) n += k.boards.length - 1;
  }
  return n;
}

function decodeBase64(b64) {
  const bin = atob(b64);
  const bytes = new Uint8Array(bin.length);
  for (let i = 0; i < bin.length; i++) bytes[i] = bin.charCodeAt(i);
  return bytes;
}

async function initWasmModules() {
  if (typeof WebAssembly === 'undefined') return;
  for (let i = 0; i < state.follows.length; i++) {
    const f = state.follows[i];
    if (!f?.wasm?.base64) continue;
    try {
      const bytes = decodeBase64(f.wasm.base64);
      const { instance } = await WebAssembly.instantiate(bytes, {});
      const fn = instance.exports[f.wasm.export || 'f'];
      if (typeof fn === 'function') state.wasmInstances.set(i, fn);
    } catch {
      // keep static steps if Wasm fails to instantiate
    }
  }
}

function setTheme(theme) {
  document.documentElement.setAttribute('data-theme', theme);
  try { localStorage.setItem('pencil-theme', theme); } catch {}
  $$('.theme-btn').forEach((b) => b.classList.toggle('active', b.dataset.theme === theme));
}

function initTheme() {
  const qs = new URLSearchParams(location.search).get('theme');
  let saved = qs;
  if (!saved) {
    try { saved = localStorage.getItem('pencil-theme'); } catch {}
  }
  const sysDark = typeof window.matchMedia === 'function' && window.matchMedia('(prefers-color-scheme: dark)').matches;
  const fallback = sysDark ? 'dusk' : 'day';
  setTheme(['paper', 'day', 'dusk'].includes(saved) ? saved : fallback);
  $$('.theme-btn').forEach((b) => b.addEventListener('click', () => setTheme(b.dataset.theme)));
}

function switchTab(tab) {
  state.activeTab = tab;
  $$('.nav-tab').forEach((b) => {
    const on = b.dataset.tab === tab;
    b.classList.toggle('active', on);
    b.setAttribute('aria-selected', on ? 'true' : 'false');
  });
  $$('.view').forEach((v) => v.classList.toggle('active', v.id === `view-${tab}`));
  if (tab === 'graph') requestAnimationFrame(() => fitGraph());
}

function populateConsoleSelect() {
  const sel = $('#console-select');
  sel.innerHTML = '';
  const groups = new Map();
  for (const k of state.kits) {
    const maker = k.maker || 'Consoles';
    if (!groups.has(maker)) groups.set(maker, []);
    groups.get(maker).push(k);
  }
  for (const maker of [...groups.keys()].sort((a, b) => a.localeCompare(b))) {
    const og = el('optgroup', { label: maker });
    for (const k of groups.get(maker)) {
      const opt = el('option', { value: k.kit }, `${k.kit} — ${k.title || k.name || k.kit}`);
      if (k.kit === state.consoleId) opt.selected = true;
      og.appendChild(opt);
    }
    sel.appendChild(og);
  }
}

function requestedKitFromUrl() {
  const qs = new URLSearchParams(location.search);
  const qKit = (qs.get('kit') || '').trim();
  const qMode = (qs.get('mode') || '').trim() || null;
  if (qKit) return { kit: qKit, mode: qMode };
  const rawHash = decodeURIComponent(location.hash.replace(/^#/, '')).trim();
  if (!rawHash) return { kit: null, mode: qMode };
  const [hKit, hMode] = rawHash.split(':');
  return { kit: hKit || null, mode: hMode || qMode };
}

function initSiteLink() {
  const link = $('#site-home');
  if (link && location.protocol !== 'file:') link.classList.remove('hidden');
}

async function loadKitGraph(kitId, mode = null, syncUrl = true) {
  const kitMeta = state.kits.find((k) => k.kit === kitId) || state.kits[0];
  if (!kitMeta) return;
  const chosenMode = mode || kitMeta.mode || (kitMeta.modes && kitMeta.modes[0]) || 'hle';
  state.consoleId = kitMeta.kit;
  state.mode = chosenMode;
  $('#console-select').value = kitMeta.kit;
  if (syncUrl && location.protocol !== 'file:' && typeof history.replaceState === 'function') {
    const targetHash = `#${encodeURIComponent(kitMeta.kit)}`;
    if (location.hash !== targetHash) history.replaceState(null, '', `${location.pathname}${location.search}${targetHash}`);
  }

  const key = `${kitMeta.kit}:${chosenMode}`;
  let graph = state.kitCache.get(key);
  if (!graph) {
    const file = kitMeta.file || `data/${kitMeta.kit}.${chosenMode}.json`;
    const raw = (await fetchJson(file).catch(() => null)) || (await fetchJson(`data/${kitMeta.kit}.json`).catch(() => null));
    if (raw) {
      graph = normalizeKitGraph(raw);
      state.kitCache.set(key, graph);
      rebuildCrossKitLoose();
    } else if (kitMeta.nodes) {
      graph = normalizeKitGraph(kitMeta);
      state.kitCache.set(key, graph);
      rebuildCrossKitLoose();
    }
  }
  if (!graph) return;
  state.graph = graph;

  const mp = $('#mode-pills');
  mp.innerHTML = '';
  for (const m of kitMeta.modes || [chosenMode]) {
    const b = el('button', { class: `seg-btn${m === chosenMode ? ' active' : ''}` }, m);
    b.addEventListener('click', () => loadKitGraph(kitMeta.kit, m));
    mp.appendChild(b);
  }

  renderLayerChips();
  renderGraph(true);
}

function renderLayerChips() {
  const wrap = $('#layer-chips');
  wrap.innerHTML = '';
  const counts = state.graph?.layerCounts || {};
  for (const layer of LAYERS) {
    const on = state.enabledLayers.has(layer.key);
    const chip = el('button', { class: `layer-chip${on ? ' on' : ''}`, type: 'button' });
    const sw = el('span', { class: 'layer-swatch' });
    sw.style.background = `var(${layer.colorVar})`;
    chip.appendChild(sw);
    chip.appendChild(el('span', {}, layer.label));
    chip.appendChild(el('span', { class: 'count' }, String(counts[layer.key] ?? 0)));
    chip.addEventListener('click', () => {
      if (state.enabledLayers.has(layer.key)) state.enabledLayers.delete(layer.key);
      else state.enabledLayers.add(layer.key);
      renderLayerChips();
      renderGraph(true);
    });
    wrap.appendChild(chip);
  }
}

function getFilteredGraph() {
  const g = state.graph;
  if (!g) return { nodes: [], edges: [] };
  const q = state.graphSearch.trim().toLowerCase();
  const visible = new Set();
  for (const n of g.nodes) {
    if (!state.enabledLayers.has(n.layer)) continue;
    if (state.onlyFindings && !n.loose && !n.registered && n.layer !== 'console') continue;
    if (q && !`${n.id} ${n.label} ${n.subtitle || ''} ${n.file || ''} ${n.name || ''}`.toLowerCase().includes(q)) continue;
    visible.add(n.id);
  }
  const nodes = g.nodes.filter((n) => visible.has(n.id));
  const edges = g.edges.filter((e) => visible.has(e.from) && visible.has(e.to));
  return { nodes, edges };
}

function computeLayout(nodes) {
  const buckets = new Map();
  const lmap = new Map(LAYERS.map((l) => [l.key, l]));
  for (const n of nodes) {
    const col = lmap.get(n.layer)?.col ?? 0;
    if (!buckets.has(col)) buckets.set(col, []);
    buckets.get(col).push(n);
  }
  const cols = [...buckets.keys()].sort((a, b) => a - b);
  const W = 200, H = 46, GX = 86, GY = 14, PX = 36, PT = 54, PB = 36;
  let maxH = 340;
  for (const c of cols) {
    const list = buckets.get(c);
    maxH = Math.max(maxH, list.length * H + Math.max(0, list.length - 1) * GY);
  }
  const positions = new Map();
  const columns = [];
  cols.forEach((c, idx) => {
    const list = buckets.get(c).sort((a, b) => a.label.localeCompare(b.label));
    const x = PX + idx * (W + GX);
    const ch = list.length * H + Math.max(0, list.length - 1) * GY;
    const sy = PT + Math.round((maxH - ch) / 2);
    columns.push({ title: COL_HEADERS[c] || 'Layer', count: list.length, x: x - 12, y: 14, w: W + 24, h: maxH + PT + 10 });
    list.forEach((n, r) => positions.set(n.id, { node: n, x, y: sy + r * (H + GY), w: W, h: H }));
  });
  return { positions, columns, width: Math.max(760, PX * 2 + cols.length * W + Math.max(0, cols.length - 1) * GX), height: maxH + PT + PB + 18 };
}

function truncate(s, max) {
  return s.length > max ? `${s.slice(0, max - 1)}…` : s;
}

function renderGraph(autoFit = false) {
  const { nodes, edges } = getFilteredGraph();
  const layout = computeLayout(nodes);
  state.layout = { nodes: layout.positions, edges, width: layout.width, height: layout.height };
  const fileCount = state.graph.fileCount ? ` · ${state.graph.fileCount} files` : '';
  $('#graph-metrics').textContent = `${nodes.length}/${state.graph.nodes.length} boxes · ${edges.length} wires · ${state.graph.loose.length} loose${fileCount} · mode=${state.mode}`;

  const colG = $('#layer-columns');
  const edgeG = $('#layer-edges');
  const nodeG = $('#layer-nodes');
  colG.innerHTML = '';
  edgeG.innerHTML = '';
  nodeG.innerHTML = '';

  for (const c of layout.columns) {
    colG.appendChild(svgEl('rect', { class: 'col-guide', x: c.x, y: c.y, width: c.w, height: c.h }));
    const t = svgEl('text', { class: 'col-header', x: c.x + 12, y: c.y + 22 });
    t.textContent = `${c.title} (${c.count})`;
    colG.appendChild(t);
  }

  for (const e of edges) {
    const a = layout.positions.get(e.from);
    const b = layout.positions.get(e.to);
    if (!a || !b) continue;
    const x1 = a.x + a.w, y1 = a.y + a.h / 2, x2 = b.x, y2 = b.y + b.h / 2;
    const dx = Math.max(36, Math.abs(x2 - x1) * 0.48);
    const marker = e.kind === 'finding' ? 'url(#arrow-finding)' : e.kind === 'active' ? 'url(#arrow-active)' : 'url(#arrow-optional)';
    edgeG.appendChild(svgEl('path', {
      class: `wire ${e.kind}`,
      d: `M ${x1} ${y1} C ${x1 + dx} ${y1}, ${x2 - dx} ${y2}, ${x2} ${y2}`,
      'data-from': e.from,
      'data-to': e.to,
      'marker-end': marker,
    }));
  }

  const lmap = new Map(LAYERS.map((l) => [l.key, l]));
  for (const pos of layout.positions.values()) {
    const { node, x, y, w, h } = pos;
    const lm = lmap.get(node.layer);
    const g = svgEl('g', {
      class: `node-group${state.selectedNodeId === node.id ? ' selected' : ''}`,
      transform: `translate(${x}, ${y})`,
      'data-id': node.id,
    });
    const rect = svgEl('rect', { class: 'node-rect', width: w, height: h, fill: `var(${lm.bgVar})`, stroke: `var(${lm.colorVar})` });
    if (node.loose) rect.setAttribute('stroke-dasharray', '4 3');
    g.appendChild(rect);
    const lbl = svgEl('text', { class: 'node-label', x: 11, y: 19 });
    lbl.textContent = truncate(node.label, 24);
    g.appendChild(lbl);
    const sub = svgEl('text', { class: 'node-sub', x: 11, y: 35 });
    sub.textContent = truncate(node.subtitle || node.kind, 29);
    g.appendChild(sub);
    if (node.loose) g.appendChild(svgEl('circle', { class: 'node-finding-dot', cx: w - 12, cy: 12, r: 4.5 }));

    g.addEventListener('mouseenter', () => highlightTrace(node.id));
    g.addEventListener('mouseleave', () => highlightTrace(state.selectedNodeId));
    g.addEventListener('click', (ev) => { ev.stopPropagation(); selectNode(node.id); });
    nodeG.appendChild(g);
  }

  if (autoFit) fitGraph();
  else applyTransform();
  renderMinimap();
}

function highlightTrace(startId) {
  const nodeEls = $$('#layer-nodes .node-group');
  const wireEls = $$('#layer-edges .wire');
  const edgeG = $('#layer-edges');
  if (!startId) {
    nodeEls.forEach((n) => n.classList.remove('dimmed'));
    wireEls.forEach((w) => w.classList.remove('dimmed', 'highlighted'));
    return;
  }
  const edges = state.layout.edges || [];
  const keepN = new Set([startId]);
  const keepE = new Set();
  for (const e of edges) {
    if (e.from !== startId && e.to !== startId) continue;
    keepE.add(`${e.from}->${e.to}`);
    keepN.add(e.from);
    keepN.add(e.to);
  }
  nodeEls.forEach((n) => n.classList.toggle('dimmed', !keepN.has(n.dataset.id)));
  wireEls.forEach((w) => {
    const hit = keepE.has(`${w.dataset.from}->${w.dataset.to}`);
    w.classList.toggle('highlighted', hit);
    w.classList.toggle('dimmed', !hit);
    if (hit && edgeG) edgeG.appendChild(w);
  });
}

function applyTransform() {
  const { x, y, k } = state.transform;
  $('#graph-viewport').setAttribute('transform', `translate(${x.toFixed(1)}, ${y.toFixed(1)}) scale(${k.toFixed(4)})`);
  $('#zoom-label').textContent = `${Math.round(k * 100)}%`;
  renderMinimapViewport();
}

function fitGraph() {
  const rect = $('#graph-canvas-wrap').getBoundingClientRect();
  if (!rect.width || !rect.height) return;
  const availW = Math.max(320, rect.width - 216);
  const availH = Math.max(240, rect.height - 80);
  const k = Math.max(0.25, Math.min(1.22, Math.min(availW / state.layout.width, availH / state.layout.height)));
  state.transform = {
    k,
    x: 28 + (availW - state.layout.width * k) / 2,
    y: 24 + (availH - state.layout.height * k) / 2,
  };
  applyTransform();
}

function zoomAt(factor, clientX, clientY) {
  const rect = $('#graph-canvas-wrap').getBoundingClientRect();
  const cx = clientX !== undefined ? clientX - rect.left : rect.width / 2;
  const cy = clientY !== undefined ? clientY - rect.top : rect.height / 2;
  const oldK = state.transform.k;
  const newK = Math.max(0.2, Math.min(2.6, oldK * factor));
  const r = newK / oldK;
  state.transform = { k: newK, x: cx - (cx - state.transform.x) * r, y: cy - (cy - state.transform.y) * r };
  applyTransform();
}

function centerOnNode(id) {
  const pos = state.layout.nodes.get(id);
  if (!pos) return;
  const rect = $('#graph-canvas-wrap').getBoundingClientRect();
  const k = Math.max(state.transform.k, 0.95);
  state.transform = { k, x: rect.width / 2 - (pos.x + pos.w / 2) * k, y: rect.height / 2 - (pos.y + pos.h / 2) * k };
  applyTransform();
}

function renderMinimap() {
  const svg = $('#minimap-svg');
  const w = state.layout.width || 1000, h = state.layout.height || 600;
  svg.setAttribute('viewBox', `0 0 ${w} ${h}`);
  svg.innerHTML = '';
  const lmap = new Map(LAYERS.map((l) => [l.key, l]));
  for (const pos of state.layout.nodes.values()) {
    svg.appendChild(svgEl('rect', { x: pos.x, y: pos.y, width: pos.w, height: pos.h, rx: 4, fill: `var(${lmap.get(pos.node.layer).colorVar})`, opacity: 0.72 }));
  }
  svg.appendChild(svgEl('rect', { id: 'minimap-vp', fill: 'var(--accent)', 'fill-opacity': 0.14, stroke: 'var(--accent)', 'stroke-width': Math.max(4, w / 120) }));
  renderMinimapViewport();
}

function renderMinimapViewport() {
  const vp = $('#minimap-vp');
  if (!vp) return;
  const rect = $('#graph-canvas-wrap').getBoundingClientRect();
  const { x, y, k } = state.transform;
  vp.setAttribute('x', (-x / k).toFixed(1));
  vp.setAttribute('y', (-y / k).toFixed(1));
  vp.setAttribute('width', (rect.width / k).toFixed(1));
  vp.setAttribute('height', (rect.height / k).toFixed(1));
}

function selectNode(id) {
  state.selectedNodeId = id;
  $$('#layer-nodes .node-group').forEach((g) => g.classList.toggle('selected', g.dataset.id === id));
  highlightTrace(id);
  const pos = state.layout.nodes.get(id);
  if (!pos) return;
  const node = pos.node;
  $('#inspector').classList.remove('closed');
  $('#insp-layer').textContent = node.group.toUpperCase();
  $('#insp-title').textContent = node.label;
  $('#insp-subtitle').textContent = node.subtitle || '';

  const edges = state.layout.edges || [];
  const up = edges.filter((e) => e.to === node.id);
  const down = edges.filter((e) => e.from === node.id);

  const body = $('#insp-body');
  body.innerHTML = '';

  if (node.loose) {
    const sec = el('div', { class: 'insp-section' });
    sec.appendChild(el('h3', {}, 'Loose in this kit'));
    const key = node.file || node.id;
    const kitsHere = state.crossLoose.get(key) ? [...state.crossLoose.get(key)] : [state.consoleId];
    const totalLoaded = state.kitCache.size;
    let text = 'Nothing in this kit calls it. Loaded is not the same as used in a game; another console kit or tests may use the file.';
    if (node.ownMacro) text += ' This file calls a macro of its own as it loads (own_macro) and may still be in use.';
    if (totalLoaded > 1) text += ` Loose in ${kitsHere.length}/${totalLoaded} loaded kits (${kitsHere.join(', ')}).`;
    sec.appendChild(el('div', { class: 'finding-card warn' }, text));
    body.appendChild(sec);
  }

  if (node.registered) {
    const sec = el('div', { class: 'insp-section' });
    sec.appendChild(el('h3', {}, 'Registered at load'));
    const msg = node.by
      ? `Hands ${node.name || 'a function'} to ${node.by} as the file loads.`
      : `Runs ${node.name || 'a function'} directly as the file loads.`;
    sec.appendChild(el('div', { class: 'finding-card' }, msg));
    body.appendChild(sec);
  }

  const sec = el('div', { class: 'insp-section' });
  sec.appendChild(el('h3', {}, 'Properties'));
  const kv = el('div', { class: 'kv-list' });
  const props = [
    ['id', node.id],
    ['kind', node.kind],
    ['group', node.group],
    ['file', node.file ? `${node.file}${node.line ? `:${node.line}` : ''}` : '—'],
    ['upstream', `${up.length} links`],
    ['downstream', `${down.length} links`],
  ];
  if (node.name) props.push(['function', node.name]);
  if (node.by) props.push(['registered by', node.by]);
  if (node.ownMacro) props.push(['own_macro', 'true']);
  for (const [k, v] of props) {
    kv.appendChild(el('div', { class: 'kv-key mono' }, k));
    kv.appendChild(el('div', { class: 'kv-val mono' }, v));
  }
  sec.appendChild(kv);
  body.appendChild(sec);

  if (up.length || down.length) {
    const nsec = el('div', { class: 'insp-section' });
    nsec.appendChild(el('h3', {}, 'Connected Links'));
    const chips = el('div', { class: 'neighbor-chips' });
    for (const e of up) {
      const b = el('button', { class: 'neighbor-chip' }, `← ${e.from} (${e.how}${e.n ? ` ×${e.n}` : ''})`);
      b.addEventListener('click', () => { selectNode(e.from); centerOnNode(e.from); });
      chips.appendChild(b);
    }
    for (const e of down) {
      const b = el('button', { class: 'neighbor-chip' }, `→ ${e.to} (${e.how}${e.n ? ` ×${e.n}` : ''})`);
      b.addEventListener('click', () => { selectNode(e.to); centerOnNode(e.to); });
      chips.appendChild(b);
    }
    nsec.appendChild(chips);
    body.appendChild(nsec);
  }
}

function closeInspector() {
  state.selectedNodeId = null;
  $('#inspector').classList.add('closed');
  $$('#layer-nodes .node-group').forEach((g) => g.classList.remove('selected'));
  highlightTrace(null);
}

/* ==================== AUDIT ==================== */
function renderAudit() {
  const certain = state.audit.filter((f) => (f.certainty || f.status) === 'certain').length;
  const check = state.audit.length - certain;
  const totalLoaded = state.kitCache.size;
  const totalIndexed = state.kits.length || totalLoaded;
  const allIndexedLoaded = state.indexComplete && totalIndexed > 0 && totalLoaded >= totalIndexed;
  const looseAll = allIndexedLoaded
    ? [...state.crossLoose.values()].filter((s) => s.size === totalIndexed).length
    : state.crossLoose.size;
  const kpis = [
    { label: 'Total Findings', value: state.audit.length, cls: '' },
    { label: 'Certain', value: certain, cls: certain ? 'warn' : 'ok' },
    { label: 'To Be Checked', value: check, cls: '' },
    { label: allIndexedLoaded ? `Loose in all ${totalIndexed} kits` : `Kits looked at`, value: allIndexedLoaded ? looseAll : `${totalLoaded} / ${totalIndexed}`, cls: allIndexedLoaded && looseAll ? 'warn' : '' },
  ];
  $('#audit-kpis').innerHTML = kpis
    .map((k) => `<div class="kpi-card"><div class="kpi-label">${esc(k.label)}</div><div class="kpi-value ${k.cls}">${k.value}</div></div>`)
    .join('');

  const sevWrap = $('#audit-sev-filters');
  sevWrap.innerHTML = '';
  for (const [k, label] of [['all', 'All'], ['certain', 'Certain'], ['to_be_checked', 'To be checked']]) {
    const b = el('button', { class: `filter-chip${state.auditSev === k ? ' active' : ''}` }, label);
    b.addEventListener('click', () => { state.auditSev = k; renderAudit(); });
    sevWrap.appendChild(b);
  }

  const cats = ['all', ...new Set(state.audit.map((f) => f.area || f.category || 'General'))];
  const catWrap = $('#audit-cat-filters');
  catWrap.innerHTML = '';
  for (const c of cats) {
    const b = el('button', { class: `filter-chip${state.auditCat === c ? ' active' : ''}` }, c === 'all' ? 'All areas' : c);
    b.addEventListener('click', () => { state.auditCat = c; renderAudit(); });
    catWrap.appendChild(b);
  }

  const q = state.auditSearch.trim().toLowerCase();
  const rows = state.audit.filter((f) => {
    const cert = f.certainty || f.status || 'to_be_checked';
    const area = f.area || f.category || 'General';
    if (state.auditSev !== 'all' && cert !== state.auditSev) return false;
    if (state.auditCat !== 'all' && area !== state.auditCat) return false;
    if (q && !`${f.code} ${f.targetLabel || f.targetId} ${f.message} ${f.file || ''} ${f.kit || ''}`.toLowerCase().includes(q)) return false;
    return true;
  });

  const tbody = $('#audit-tbody');
  tbody.innerHTML = '';
  for (const f of rows) {
    const cert = f.certainty || f.status || 'to_be_checked';
    const tr = el('tr');
    tr.innerHTML = `
      <td><span class="sev-badge ${esc(cert)}">${cert === 'certain' ? 'certain' : 'to be checked'}</span></td>
      <td class="muted">${esc(f.area || f.category || 'General')}</td>
      <td class="mono">${esc(f.targetLabel || f.targetId)}</td>
      <td><div class="strong mono">${esc(f.code)}${f.kit ? ` · ${esc(f.kit)}` : ''}</div><div class="muted">${esc(f.message)}</div></td>
      <td></td>
    `;
    const btn = el('button', { class: 'btn-secondary' }, 'Locate');
    btn.addEventListener('click', async () => {
      switchTab('graph');
      await loadKitGraph(f.kit || 'ps3');
      if (state.layout.nodes.has(f.targetId)) {
        selectNode(f.targetId);
        centerOnNode(f.targetId);
      }
    });
    tr.lastElementChild.appendChild(btn);
    tbody.appendChild(tr);
  }
}

/* ==================== MACHINES ==================== */
function populateMachineFilters() {
  const makers = [...new Set(state.kits.map((m) => m.maker || 'Other'))].sort();
  const kinds = [...new Set(state.kits.map((m) => m.kind || 'other'))].sort();
  $('#machine-maker-filter').innerHTML = '<option value="">All makers</option>' + makers.map((m) => `<option value="${esc(m)}">${esc(m)}</option>`).join('');
  $('#machine-kind-filter').innerHTML = '<option value="">All kinds</option>' + kinds.map((k) => `<option value="${esc(k)}">${esc(k)}</option>`).join('');
}

function renderMachines() {
  const q = state.machineSearch.trim().toLowerCase();
  const flat = [];
  for (const m of state.kits) {
    const label = m.title || m.name || m.kit;
    flat.push({ ...m, displayName: label, isBoard: false });
    if (state.showVariants && Array.isArray(m.boards) && m.boards.length > 1) {
      for (const b of m.boards) {
        flat.push({ ...m, kit: `${m.kit}/${b}`, parentKit: m.kit, displayName: `${label} (${b})`, isBoard: true });
      }
    }
  }
  const list = flat.filter((m) => {
    if (state.machineMaker && (m.maker || 'Other') !== state.machineMaker) return false;
    if (state.machineKind && (m.kind || 'other') !== state.machineKind) return false;
    if (state.machineMode && !(m.modes || [m.mode]).includes(state.machineMode)) return false;
    if (q && !`${m.kit} ${m.displayName} ${m.maker || ''} ${(m.guests || []).join(' ')}`.toLowerCase().includes(q)) return false;
    return true;
  });
  $('#machines-count-label').textContent = `${list.length} shown (${countAllMachines()} total incl. boards)`;

  const box = $('#machines-content');
  box.innerHTML = '';
  const openKit = async (m) => { switchTab('graph'); await loadKitGraph(m.parentKit || m.kit); };

  if (state.machineLayout === 'table') {
    const card = el('div', { class: 'table-card' });
    const table = el('table', { class: 'data-table' });
    table.innerHTML = '<thead><tr><th>ID</th><th>Name</th><th>Maker</th><th>Guests</th><th>Boards</th><th>Modes</th><th></th></tr></thead><tbody></tbody>';
    const tb = table.querySelector('tbody');
    for (const m of list) {
      const tr = el('tr');
      tr.innerHTML = `
        <td class="mono strong">${esc(m.kit)}</td>
        <td>${esc(m.displayName)}</td>
        <td class="muted">${esc(m.maker || 'Other')}</td>
        <td><div class="pill-list">${(m.guests || []).map((g) => `<span class="mini-pill">${esc(g)}</span>`).join('')}</div></td>
        <td><div class="pill-list">${(m.boards || []).map((b) => `<span class="mini-pill">${esc(b)}</span>`).join('')}</div></td>
        <td><div class="pill-list">${(m.modes || [m.mode || 'hle']).map((md) => `<span class="mini-pill accent">${esc(md)}</span>`).join('')}</div></td>
        <td></td>
      `;
      const btn = el('button', { class: 'btn-secondary' }, 'Wiring →');
      btn.addEventListener('click', () => openKit(m));
      tr.lastElementChild.appendChild(btn);
      tb.appendChild(tr);
    }
    card.appendChild(table);
    box.appendChild(card);
    return;
  }

  const grid = el('div', { class: 'machines-grid' });
  for (const m of list) {
    const card = el('div', { class: 'machine-card' });
    card.innerHTML = `
      <div class="machine-card-head">
        <div>
          <div class="machine-title">${esc(m.displayName)}</div>
          <div class="machine-meta mono">${esc(m.kit)} · ${esc(m.maker || 'Other')} · ${esc(m.kind || 'other')}</div>
        </div>
        ${Array.isArray(m.boards) && m.boards.length > 1 && !m.isBoard ? `<span class="mini-pill accent">${m.boards.length} boards</span>` : ''}
      </div>
      <div class="pill-list">
        ${(m.guests || []).map((g) => `<span class="mini-pill">${esc(g)}</span>`).join('')}
        ${(m.rec || []).map((r) => `<span class="mini-pill ok">rec:${esc(r)}</span>`).join('')}
      </div>
      <div class="card-footer">
        <div class="pill-list">${(m.modes || [m.mode || 'hle']).map((md) => `<span class="mini-pill">${esc(md)}</span>`).join('')}</div>
      </div>
    `;
    const btn = el('button', { class: 'btn-primary' }, 'Wiring →');
    btn.addEventListener('click', () => openKit(m));
    card.querySelector('.card-footer').appendChild(btn);
    grid.appendChild(card);
  }
  box.appendChild(grid);
}

/* ==================== PRESENTERS ==================== */
function renderPresenters() {
  const grid = $('#presenters-grid');
  grid.innerHTML = '';
  if (!state.presenters.length) {
    const card = el('div', { class: 'presenter-card' });
    card.innerHTML = '<div class="muted">Not known yet: this data bundle has no presenter summary.</div>';
    grid.appendChild(card);
    return;
  }
  for (const p of state.presenters) {
    const shared = p.sharedCoreGfx || 0;
    const spec = p.presentSpecific || 0;
    const pct = Math.round((shared / Math.max(1, shared + spec)) * 100);
    const card = el('div', { class: 'presenter-card' });
    card.innerHTML = `
      <div class="presenter-head">
        <div>
          <div class="machine-title mono">${esc(p.id)}</div>
          <div class="machine-meta">${esc(p.label)}</div>
        </div>
        <span class="mini-pill accent">${esc(p.tier || 'gpu')}</span>
      </div>
      <div>
        <div class="ratio-labels muted mono"><span>core/gfx shared: ${shared}</span><span>presenter files: ${spec}</span></div>
        <div class="ratio-bar"><div class="ratio-shared"></div><div class="ratio-specific"></div></div>
      </div>
      <div class="pill-list">${(p.platforms || []).map((pl) => `<span class="mini-pill">${esc(pl)}</span>`).join('')}${(p.capabilities || []).map((c) => `<span class="mini-pill ok">${esc(c)}</span>`).join('')}</div>
      <div class="pill-list">${(p.resolutes || []).map((r) => `<span class="mini-pill accent">${esc(r)}</span>`).join('')}</div>
    `;
    card.querySelector('.ratio-shared').style.width = `${pct}%`;
    card.querySelector('.ratio-specific').style.width = `${100 - pct}%`;
    grid.appendChild(card);
  }
}

/* ==================== INSTRUCTION PATHS + FOLLOW-*.JSON + LIVE WASM ==================== */
function renderInstructionTrace() {
  const panel = $('#trace-panel');
  const f = state.follows[state.activeFollowIdx];
  if (!f) { panel.classList.add('hidden'); return; }
  panel.classList.remove('hidden');
  const wasmFn = state.wasmInstances.get(state.activeFollowIdx) || null;
  const tabsHtml = state.follows.length > 1
    ? `<div class="chip-group" id="follow-tabs">${state.follows.map((it, idx) =>
        `<button class="filter-chip${idx === state.activeFollowIdx ? ' active' : ''}" data-idx="${idx}">${esc(it.guest)} ${esc(it.instruction)} → ${esc(it.host)}</button>`
      ).join('')}</div>`
    : '';
  const wasmHtml = f.wasm
    ? `<div class="trace-wasm">
         <span class="strong small">Run <code>${esc(f.instruction)}</code> (${esc((f.wasm.params || []).join(', '))} → ${esc(f.wasm.result || 'i64')}):</span>
         <input id="wasm-a" class="trace-input" type="number" value="19">
         <span class="mono">+</span>
         <input id="wasm-b" class="trace-input" type="number" value="23">
         <span class="mono">=</span>
         <code id="wasm-out" class="mono">42</code>
         <span class="muted small">${wasmFn ? 'Executed by base64 WebAssembly module in this browser.' : 'WebAssembly unavailable; showing static steps.'}</span>
       </div>`
    : `<div class="trace-wasm"><span class="muted small">Published xspe plan steps for ${esc(f.host)} without registers or machine bytes.</span></div>`;

  panel.innerHTML = `
    <div class="trace-head">
      <div>
        <div class="machine-title">${esc(f.guest)} <code>${esc(f.instruction)}</code> → ${esc(f.host)}</div>
        <div class="machine-meta mono">commit ${esc(f.commit)} · ${f.steps.length} steps</div>
      </div>
      <span class="mini-pill ${wasmFn ? 'ok' : 'accent'}">${wasmFn ? 'Wasm live' : esc(f.host)}</span>
    </div>
    ${tabsHtml}
    <div class="trace-steps">
      ${f.steps.map((s, idx) => `
        <div class="trace-step">
          <div class="strong small">${idx + 1}. ${esc(s.title)}</div>
          <div class="mono small">${s.text.map((line) => esc(line)).join('<br>')}</div>
          ${s.file ? `<div class="muted small mono">${esc(s.file)}${s.line ? `:${esc(s.line)}` : ''}</div>` : ''}
        </div>
      `).join('')}
    </div>
    ${wasmHtml}
  `;

  $$('#follow-tabs .filter-chip').forEach((b) => b.addEventListener('click', () => {
    state.activeFollowIdx = Number(b.dataset.idx);
    renderInstructionTrace();
  }));

  if (f.wasm && wasmFn) {
    const recompute = () => {
      const a = BigInt(parseInt($('#wasm-a').value || '0', 10));
      const b = BigInt(parseInt($('#wasm-b').value || '0', 10));
      $('#wasm-out').textContent = String(wasmFn(a, b));
    };
    $('#wasm-a').addEventListener('input', recompute);
    $('#wasm-b').addEventListener('input', recompute);
    recompute();
  }
}

function renderInstructionPaths() {
  renderInstructionTrace();
  const wrap = $('#paths-kind-filters');
  wrap.innerHTML = '';
  for (const [k, label] of [['all', 'All ISAs'], ['cpu-guest+host', 'CPU Guest + Host'], ['cpu-guest', 'CPU Guest'], ['gpu', 'GPU']]) {
    const b = el('button', { class: `filter-chip${state.pathsKind === k ? ' active' : ''}` }, label);
    b.addEventListener('click', () => { state.pathsKind = k; renderInstructionPaths(); });
    wrap.appendChild(b);
  }
  const q = state.pathsSearch.trim().toLowerCase();
  const list = state.instructionPaths.filter((r) => {
    if (state.pathsKind !== 'all' && r.kind !== state.pathsKind) return false;
    if (q && !`${r.isa} ${(r.isel || []).join(' ')} ${(r.rec || []).join(' ')} ${(r.machines || []).join(' ')}`.toLowerCase().includes(q)) return false;
    return true;
  });
  const tb = $('#paths-tbody');
  tb.innerHTML = '';
  if (!state.instructionPaths.length) {
    const tr = el('tr');
    tr.innerHTML = '<td colspan="6" class="muted">Not known yet: this data bundle has no instruction path table.</td>';
    tb.appendChild(tr);
    return;
  }
  if (!list.length) {
    const tr = el('tr');
    tr.innerHTML = '<td colspan="6" class="muted">No instruction paths match the current filter.</td>';
    tb.appendChild(tr);
    return;
  }
  for (const r of list) {
    const tr = el('tr');
    tr.innerHTML = `
      <td class="mono strong">${esc(r.isa)}</td>
      <td><span class="mini-pill accent">${esc(r.kind)}</span></td>
      <td><div class="pill-list">${(r.isel || []).map((x) => `<span class="mini-pill">${esc(x)}</span>`).join('') || '<span class="muted">—</span>'}</div></td>
      <td><div class="pill-list">${(r.rec || []).map((x) => `<span class="mini-pill ok">${esc(x)}</span>`).join('') || '<span class="muted">—</span>'}</div></td>
      <td><div class="pill-list">${(r.models || []).map((x) => `<span class="mini-pill">${esc(x)}</span>`).join('') || '<span class="muted">—</span>'}</div></td>
      <td><div class="pill-list">${(r.machines || []).map((x) => `<span class="mini-pill">${esc(x)}</span>`).join('')}</div></td>
    `;
    tb.appendChild(tr);
  }
}

/* ==================== CMD+K & BOOT ==================== */
function openCmdK() {
  $('#cmdk-backdrop').classList.remove('hidden');
  const inp = $('#cmdk-input');
  inp.value = '';
  inp.focus();
  updateCmdK('');
}

function updateCmdK(query) {
  const q = query.trim().toLowerCase();
  const items = [];
  for (const k of state.kits) {
    const label = k.title || k.name || k.kit;
    if (!q || `${k.kit} ${label} ${k.maker || ''}`.toLowerCase().includes(q)) {
      items.push({ kind: 'Console', title: `${k.kit} — ${label}`, sub: k.maker || '', run: async () => { switchTab('graph'); await loadKitGraph(k.kit); } });
    }
  }
  for (const f of state.audit) {
    if (q && `${f.code} ${f.targetLabel || f.targetId} ${f.message}`.toLowerCase().includes(q)) {
      items.push({ kind: 'Audit', title: `${f.code} · ${f.targetLabel || f.targetId}`, sub: f.message, run: () => switchTab('audit') });
    }
  }
  state.cmdkItems = items.slice(0, 16);
  state.cmdkIndex = 0;
  const res = $('#cmdk-results');
  res.innerHTML = '';
  state.cmdkItems.forEach((it, idx) => {
    const row = el('div', { class: `cmdk-item${idx === state.cmdkIndex ? ' active' : ''}` });
    row.innerHTML = `<div><div class="mono strong">${esc(it.title)}</div><div class="muted small">${esc(it.sub)}</div></div><span class="mini-pill">${esc(it.kind)}</span>`;
    row.addEventListener('click', () => { $('#cmdk-backdrop').classList.add('hidden'); it.run(); });
    res.appendChild(row);
  });
}

function initInteractions() {
  const wrap = $('#graph-canvas-wrap');
  let drag = false, sx = 0, sy = 0, ox = 0, oy = 0;
  wrap.addEventListener('pointerdown', (e) => {
    if (e.target.closest('.canvas-hud') || e.target.closest('.node-group')) return;
    drag = true; wrap.classList.add('panning'); sx = e.clientX; sy = e.clientY; ox = state.transform.x; oy = state.transform.y;
    wrap.setPointerCapture(e.pointerId);
  });
  wrap.addEventListener('pointermove', (e) => {
    if (!drag) return;
    state.transform.x = ox + (e.clientX - sx);
    state.transform.y = oy + (e.clientY - sy);
    applyTransform();
  });
  const end = () => { drag = false; wrap.classList.remove('panning'); };
  wrap.addEventListener('pointerup', end);
  wrap.addEventListener('pointercancel', end);
  wrap.addEventListener('wheel', (e) => { e.preventDefault(); zoomAt(e.deltaY < 0 ? 1.12 : 1 / 1.12, e.clientX, e.clientY); }, { passive: false });
  $('#graph-svg').addEventListener('click', (e) => { if (!e.target.closest('.node-group')) closeInspector(); });
  $('#minimap-box').addEventListener('pointerdown', (e) => {
    const box = $('#minimap-box').getBoundingClientRect();
    const wr = wrap.getBoundingClientRect();
    state.transform.x = wr.width / 2 - ((e.clientX - box.left) / box.width) * state.layout.width * state.transform.k;
    state.transform.y = wr.height / 2 - ((e.clientY - box.top) / box.height) * state.layout.height * state.transform.k;
    applyTransform();
  });
}

function pickDefaultKit(kits) {
  for (const pref of ['n64', 'gba', 'ps3', 'nx']) {
    if (kits.some((k) => k.kit === pref)) return pref;
  }
  return kits[0]?.kit || 'example-a';
}

async function main() {
  initTheme();
  initSiteLink();
  initInteractions();
  $$('.nav-tab').forEach((b) => b.addEventListener('click', () => switchTab(b.dataset.tab)));
  $('#console-select').addEventListener('change', (e) => loadKitGraph(e.target.value));
  $('#graph-search').addEventListener('input', (e) => { state.graphSearch = e.target.value; renderGraph(false); });
  $('#only-findings').addEventListener('change', (e) => { state.onlyFindings = e.target.checked; renderGraph(true); });
  $('#btn-fit').addEventListener('click', fitGraph);
  $('#btn-reset').addEventListener('click', () => {
    state.graphSearch = ''; state.onlyFindings = false; $('#graph-search').value = ''; $('#only-findings').checked = false;
    state.enabledLayers = new Set(['console', 'own', 'shared', 'pc', 'registered', 'loose']);
    closeInspector(); renderLayerChips(); renderGraph(true);
  });
  $('#zoom-in').addEventListener('click', () => zoomAt(1.18));
  $('#zoom-out').addEventListener('click', () => zoomAt(1 / 1.18));
  $('#insp-close').addEventListener('click', closeInspector);
  $('#audit-search').addEventListener('input', (e) => { state.auditSearch = e.target.value; renderAudit(); });
  $('#show-variants').addEventListener('change', (e) => { state.showVariants = e.target.checked; renderMachines(); });
  $('#machine-search').addEventListener('input', (e) => { state.machineSearch = e.target.value; renderMachines(); });
  $('#machine-maker-filter').addEventListener('change', (e) => { state.machineMaker = e.target.value; renderMachines(); });
  $('#machine-kind-filter').addEventListener('change', (e) => { state.machineKind = e.target.value; renderMachines(); });
  $('#machine-mode-filter').addEventListener('change', (e) => { state.machineMode = e.target.value; renderMachines(); });
  $$('#machines-layout-toggle .seg-btn').forEach((b) => b.addEventListener('click', () => {
    state.machineLayout = b.dataset.layout;
    $$('#machines-layout-toggle .seg-btn').forEach((x) => x.classList.toggle('active', x === b));
    renderMachines();
  }));
  $('#paths-search').addEventListener('input', (e) => { state.pathsSearch = e.target.value; renderInstructionPaths(); });
  $('#cmdk-btn').addEventListener('click', openCmdK);
  $('#cmdk-backdrop').addEventListener('click', (e) => { if (e.target === $('#cmdk-backdrop')) $('#cmdk-backdrop').classList.add('hidden'); });
  $('#cmdk-input').addEventListener('input', (e) => updateCmdK(e.target.value));
  window.addEventListener('keydown', (e) => {
    if ((e.metaKey || e.ctrlKey) && e.key.toLowerCase() === 'k') { e.preventDefault(); openCmdK(); }
    else if (e.key === 'Escape') $('#cmdk-backdrop').classList.add('hidden');
    else if (e.key.toLowerCase() === 'f' && state.activeTab === 'graph' && document.activeElement.tagName !== 'INPUT') fitGraph();
  });

  window.addEventListener('hashchange', () => {
    const req = requestedKitFromUrl();
    if (req.kit && req.kit !== state.consoleId) loadKitGraph(req.kit, req.mode, false);
  });

  await loadDataset();
  const req = requestedKitFromUrl();
  const initialKit = req.kit && state.kits.some((k) => k.kit === req.kit) ? req.kit : pickDefaultKit(state.kits);
  await loadKitGraph(initialKit, req.mode, Boolean(req.kit));
}

main().catch((err) => { console.error(err); });
