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
  layout: { nodes: new Map(), edges: [], adj: null, adjEdgesRef: null, orientation: 'horizontal', width: 1200, height: 640 },
  domCache: null,
  tracedNodes: [],
  tracedWires: [],
  lastTraceId: null,
  wrapRect: { left: 0, top: 0, width: 800, height: 600 },
  rafPending: false,
  interacting: false,
  interactTimer: 0,
  suppressClick: false,
  filtersOpen: false,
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

function viewportW() {
  return (typeof window !== 'undefined' && window.innerWidth) || state.wrapRect.width;
}

function viewportH() {
  return (typeof window !== 'undefined' && window.innerHeight) || state.wrapRect.height;
}

function isCompactViewport() {
  const w = viewportW();
  return w > 0 && w <= 820;
}

function isPortraitLayout() {
  const w = viewportW();
  const h = viewportH();
  return w > 0 && w <= 720 && h > w;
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
  const positions = new Map();
  const columns = [];

  if (isPortraitLayout()) {
    const perRow = 2;
    const W = 164, H = 46, GX = 12, GY = 10, PX = 14, BAND_PAD = 10, HEAD_H = 26, BAND_GAP = 32;
    const bandW = perRow * W + (perRow - 1) * GX + BAND_PAD * 2;
    let curY = 14;
    cols.forEach((c) => {
      const list = buckets.get(c).sort((a, b) => a.label.localeCompare(b.label));
      const rows = Math.max(1, Math.ceil(list.length / perRow));
      const bandH = HEAD_H + rows * H + Math.max(0, rows - 1) * GY + BAND_PAD;
      columns.push({ title: COL_HEADERS[c] || 'Layer', count: list.length, x: PX, y: curY, w: bandW, h: bandH });
      list.forEach((n, i) => {
        const rx = i % perRow;
        const ry = Math.floor(i / perRow);
        positions.set(n.id, {
          node: n,
          x: PX + BAND_PAD + rx * (W + GX),
          y: curY + HEAD_H + ry * (H + GY),
          w: W,
          h: H,
        });
      });
      curY += bandH + BAND_GAP;
    });
    return {
      positions,
      columns,
      orientation: 'vertical',
      width: Math.max(360, bandW + PX * 2),
      height: Math.max(300, curY),
    };
  }

  const W = 200, H = 46, GX = 86, GY = 14, PX = 36, PT = 54, PB = 36;
  let maxH = 340;
  for (const c of cols) {
    const list = buckets.get(c);
    maxH = Math.max(maxH, list.length * H + Math.max(0, list.length - 1) * GY);
  }
  cols.forEach((c, idx) => {
    const list = buckets.get(c).sort((a, b) => a.label.localeCompare(b.label));
    const x = PX + idx * (W + GX);
    const ch = list.length * H + Math.max(0, list.length - 1) * GY;
    const sy = PT + Math.round((maxH - ch) / 2);
    columns.push({ title: COL_HEADERS[c] || 'Layer', count: list.length, x: x - 12, y: 14, w: W + 24, h: maxH + PT + 10 });
    list.forEach((n, r) => positions.set(n.id, { node: n, x, y: sy + r * (H + GY), w: W, h: H }));
  });
  return {
    positions,
    columns,
    orientation: 'horizontal',
    width: Math.max(760, PX * 2 + cols.length * W + Math.max(0, cols.length - 1) * GX),
    height: maxH + PT + PB + 18,
  };
}

function truncate(s, max) {
  return s.length > max ? `${s.slice(0, max - 1)}…` : s;
}

function buildAdjacency(edges) {
  const adj = new Map();
  for (const e of edges) {
    if (!adj.has(e.from)) adj.set(e.from, []);
    if (!adj.has(e.to)) adj.set(e.to, []);
    adj.get(e.from).push(e);
    if (e.to !== e.from) adj.get(e.to).push(e);
  }
  return adj;
}

function makeFrag() {
  return typeof document.createDocumentFragment === 'function' ? document.createDocumentFragment() : null;
}

function refreshWrapRect() {
  const wrap = $('#graph-canvas-wrap');
  if (!wrap || typeof wrap.getBoundingClientRect !== 'function') return state.wrapRect;
  const r = wrap.getBoundingClientRect();
  if (r.width > 0 && r.height > 0) {
    state.wrapRect = { left: r.left, top: r.top, width: r.width, height: r.height };
  }
  return state.wrapRect;
}

function beginInteract() {
  const wrap = $('#graph-canvas-wrap');
  if (!state.interacting) {
    state.interacting = true;
    if (wrap) wrap.classList.add('interacting');
  }
  if (typeof clearTimeout === 'function' && state.interactTimer) {
    clearTimeout(state.interactTimer);
    state.interactTimer = 0;
  }
}

function settleInteract(delayMs = 160) {
  if (typeof clearTimeout === 'function' && state.interactTimer) clearTimeout(state.interactTimer);
  const finish = () => {
    state.interacting = false;
    state.interactTimer = 0;
    const wrap = $('#graph-canvas-wrap');
    if (wrap) wrap.classList.remove('interacting');
  };
  if (typeof setTimeout === 'function' && delayMs > 0) state.interactTimer = setTimeout(finish, delayMs);
  else finish();
}

function scheduleTransform() {
  if (typeof requestAnimationFrame !== 'function') {
    applyTransform();
    return;
  }
  if (state.rafPending) return;
  state.rafPending = true;
  requestAnimationFrame(() => {
    state.rafPending = false;
    applyTransform();
  });
}

function wirePathD(a, b, vertical) {
  if (vertical) {
    const x1 = a.x + a.w / 2, x2 = b.x + b.w / 2;
    const down = b.y >= a.y;
    const y1 = down ? a.y + a.h : a.y;
    const y2 = down ? b.y : b.y + b.h;
    const dy = Math.max(20, Math.abs(y2 - y1) * 0.45);
    const c1y = down ? y1 + dy : y1 - dy;
    const c2y = down ? y2 - dy : y2 + dy;
    const ay = down ? y2 - 5 : y2 + 5;
    return `M ${x1} ${y1} C ${x1} ${c1y}, ${x2} ${c2y}, ${x2} ${y2} M ${x2 - 3} ${ay} L ${x2} ${y2} L ${x2 + 3} ${ay}`;
  }
  const y1 = a.y + a.h / 2, y2 = b.y + b.h / 2;
  const forward = b.x >= a.x + a.w - 1;
  const back = a.x >= b.x + b.w - 1;
  const x1 = forward ? a.x + a.w : back ? a.x : a.x + a.w;
  const x2 = forward ? b.x : back ? b.x + b.w : b.x + b.w;
  const dx = Math.max(36, Math.abs(x2 - x1) * 0.48);
  const c1x = back ? x1 - dx : x1 + dx;
  const c2x = back ? x2 + dx : forward ? x2 - dx : x2 + dx;
  const ax = back || !forward ? x2 + 6 : x2 - 6;
  return `M ${x1} ${y1} C ${c1x} ${y1}, ${c2x} ${y2}, ${x2} ${y2} M ${ax} ${y2 - 3.2} L ${x2} ${y2} L ${ax} ${y2 + 3.2}`;
}

function renderGraph(autoFit = false) {
  refreshWrapRect();
  const { nodes, edges } = getFilteredGraph();
  const layout = computeLayout(nodes);
  const vertical = layout.orientation === 'vertical';
  state.layout = {
    nodes: layout.positions,
    edges,
    adj: buildAdjacency(edges),
    adjEdgesRef: edges,
    orientation: layout.orientation,
    width: layout.width,
    height: layout.height,
  };
  state.tracedNodes = [];
  state.tracedWires = [];
  state.lastTraceId = null;
  const fileCount = state.graph.fileCount ? ` · ${state.graph.fileCount} files` : '';
  $('#graph-metrics').textContent = `${nodes.length}/${state.graph.nodes.length} boxes · ${edges.length} wires · ${state.graph.loose.length} loose${fileCount} · mode=${state.mode}`;

  const svg = $('#graph-svg');
  if (svg) {
    svg.classList.remove('tracing');
    svg.setAttribute('width', String(layout.width));
    svg.setAttribute('height', String(layout.height));
    svg.setAttribute('viewBox', `0 0 ${layout.width} ${layout.height}`);
  }

  const colG = $('#layer-columns');
  const edgeG = $('#layer-edges');
  const nodeG = $('#layer-nodes');
  colG.innerHTML = '';
  edgeG.innerHTML = '';
  nodeG.innerHTML = '';

  const colFrag = makeFrag() || colG;
  for (const c of layout.columns) {
    colFrag.appendChild(svgEl('rect', { class: 'col-guide', x: c.x, y: c.y, width: c.w, height: c.h }));
    const t = svgEl('text', { class: 'col-header', x: c.x + 12, y: c.y + 19 });
    t.textContent = `${c.title} (${c.count})`;
    colFrag.appendChild(t);
  }
  if (colFrag !== colG) colG.appendChild(colFrag);

  const wireByKey = new Map();
  const edgeFrag = makeFrag() || edgeG;
  for (const e of edges) {
    const a = layout.positions.get(e.from);
    const b = layout.positions.get(e.to);
    if (!a || !b) continue;
    const path = svgEl('path', {
      class: `wire ${e.kind}`,
      d: wirePathD(a, b, vertical),
      'data-from': e.from,
      'data-to': e.to,
    });
    const k = `${e.from}->${e.to}`;
    if (!wireByKey.has(k)) wireByKey.set(k, []);
    wireByKey.get(k).push(path);
    edgeFrag.appendChild(path);
  }
  if (edgeFrag !== edgeG) edgeG.appendChild(edgeFrag);

  const lmap = new Map(LAYERS.map((l) => [l.key, l]));
  const nodeById = new Map();
  const nodeFrag = makeFrag() || nodeG;
  const maxLbl = vertical ? 19 : 24;
  const maxSub = vertical ? 23 : 29;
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
    const lbl = svgEl('text', { class: 'node-label', x: 10, y: 19 });
    lbl.textContent = truncate(node.label, maxLbl);
    g.appendChild(lbl);
    const sub = svgEl('text', { class: 'node-sub', x: 10, y: 35 });
    sub.textContent = truncate(node.subtitle || node.kind, maxSub);
    g.appendChild(sub);
    if (node.loose) g.appendChild(svgEl('circle', { class: 'node-finding-dot', cx: w - 11, cy: 11, r: 4 }));
    nodeById.set(node.id, g);
    nodeFrag.appendChild(g);
  }
  if (nodeFrag !== nodeG) nodeG.appendChild(nodeFrag);
  state.domCache = { nodeById, wireByKey };

  updateFiltersBadge();
  if (autoFit) fitGraph();
  else applyTransform();
  renderMinimap();
}

function clearFastTrace() {
  const svg = $('#graph-svg');
  if (svg) svg.classList.remove('tracing');
  for (let i = 0; i < state.tracedNodes.length; i++) state.tracedNodes[i].classList.remove('traced');
  for (let i = 0; i < state.tracedWires.length; i++) state.tracedWires[i].classList.remove('highlighted');
  state.tracedNodes = [];
  state.tracedWires = [];
}

function highlightTrace(startId) {
  const edges = state.layout.edges || [];
  const fast = state.layout.adjEdgesRef === edges && state.domCache;
  if (fast) {
    if (startId === state.lastTraceId) return;
    state.lastTraceId = startId || null;
    clearFastTrace();
    if (!startId) return;
    const svg = $('#graph-svg');
    if (svg) svg.classList.add('tracing');
    const list = state.layout.adj?.get(startId) || [];
    const seenN = new Set([startId]);
    const n0 = state.domCache.nodeById.get(startId);
    if (n0) { n0.classList.add('traced'); state.tracedNodes.push(n0); }
    for (let i = 0; i < list.length; i++) {
      const e = list[i];
      for (const id of [e.from, e.to]) {
        if (seenN.has(id)) continue;
        seenN.add(id);
        const ne = state.domCache.nodeById.get(id);
        if (ne) { ne.classList.add('traced'); state.tracedNodes.push(ne); }
      }
      const ws = state.domCache.wireByKey.get(`${e.from}->${e.to}`);
      if (ws) {
        for (let j = 0; j < ws.length; j++) {
          ws[j].classList.add('highlighted');
          state.tracedWires.push(ws[j]);
        }
      }
    }
    return;
  }

  const nodeEls = $$('#layer-nodes .node-group');
  const wireEls = $$('#layer-edges .wire');
  if (!startId) {
    for (let i = 0; i < nodeEls.length; i++) nodeEls[i].classList.remove('dimmed');
    for (let i = 0; i < wireEls.length; i++) wireEls[i].classList.remove('dimmed', 'highlighted');
    return;
  }
  const adj = buildAdjacency(edges);
  const list = adj.get(startId) || [];
  const keepN = new Set([startId]);
  const keepE = new Set();
  for (let i = 0; i < list.length; i++) {
    const e = list[i];
    keepE.add(`${e.from}->${e.to}`);
    keepN.add(e.from);
    keepN.add(e.to);
  }
  for (let i = 0; i < nodeEls.length; i++) {
    const n = nodeEls[i];
    n.classList.toggle('dimmed', !keepN.has(n.dataset.id));
  }
  for (let i = 0; i < wireEls.length; i++) {
    const w = wireEls[i];
    const hit = keepE.has(`${w.dataset.from}->${w.dataset.to}`);
    w.classList.toggle('highlighted', hit);
    w.classList.toggle('dimmed', !hit);
  }
}

function applyTransform() {
  const { x, y, k } = state.transform;
  const svg = $('#graph-svg');
  if (svg && svg.style) {
    svg.style.transform = `translate3d(${x.toFixed(1)}px, ${y.toFixed(1)}px, 0) scale(${k.toFixed(4)})`;
  }
  $('#zoom-label').textContent = `${Math.round(k * 100)}%`;
  renderMinimapViewport();
}

function fitGraph() {
  const rect = refreshWrapRect();
  if (!rect.width || !rect.height) return;
  const vertical = state.layout.orientation === 'vertical';
  const compact = isCompactViewport();
  if (vertical) {
    const padX = 8, padT = 8, padB = 56;
    const availW = Math.max(120, rect.width - padX * 2);
    const availH = Math.max(160, rect.height - padT - padB);
    const fitW = availW / state.layout.width;
    const fitAll = Math.min(fitW, availH / state.layout.height);
    // Keep text readable on tall kits by preferring width-fit over shrinking below 0.65
    const k = Math.max(0.5, Math.min(1.12, fitAll >= 0.65 ? fitAll : fitW));
    const y = state.layout.height * k <= availH ? padT + (availH - state.layout.height * k) / 2 : padT;
    state.transform = { k, x: padX + (availW - state.layout.width * k) / 2, y };
    applyTransform();
    return;
  }
  const padL = compact ? 12 : 28;
  const padR = compact ? 12 : 188;
  const padT = compact ? 12 : 24;
  const padB = compact ? 54 : 56;
  const availW = Math.max(120, rect.width - padL - padR);
  const availH = Math.max(140, rect.height - padT - padB);
  const minK = compact ? 0.14 : 0.22;
  const k = Math.max(minK, Math.min(1.22, Math.min(availW / state.layout.width, availH / state.layout.height)));
  state.transform = {
    k,
    x: padL + (availW - state.layout.width * k) / 2,
    y: padT + (availH - state.layout.height * k) / 2,
  };
  applyTransform();
}

function zoomAt(factor, clientX, clientY) {
  const rect = state.wrapRect.width ? state.wrapRect : refreshWrapRect();
  const cx = clientX !== undefined ? clientX - rect.left : rect.width / 2;
  const cy = clientY !== undefined ? clientY - rect.top : rect.height / 2;
  const oldK = state.transform.k;
  const newK = Math.max(0.14, Math.min(2.8, oldK * factor));
  const r = newK / oldK;
  state.transform = { k: newK, x: cx - (cx - state.transform.x) * r, y: cy - (cy - state.transform.y) * r };
  scheduleTransform();
}

function centerOnNode(id) {
  const pos = state.layout.nodes.get(id);
  if (!pos) return;
  const rect = refreshWrapRect();
  const compact = isCompactViewport();
  const k = Math.max(state.transform.k, compact ? 0.72 : 0.95);
  const yBias = compact ? rect.height * 0.28 : rect.height / 2;
  state.transform = { k, x: rect.width / 2 - (pos.x + pos.w / 2) * k, y: yBias - (pos.y + pos.h / 2) * k };
  applyTransform();
}

function renderMinimap() {
  if (isCompactViewport()) return;
  const svg = $('#minimap-svg');
  const w = state.layout.width || 1000, h = state.layout.height || 600;
  svg.setAttribute('viewBox', `0 0 ${w} ${h}`);
  svg.innerHTML = '';
  const lmap = new Map(LAYERS.map((l) => [l.key, l]));
  const frag = makeFrag() || svg;
  for (const pos of state.layout.nodes.values()) {
    frag.appendChild(svgEl('rect', { x: pos.x, y: pos.y, width: pos.w, height: pos.h, rx: 4, fill: `var(${lmap.get(pos.node.layer).colorVar})`, opacity: 0.72 }));
  }
  frag.appendChild(svgEl('rect', { id: 'minimap-vp', fill: 'var(--accent)', 'fill-opacity': 0.14, stroke: 'var(--accent)', 'stroke-width': Math.max(4, w / 120) }));
  if (frag !== svg) svg.appendChild(frag);
  renderMinimapViewport();
}

function renderMinimapViewport() {
  if (isCompactViewport()) return;
  const vp = $('#minimap-vp');
  if (!vp) return;
  const rect = state.wrapRect;
  const { x, y, k } = state.transform;
  vp.setAttribute('x', (-x / k).toFixed(1));
  vp.setAttribute('y', (-y / k).toFixed(1));
  vp.setAttribute('width', (rect.width / k).toFixed(1));
  vp.setAttribute('height', (rect.height / k).toFixed(1));
}

function updateFiltersBadge() {
  const btn = $('#btn-filters');
  if (!btn) return;
  const offLayers = LAYERS.length - state.enabledLayers.size;
  const active = (state.graphSearch.trim() ? 1 : 0) + (state.onlyFindings ? 1 : 0) + (offLayers > 0 ? 1 : 0);
  btn.textContent = active ? `Filters (${active})` : 'Filters';
  btn.classList.toggle('active', state.filtersOpen || active > 0);
  btn.setAttribute('aria-expanded', state.filtersOpen ? 'true' : 'false');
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
    { label: allIndexedLoaded ? `Loose in all ${totalIndexed} kits` : 'Kits looked at', value: allIndexedLoaded ? looseAll : `${totalLoaded}<span class="kpi-sep">/</span>${totalIndexed}`, cls: allIndexedLoaded && looseAll ? 'warn' : '' },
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
      <td class="col-status"><span class="sev-badge ${esc(cert)}">${cert === 'certain' ? 'certain' : 'to be checked'}</span></td>
      <td class="col-cat muted">${esc(f.area || f.category || 'General')}</td>
      <td class="col-target mono">${esc(f.targetLabel || f.targetId)}</td>
      <td class="col-finding"><div class="finding-title strong mono">${esc(f.code)}${f.kit ? ` · ${esc(f.kit)}` : ''}</div><div class="finding-msg muted">${esc(f.message)}</div></td>
      <td class="col-actions"></td>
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
    table.innerHTML = '<thead><tr><th>ID</th><th>Name</th><th>Maker</th><th>Guests</th><th>Boards</th><th>Modes</th><th class="col-actions"></th></tr></thead><tbody></tbody>';
    const tb = table.querySelector('tbody');
    for (const m of list) {
      const tr = el('tr');
      tr.innerHTML = `
        <td class="col-isa mono strong">${esc(m.kit)}</td>
        <td>${esc(m.displayName)}</td>
        <td class="col-cat muted">${esc(m.maker || 'Other')}</td>
        <td><div class="pill-list">${(m.guests || []).map((g) => `<span class="mini-pill">${esc(g)}</span>`).join('')}</div></td>
        <td><div class="pill-list">${(m.boards || []).map((b) => `<span class="mini-pill">${esc(b)}</span>`).join('')}</div></td>
        <td><div class="pill-list">${(m.modes || [m.mode || 'hle']).map((md) => `<span class="mini-pill accent">${esc(md)}</span>`).join('')}</div></td>
        <td class="col-actions"></td>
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
      <td class="col-isa mono strong">${esc(r.isa)}</td>
      <td class="col-role"><span class="mini-pill accent">${esc(r.kind)}</span></td>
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
  const nodeG = $('#layer-nodes');
  const pointers = new Map();
  let mode = 'none'; // 'pan' | 'pinch'
  let startX = 0, startY = 0, origX = 0, origY = 0, moved = false, downNodeId = null;
  let pinchDist0 = 0, pinchMid0 = { x: 0, y: 0 }, pinchT0 = null;
  let hoveredId = null;
  let lastTap = { t: 0, x: 0, y: 0 };

  if (typeof ResizeObserver === 'function' && wrap) {
    let lastCompact = isCompactViewport();
    new ResizeObserver(() => {
      const prevOrient = state.layout.orientation;
      refreshWrapRect();
      const nowCompact = isCompactViewport();
      const wantOrient = isPortraitLayout() ? 'vertical' : 'horizontal';
      if (state.activeTab === 'graph' && state.graph) {
        if (prevOrient !== wantOrient) renderGraph(true);
        else if (lastCompact !== nowCompact) renderMinimap();
        else renderMinimapViewport();
      }
      lastCompact = nowCompact;
    }).observe(wrap);
  }

  // Delegated node hover (desktop mouse only, skipped while dragging)
  nodeG.addEventListener('pointerover', (e) => {
    if (e.pointerType === 'touch' || state.interacting) return;
    const g = e.target.closest?.('.node-group');
    const id = g?.dataset?.id || null;
    if (id && id !== hoveredId) {
      hoveredId = id;
      highlightTrace(id);
    }
  });
  nodeG.addEventListener('pointerout', (e) => {
    if (e.pointerType === 'touch' || state.interacting) return;
    const to = e.relatedTarget?.closest?.('.node-group')?.dataset?.id || null;
    if (!to && hoveredId) {
      hoveredId = null;
      highlightTrace(state.selectedNodeId);
    }
  });

  const pinchMetrics = () => {
    const [a, b] = [...pointers.values()];
    const dx = b.x - a.x, dy = b.y - a.y;
    return { dist: Math.hypot(dx, dy) || 1, x: (a.x + b.x) / 2, y: (a.y + b.y) / 2 };
  };

  wrap.addEventListener('pointerdown', (e) => {
    if (e.target.closest?.('.canvas-hud')) return;
    if (e.pointerType === 'mouse' && e.button !== 0) return;
    refreshWrapRect();
    pointers.set(e.pointerId, { x: e.clientX, y: e.clientY });
    if (wrap.setPointerCapture) {
      try { wrap.setPointerCapture(e.pointerId); } catch {}
    }
    if (pointers.size === 1) {
      mode = 'pan';
      moved = false;
      downNodeId = e.target.closest?.('.node-group')?.dataset?.id || null;
      startX = e.clientX;
      startY = e.clientY;
      origX = state.transform.x;
      origY = state.transform.y;
    } else if (pointers.size === 2) {
      mode = 'pinch';
      moved = true;
      downNodeId = null;
      state.suppressClick = true;
      const pm = pinchMetrics();
      pinchDist0 = pm.dist;
      pinchMid0 = { x: pm.x - state.wrapRect.left, y: pm.y - state.wrapRect.top };
      pinchT0 = { ...state.transform };
      beginInteract();
    }
  });

  wrap.addEventListener('pointermove', (e) => {
    if (!pointers.has(e.pointerId)) return;
    pointers.set(e.pointerId, { x: e.clientX, y: e.clientY });
    if (mode === 'pinch' && pointers.size >= 2 && pinchT0) {
      const pm = pinchMetrics();
      const scale = pm.dist / pinchDist0;
      const newK = Math.max(0.14, Math.min(2.8, pinchT0.k * scale));
      const ratio = newK / pinchT0.k;
      const mx = pm.x - state.wrapRect.left;
      const my = pm.y - state.wrapRect.top;
      state.transform = {
        k: newK,
        x: mx - (pinchMid0.x - pinchT0.x) * ratio,
        y: my - (pinchMid0.y - pinchT0.y) * ratio,
      };
      scheduleTransform();
    } else if (mode === 'pan' && pointers.size === 1) {
      const dx = e.clientX - startX;
      const dy = e.clientY - startY;
      if (!moved && Math.hypot(dx, dy) >= 7) {
        moved = true;
        state.suppressClick = true;
        wrap.classList.add('panning');
        beginInteract();
      }
      if (moved) {
        state.transform.x = origX + dx;
        state.transform.y = origY + dy;
        scheduleTransform();
      }
    }
  });

  const endPointer = (e) => {
    if (!pointers.has(e.pointerId)) return;
    const wasTap = !moved && pointers.size === 1 && e.type === 'pointerup';
    pointers.delete(e.pointerId);
    if (pointers.size === 1) {
      const [rem] = [...pointers.values()];
      mode = 'pan';
      startX = rem.x;
      startY = rem.y;
      origX = state.transform.x;
      origY = state.transform.y;
      moved = true;
    } else if (pointers.size === 0) {
      mode = 'none';
      wrap.classList.remove('panning');
      if (state.interacting) settleInteract(160);
      if (wasTap) {
        const hitId = downNodeId || e.target.closest?.('.node-group')?.dataset?.id || null;
        if (hitId) {
          selectNode(hitId);
        } else {
          const now = Date.now();
          if (now - lastTap.t < 300 && Math.hypot(e.clientX - lastTap.x, e.clientY - lastTap.y) < 28) {
            fitGraph();
            lastTap = { t: 0, x: 0, y: 0 };
          } else {
            lastTap = { t: now, x: e.clientX, y: e.clientY };
            closeInspector();
          }
        }
      }
      downNodeId = null;
      if (typeof setTimeout === 'function') setTimeout(() => { state.suppressClick = false; }, 40);
      else state.suppressClick = false;
    }
  };
  wrap.addEventListener('pointerup', endPointer);
  wrap.addEventListener('pointercancel', endPointer);

  wrap.addEventListener('wheel', (e) => {
    e.preventDefault();
    if (!state.interacting) refreshWrapRect();
    beginInteract();
    const step = e.ctrlKey ? Math.exp(-e.deltaY * 0.01) : (e.deltaY < 0 ? 1.12 : 1 / 1.12);
    zoomAt(step, e.clientX, e.clientY);
    settleInteract(180);
  }, { passive: false });

  $('#minimap-box').addEventListener('pointerdown', (e) => {
    e.stopPropagation();
    const box = $('#minimap-box').getBoundingClientRect();
    const wr = refreshWrapRect();
    state.transform.x = wr.width / 2 - ((e.clientX - box.left) / box.width) * state.layout.width * state.transform.k;
    state.transform.y = wr.height / 2 - ((e.clientY - box.top) / box.height) * state.layout.height * state.transform.k;
    scheduleTransform();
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
  $('#btn-fit-m')?.addEventListener('click', fitGraph);
  $('#btn-filters')?.addEventListener('click', () => {
    state.filtersOpen = !state.filtersOpen;
    $('#graph-toolbar')?.classList.toggle('filters-open', state.filtersOpen);
    updateFiltersBadge();
  });
  $('#btn-reset').addEventListener('click', () => {
    state.graphSearch = ''; state.onlyFindings = false; $('#graph-search').value = ''; $('#only-findings').checked = false;
    state.enabledLayers = new Set(['console', 'own', 'shared', 'pc', 'registered', 'loose']);
    closeInspector(); renderLayerChips(); renderGraph(true);
  });
  $('#zoom-in').addEventListener('click', () => { refreshWrapRect(); zoomAt(1.18); });
  $('#zoom-out').addEventListener('click', () => { refreshWrapRect(); zoomAt(1 / 1.18); });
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

  const initTab = new URLSearchParams(location.search).get('tab');
  if (initTab && ['graph', 'audit', 'machines', 'presenters', 'paths'].includes(initTab)) switchTab(initTab);
  await loadDataset();
  const req = requestedKitFromUrl();
  const initialKit = req.kit && state.kits.some((k) => k.kit === req.kit) ? req.kit : pickDefaultKit(state.kits);
  await loadKitGraph(initialKit, req.mode, Boolean(req.kit));
  if (initTab && ['graph', 'audit', 'machines', 'presenters', 'paths'].includes(initTab)) switchTab(initTab);
}

main().catch((err) => { console.error(err); });
