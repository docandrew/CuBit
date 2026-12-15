import { BlueprintCanvas } from '/blueprint.js';
import { CCLCommandDeck } from '/console.js';
import {
  buildEffectiveZones,
  buildSaasStackPreset,
  computePlan,
  isSystemZone,
  netModeOf,
  normalizeZoneDecl,
  parseBlueprintCCL,
  parseFsSummary,
  parseNetSummary,
  runDRC,
  serializeBlueprintCCL,
  serializeZoneCCL,
  slugifyZone,
} from '/drc.js';
import { humanize, UNITS } from '/units.js';

const TOKEN_KEY = 'cubit_bridge_bearer';
const DVR_CAPACITY = 300;

let bearerToken = sessionStorage.getItem(TOKEN_KEY) || '';
let browserFP = '';
let pollTimer = null;
let pipTimer = null;
let logTailTimer = null;
let dvrPlayTimer = null;

// Core declarative state
let liveTopology = null;
let dvrLive = true;
let dvrBuffer = [];
let dvrIndex = 0;
let dvrDiffActive = false;
let lastTopoSignature = '';

let activeMode = 'live';         // live | design | plan
let activeLens = 'capabilities'; // capabilities | flow | pressure | drift
let activeView = 'diagram';      // diagram | split | ccl
let activeLayers = {
  zones: true,
  network: true,
  filesystem: true,
  capabilities: true,
  observability: true,
  activity: true,
};
let activityFilter = 'ALL';
let telemetryHistory = [];

// Declarative Design overlay (compared continuously against liveTopology)
let designState = {
  plannedZones: [],
  freezeOverrides: {},
  revokedIds: [],
  policyEdits: {},
};
let cclParseErrors = [];
let cclDirty = false;
let currentEffectiveZones = [];
let currentPlan = null;
let currentDRC = { findings: [], errorCount: 0, warnCount: 0, infoCount: 0, byZone: new Map(), byWire: new Map() };
let currentSelection = null;
let currentDir = '';
let logState = { raw: '', items: [], tallies: [], sevFilter: 'ALL', query: '', showRaw: false };

// Workbench layout state (Left Outliner, Right Context Inspector, Bottom Drawer)
let outlinerOpen = true;
let inspectorOpen = true;
let inspectorMode = 'context';   // context | drc
let drawerOpen = false;
let activeDrawerTab = 'console'; // console | logs | metrics | activity | files | system
let treeQuery = '';
const expandedTreeZones = new Set();
let initializedTreeDefaults = false;

let blueprint = null;
let deck = null;
let nextPlanSeq = 1;

function authHeaders(extra = {}) {
  const h = { ...extra };
  if (bearerToken) h['Authorization'] = `Bearer ${bearerToken}`;
  return h;
}

async function apiJSON(path, opts = {}) {
  const res = await fetch(path, {
    ...opts,
    headers: authHeaders(opts.headers || {}),
  });
  const text = await res.text();
  let data = null;
  try { data = JSON.parse(text); } catch { data = { ok: false, error: text }; }
  if (res.status === 401) {
    handleUnauthorized();
    throw new Error(data.error || 'Unauthorized');
  }
  return { status: res.status, ok: res.ok, data };
}

function handleUnauthorized() {
  stopPolling();
  if (deck) deck.stopAllLive();
  bearerToken = '';
  sessionStorage.removeItem(TOKEN_KEY);
  document.getElementById('auth-gate').classList.remove('hidden');
}

function escapeHtml(s) {
  return String(s ?? '')
    .replaceAll('&', '&amp;')
    .replaceAll('<', '&lt;')
    .replaceAll('>', '&gt;')
    .replaceAll('"', '&quot;');
}

function formatSas(hex) {
  const clean = String(hex || '').replace(/[^0-9a-fA-F]/g, '').slice(0, 16).toUpperCase();
  if (!clean) return '—';
  return (clean.match(/.{1,4}/g) || [clean]).join('-');
}

async function generateBrowserIdentity() {
  const sasEl = document.getElementById('enroll-sas');
  const btn = document.getElementById('enroll-btn');
  try {
    const keyPair = await crypto.subtle.generateKey(
      { name: 'ECDSA', namedCurve: 'P-256' },
      false,
      ['sign', 'verify']
    );
    const spki = await crypto.subtle.exportKey('spki', keyPair.publicKey);
    const digest = await crypto.subtle.digest('SHA-256', spki);
    browserFP = Array.from(new Uint8Array(digest))
      .map(b => b.toString(16).padStart(2, '0'))
      .join('');
    sasEl.textContent = formatSas(browserFP);
    btn.disabled = false;
  } catch {
    const rnd = new Uint8Array(32);
    crypto.getRandomValues(rnd);
    browserFP = Array.from(rnd).map(b => b.toString(16).padStart(2, '0')).join('');
    sasEl.textContent = formatSas(browserFP);
    btn.disabled = false;
  }
}

async function checkAuthAndBoot() {
  try {
    const { data } = await apiJSON('/api/auth/status');
    document.getElementById('auth-desktop-badge').textContent =
      data.desktop_online ? 'Desktop Online' : 'Headless Mode';

    if (data.authenticated) {
      document.getElementById('auth-gate').classList.add('hidden');
      updateAuthHeader(data);
      startLiveSession();
    } else {
      document.getElementById('auth-gate').classList.remove('hidden');
      if (!browserFP) await generateBrowserIdentity();
    }
  } catch {
    document.getElementById('auth-gate').classList.remove('hidden');
    if (!browserFP) await generateBrowserIdentity();
  }
}

function updateAuthHeader(info) {
  const authPill = document.getElementById('hdr-auth');
  const mode = info.auth === 'mtls' ? 'mTLS' : 'TLS 1.3';
  const peer = info.peer || 'Operator';
  authPill.textContent = `${mode} · ${peer}`;
  authPill.title = `${mode} · ${peer} (${formatSas(info.fp)})`;
}

async function enrollBrowser() {
  const btn = document.getElementById('enroll-btn');
  const statusEl = document.getElementById('enroll-status');
  const name = document.getElementById('enroll-name').value.trim() || 'Bridge-Browser';
  btn.disabled = true;
  statusEl.textContent = 'Approve the Remote Access Request on CuBit Desktop…';
  try {
    const { ok, data } = await apiJSON('/api/enroll', {
      method: 'POST',
      headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify({ name, fp: browserFP }),
    });
    if (ok && data.ok && data.token) {
      bearerToken = data.token;
      sessionStorage.setItem(TOKEN_KEY, bearerToken);
      statusEl.textContent = 'Approved! Loading Architectural Blueprint…';
      document.getElementById('auth-gate').classList.add('hidden');
      updateAuthHeader({ auth: 'enrolled', peer: data.peer, fp: data.fp });
      startLiveSession();
    } else {
      statusEl.textContent = data.error || 'Access denied on CuBit Desktop.';
    }
  } catch (err) {
    statusEl.textContent = String(err);
  } finally {
    btn.disabled = false;
  }
}

function startLiveSession() {
  pollTopology();
  refreshGenerations();
  fetchMetricSeriesList();
  refreshJobs();
  refreshFiles('');
  stopPolling();
  pollTimer = setInterval(() => {
    if (!document.hidden) pollTopology();
  }, 2000);
}

function stopPolling() {
  if (pollTimer) { clearInterval(pollTimer); pollTimer = null; }
  if (pipTimer) { clearInterval(pipTimer); pipTimer = null; }
  if (logTailTimer) { clearInterval(logTailTimer); logTailTimer = null; }
  if (dvrPlayTimer) { clearInterval(dvrPlayTimer); dvrPlayTimer = null; }
}

function computeTopoSignature(data) {
  const zones = (data.zones || [])
    .map(z => `${z.id}:${z.label}:${z.processes}:${z.frozen ? 1 : 0}:${z.shielded ? 1 : 0}:${z.allow_net ? 1 : 0}`)
    .sort()
    .join('|');
  const procs = (data.processes || [])
    .map(p => `${p.pid}:${p.name}:${p.state}:${p.domain}`)
    .sort()
    .join('|');
  return `${zones}#${procs}`;
}

async function pollTopology() {
  try {
    const { ok, data } = await apiJSON('/api/topology');
    if (!ok) return;
    liveTopology = data;
    data._capturedAt = Date.now();
    dvrBuffer.push(data);
    if (dvrBuffer.length > DVR_CAPACITY) dvrBuffer.shift();

    // Record real per-zone memory frames for Observability Layer sparklines
    const zoneMem = {};
    for (const p of (data.processes || [])) {
      const dom = p.domain || '0x0000000000000001';
      zoneMem[dom] = (zoneMem[dom] || 0) + Number(p.frames || 0);
    }
    telemetryHistory.push({ t: data.uptime_ms || 0, zoneMem });
    if (telemetryHistory.length > 48) telemetryHistory.shift();

    const sig = computeTopoSignature(data);
    if (lastTopoSignature && sig !== lastTopoSignature && deck) {
      deck.notifyEvent('processes');
    }
    lastTopoSignature = sig;

    updateDVRControls();
    if (dvrLive) {
      dvrIndex = dvrBuffer.length - 1;
      recomputeBlueprint();
    }
  } catch {}
}

function currentFrameTopology() {
  if (dvrLive || !dvrBuffer.length) return liveTopology;
  return dvrBuffer[Math.max(0, Math.min(dvrIndex, dvrBuffer.length - 1))] || liveTopology;
}

// Recompute effective Zones, declarative Plan, DRC Linter, Blueprint Canvas, and .ccl Source
function recomputeBlueprint({ skipCclSync = false } = {}) {
  const topo = currentFrameTopology();
  if (!topo) return;

  currentEffectiveZones = buildEffectiveZones(topo.zones || [], designState);
  currentPlan = computePlan(topo.zones || [], designState);
  currentDRC = runDRC(topo, designState, currentPlan, cclParseErrors);

  // Header live vitals (CPU / RAM / Procs)
  const zonesCount = currentEffectiveZones.length;
  const procsCount = (topo.processes || []).length;
  const up = humanize(UNITS.Milliseconds, topo.uptime_ms || 0);
  const ht = topo.host_telemetry || {};
  const vitalsEl = document.getElementById('hdr-vitals');
  if (vitalsEl) {
    if (ht.cpu_available || ht.ram_total_bytes) {
      const cpuStr = ht.cpu_available ? `CPU ${ht.cpu_pct}%` : 'CPU —';
      const ramStr = ht.ram_total_bytes ? `RAM ${ht.ram_used_pct}%` : '';
      vitalsEl.textContent = [cpuStr, ramStr, `${procsCount}p`].filter(Boolean).join(' · ');
    } else {
      vitalsEl.textContent = `${zonesCount} Zones · ${procsCount} Procs`;
    }
    vitalsEl.title = `${zonesCount} Zones · ${procsCount} Procs · Uptime ${up} · Click for Host Overview`;
  }

  // Plan badge & convergence banner
  const planBadge = document.getElementById('plan-badge');
  const planBanner = document.getElementById('plan-banner');
  if (currentPlan.hasChanges) {
    planBadge.textContent = String(currentPlan.totalActions || currentPlan.modified.length);
    planBadge.classList.remove('hidden');
  } else {
    planBadge.classList.add('hidden');
  }
  const showBanner = currentPlan.hasChanges || activeMode === 'plan';
  planBanner.classList.toggle('hidden', !showBanner);
  planBanner.classList.toggle('has-errors', currentDRC.errorCount > 0);
  document.getElementById('plan-title').textContent = currentDRC.errorCount > 0
    ? `Plan Blocked by ${currentDRC.errorCount} DRC Error(s)`
    : currentPlan.hasChanges ? 'Declarative Convergence Plan' : 'Architecture In Sync';
  document.getElementById('plan-summary').textContent = currentPlan.summary;
  const deployBtn = document.getElementById('btn-plan-deploy');
  deployBtn.disabled = currentPlan.totalActions === 0 || currentDRC.errorCount > 0;
  document.getElementById('btn-plan-discard').disabled = !currentPlan.hasChanges;

  // DRC status pill & tab badge
  const drcPill = document.getElementById('btn-drc-pill');
  const tabDrcBadge = document.getElementById('tab-drc-badge');
  const drcSummary = document.getElementById('drc-summary-badge');
  if (currentDRC.errorCount > 0) {
    drcPill.className = 'pill pill-drc-err';
    drcPill.textContent = `DRC · ${currentDRC.errorCount} Err · ${currentDRC.warnCount} Warn`;
    tabDrcBadge.textContent = String(currentDRC.errorCount + currentDRC.warnCount);
    tabDrcBadge.className = 'mini-badge err';
    drcSummary.className = 'pill pill-drc-err';
    drcSummary.textContent = `${currentDRC.errorCount} Errors · ${currentDRC.warnCount} Warnings`;
  } else if (currentDRC.warnCount > 0) {
    drcPill.className = 'pill pill-drc-warn';
    drcPill.textContent = `DRC · ${currentDRC.warnCount} Warn`;
    tabDrcBadge.textContent = String(currentDRC.warnCount);
    tabDrcBadge.className = 'mini-badge warn';
    drcSummary.className = 'pill pill-drc-warn';
    drcSummary.textContent = `0 Errors · ${currentDRC.warnCount} Warnings`;
  } else {
    drcPill.className = 'pill pill-drc-ok';
    drcPill.textContent = 'DRC · Clean';
    tabDrcBadge.className = 'mini-badge hidden';
    drcSummary.className = 'pill pill-drc-ok';
    drcSummary.textContent = 'Clean (0 Errors)';
  }

  // Feed Blueprint CAD canvas
  if (blueprint) {
    blueprint.setDiffBaseline(dvrDiffActive && !dvrLive ? liveTopology : null);
    blueprint.setData({
      topology: topo,
      effectiveZones: currentEffectiveZones,
      drc: currentDRC,
      plan: currentPlan,
      telemetryHistory,
    });
  }

  // Enforce Trust-Domain-bounded UI posture from server-supplied `viewer` envelope
  applyViewerBounds(topo.viewer);

  // Sync .ccl source editor unless user is actively typing in it
  if (!skipCclSync && !cclDirty) {
    const editor = document.getElementById('ccl-source-editor');
    if (editor && document.activeElement !== editor) {
      editor.value = serializeBlueprintCCL(topo, designState);
    }
    const badge = document.getElementById('ccl-sync-badge');
    if (badge) badge.textContent = currentPlan.hasChanges ? 'Planned' : 'Synced';
  }

  renderOutlinerTree(topo);
  renderDRCList();
  renderActivityTab(topo);
  renderHostOverview(topo);
  renderBreadcrumb(currentSelection);
  if (currentSelection) renderInspector(currentSelection);
  else updateInspectorHeader();
}

function applyViewerBounds(viewer) {
  if (!viewer) return;
  const canMut = Boolean(viewer.can_mutate_zones);
  const canDeploy = Boolean(viewer.can_deploy);
  const deployBtn = document.getElementById('btn-plan-deploy');
  if (deployBtn && !canDeploy) {
    deployBtn.disabled = true;
    deployBtn.title = 'Bounded by Trust Domain: elevated upgrade/deploy scope not granted';
  }
  const addSaas = document.getElementById('btn-add-saas');
  const addZone = document.getElementById('btn-add-zone');
  if (addSaas) {
    addSaas.title = canMut
      ? 'Scaffold a 3-Tier SaaS Stack (Edge-Proxy :443, API-Worker :8080, Data-Store :5432)'
      : 'Design preview available (Deploy bounded by Trust Domain)';
  }
  if (addZone) {
    addZone.title = canMut
      ? 'Add a declarative Trust Zone to the Blueprint'
      : 'Design preview available (Deploy bounded by Trust Domain)';
  }
}

async function revokeRemoteSession(fp, name) {
  if (!fp) return;
  if (!confirm(`Revoke remote Bridge session for "${name || fp}"? This immediately blocks future requests and revokes any bound Agent Trust Domain.`)) {
    return;
  }
  try {
    const { ok, data } = await apiJSON('/api/sessions/revoke', {
      method: 'POST',
      headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify({ fp }),
    });
    if (!ok || !data?.ok) {
      alert(data?.error || 'Session revocation refused.');
    }
    await pollTopology();
  } catch (err) {
    alert(`Session revoke failed: ${err}`);
  }
}

function renderActivityTab(topo) {
  const viewer = topo.viewer || {};
  const sessions = topo.sessions || [];
  const activity = topo.activity || [];

  const envEl = document.getElementById('viewer-envelope');
  const postureBadge = document.getElementById('viewer-posture-badge');
  if (envEl && postureBadge) {
    const posture = viewer.can_adhoc_dev ? 'Ad-Hoc Dev Enabled'
      : viewer.can_mutate_zones ? 'Ops / Mutate'
      : 'Read-Only Observe';
    const visLabel = viewer.visibility === 'zone' ? 'Zone-Scoped' : 'Host-Wide';
    postureBadge.textContent = `${posture} · ${visLabel} · ${viewer.auth === 'mtls' ? 'mTLS' : 'Enrolled'}`;
    const caps = [
      ['Observe', viewer.can_observe],
      ['Workspace Files', viewer.can_files],
      ['Native Builds', viewer.can_builds],
      ['Zone Control', viewer.can_mutate_zones],
      ['Deploy / Snapshots', viewer.can_deploy],
      ['Screen Capture', viewer.can_capture],
      ['Ad-Hoc Dev', viewer.can_adhoc_dev],
    ];
    const scopeChip = `<span class="cap-badge ${viewer.visibility === 'zone' ? 'shielded' : ''}">Scope: ${visLabel}</span>`;
    envEl.innerHTML = scopeChip + caps
      .map(([name, ok]) => `<span class="cap-badge ${ok ? 'planned' : 'locked'}">${ok ? '✓' : '🔒'} ${escapeHtml(name)}</span>`)
      .join('');
  }

  const sessEl = document.getElementById('sessions-list');
  const sessBadge = document.getElementById('sessions-count-badge');
  if (sessEl && sessBadge) {
    const userZones = (topo.zones || []).filter(z => !isSystemZone(z));
    sessBadge.textContent = `${sessions.length} remote · ${userZones.length} zone(s)`;
    const rows = [];
    for (const s of sessions) {
      const canRevoke = Boolean(viewer.can_mutate_zones) && !s.revoked && s.fp && s.fp !== viewer.fp;
      const statusBadge = s.revoked
        ? '<span class="cap-badge danger">REVOKED</span>'
        : `<span class="cap-badge">${escapeHtml(s.auth)}</span>`;
      const revokeBtn = canRevoke
        ? ` <button class="btn btn-xs btn-danger" data-revoke-fp="${escapeHtml(s.fp)}" data-revoke-name="${escapeHtml(s.name)}">Revoke</button>`
        : '';
      rows.push(`
        <div class="entity-item" data-focus="peer:bridge">
          <span class="entity-name">👤 ${escapeHtml(s.name)} ${statusBadge}</span>
          <span class="entity-meta">${formatSas(s.fp)} · ${s.requests} req${revokeBtn}</span>
        </div>
      `);
    }
    for (const z of userZones) {
      rows.push(`
        <div class="entity-item" data-focus="${escapeHtml(z.id)}">
          <span class="entity-name">🛡 ${escapeHtml(z.label)} <span class="cap-badge shielded">${escapeHtml((z.principal || 'user').toUpperCase())}</span></span>
          <span class="entity-meta">${escapeHtml((z.auth_level || 'none').toUpperCase())} · ${z.processes || 0}p</span>
        </div>
      `);
    }
    sessEl.innerHTML = rows.join('') || '<div class="muted">No active sessions recorded.</div>';
    sessEl.querySelectorAll('[data-revoke-fp]').forEach(btn => {
      btn.addEventListener('click', (e) => {
        e.stopPropagation();
        revokeRemoteSession(btn.dataset.revokeFp, btn.dataset.revokeName);
      });
    });
    sessEl.querySelectorAll('[data-focus]').forEach(el => {
      el.addEventListener('click', () => blueprint.focusNode(el.dataset.focus));
    });
  }

  const actBadge = document.getElementById('tab-act-badge');
  const deniedCnt = activity.filter(a => a.outcome === 'denied').length;
  if (actBadge) {
    if (deniedCnt > 0) {
      actBadge.textContent = String(deniedCnt);
      actBadge.className = 'mini-badge err';
    } else if (activity.length > 0) {
      actBadge.textContent = String(activity.length);
      actBadge.className = 'mini-badge';
    } else {
      actBadge.className = 'mini-badge hidden';
    }
  }

  const feedEl = document.getElementById('activity-feed');
  if (!feedEl) return;
  const filtered = activity.filter(a => {
    if (activityFilter === 'DENIED') return a.outcome === 'denied';
    if (activityFilter === 'MUTATE') return /^(zone\.|snapshot\.|file\.|build\.|consent\.|session\.)/.test(a.action);
    if (activityFilter === 'PROBE') return /^(ccl\.|logs\.|metrics\.|screen\.)/.test(a.action);
    return true;
  });
  if (!filtered.length) {
    feedEl.innerHTML = '<div class="log-empty">No activity events match the active filter.</div>';
  } else {
    feedEl.innerHTML = filtered.map(a => {
      const cls = a.outcome === 'denied' ? 'out-denied' : 'out-ok';
      return `
        <div class="act-row ${cls}">
          <span class="log-ts">${fmtBootTime(a.time_ms)}</span>
          <span class="act-out ${cls}">${escapeHtml(a.outcome)}</span>
          <span><span class="act-actor">${escapeHtml(a.actor)}</span> <span class="act-verb">${escapeHtml(a.action)}</span> <span class="act-target">${escapeHtml(a.target)}</span></span>
        </div>
      `;
    }).join('');
  }
}

// ============================================================================
// Mode, Lens, View & Altitude Switching
// ============================================================================
function setMode(mode) {
  activeMode = mode;
  document.querySelectorAll('#mode-switcher .seg').forEach(b => {
    b.classList.toggle('active', b.dataset.mode === mode);
  });
  if (mode === 'plan') {
    setLens('drift');
  } else if (mode === 'design' && activeView === 'diagram') {
    // Keep diagram clean unless user chooses Split; highlight Design readiness
  }
  recomputeBlueprint();
}

function setLens(lens) {
  activeLens = lens;
  document.querySelectorAll('#lens-switcher .seg').forEach(b => {
    b.classList.toggle('active', b.dataset.lens === lens);
  });
  const names = {
    capabilities: 'Capabilities',
    flow: 'Network & IPC Flow',
    pressure: 'Memory & Compute Pressure',
    drift: 'Declarative Drift & Diff',
  };
  document.getElementById('hud-lens-tag').textContent = `Lens: ${names[lens] || lens}`;
  if (blueprint) blueprint.setLens(lens);
}

function setView(view) {
  activeView = view;
  document.querySelectorAll('#view-switcher .seg').forEach(b => {
    b.classList.toggle('active', b.dataset.view === view);
  });
  const split = document.getElementById('workspace-split');
  split.classList.remove('view-diagram', 'view-split', 'view-ccl');
  split.classList.add(`view-${view}`);
  if (view !== 'diagram') {
    const editor = document.getElementById('ccl-source-editor');
    if (editor && !cclDirty && liveTopology) {
      editor.value = serializeBlueprintCCL(currentFrameTopology(), designState);
    }
  }
  setTimeout(() => blueprint && blueprint._resize(), 30);
}

function scheduleCanvasResize() {
  setTimeout(() => blueprint && blueprint._resize(), 30);
}

function setOutlinerOpen(open) {
  outlinerOpen = Boolean(open);
  const pane = document.getElementById('outliner-pane');
  const btn = document.getElementById('btn-toggle-tree');
  if (pane) pane.classList.toggle('collapsed', !outlinerOpen);
  if (btn) btn.classList.toggle('active', outlinerOpen);
  scheduleCanvasResize();
}

function setInspectorOpen(open) {
  inspectorOpen = Boolean(open);
  const pane = document.getElementById('inspector-pane');
  const btn = document.getElementById('btn-toggle-inspector');
  if (pane) pane.classList.toggle('collapsed', !inspectorOpen);
  if (btn) btn.classList.toggle('active', inspectorOpen);
  scheduleCanvasResize();
}

function updateInspectorHeader() {
  const titleEl = document.getElementById('inspector-title');
  const drcBtn = document.getElementById('btn-inspector-drc');
  if (drcBtn) drcBtn.classList.toggle('btn-primary', inspectorMode === 'drc');
  if (!titleEl) return;
  if (inspectorMode === 'drc') {
    titleEl.textContent = 'DRC Linter';
  } else if (!currentSelection) {
    titleEl.textContent = 'Host Overview';
  } else if (currentSelection.type === 'zone') {
    const z = currentEffectiveZones.find(x => x.id === currentSelection.id) || currentSelection.data;
    titleEl.textContent = `Zone · ${z?.label || currentSelection.id}`;
  } else if (currentSelection.type === 'proc') {
    titleEl.textContent = `Process · ${currentSelection.data?.name || currentSelection.id}`;
  } else if (currentSelection.type === 'peer') {
    titleEl.textContent = 'Bridge Peer';
  } else {
    titleEl.textContent = currentSelection.data?.label || 'Boundary';
  }
}

function setInspectorMode(mode) {
  inspectorMode = mode === 'drc' ? 'drc' : 'context';
  if (!inspectorOpen) setInspectorOpen(true);
  const hostEl = document.getElementById('inspect-host');
  const detailEl = document.getElementById('inspect-detail');
  const drcEl = document.getElementById('inspect-drc');
  if (inspectorMode === 'drc') {
    hostEl?.classList.add('hidden');
    detailEl?.classList.add('hidden');
    drcEl?.classList.remove('hidden');
  } else {
    drcEl?.classList.add('hidden');
    if (currentSelection) {
      hostEl?.classList.add('hidden');
      detailEl?.classList.remove('hidden');
    } else {
      detailEl?.classList.add('hidden');
      hostEl?.classList.remove('hidden');
    }
  }
  updateInspectorHeader();
  renderBreadcrumb(currentSelection);
}

function openDrawer(tabName) {
  if (tabName) activeDrawerTab = tabName;
  drawerOpen = true;
  const drawer = document.getElementById('bottom-drawer');
  const toggleBtn = document.getElementById('btn-drawer-toggle');
  if (drawer) drawer.classList.remove('collapsed');
  if (toggleBtn) toggleBtn.textContent = '▾';
  document.querySelectorAll('.drawer-tab').forEach(t => {
    t.classList.toggle('active', t.dataset.drawer === activeDrawerTab);
  });
  document.querySelectorAll('.drawer-panel').forEach(p => {
    p.classList.toggle('active', p.id === `drawer-${activeDrawerTab}`);
  });
  scheduleCanvasResize();
}

function closeDrawer() {
  drawerOpen = false;
  const drawer = document.getElementById('bottom-drawer');
  const toggleBtn = document.getElementById('btn-drawer-toggle');
  if (drawer) drawer.classList.add('collapsed');
  if (toggleBtn) toggleBtn.textContent = '▴';
  scheduleCanvasResize();
}

function toggleDrawer(tabName = null) {
  if (tabName && drawerOpen && activeDrawerTab === tabName) {
    closeDrawer();
  } else if (tabName) {
    openDrawer(tabName);
  } else if (drawerOpen) {
    closeDrawer();
  } else {
    openDrawer(activeDrawerTab);
  }
}

function switchTab(tabName) {
  if (tabName === 'inspect') {
    setInspectorMode('context');
  } else if (tabName === 'drc') {
    setInspectorMode('drc');
  } else if (tabName === 'probes') {
    openDrawer('logs');
  } else if (['console', 'logs', 'metrics', 'activity', 'files', 'system'].includes(tabName)) {
    openDrawer(tabName);
  }
}

function clearSelectionToHost() {
  currentSelection = null;
  if (blueprint) blueprint.selected = null;
  inspectorMode = 'context';
  renderInspector(null);
  if (liveTopology) renderOutlinerTree(currentFrameTopology());
}

// ============================================================================
// Declarative CAD Design Operations (Add / Edit / Freeze / Revoke / Deploy)
// ============================================================================
function setLayers(nextLayers, presetName = null) {
  activeLayers = { ...activeLayers, ...nextLayers };
  document.querySelectorAll('#layer-bar .layer-toggle').forEach(btn => {
    btn.classList.toggle('active', Boolean(activeLayers[btn.dataset.layer]));
  });
  document.querySelectorAll('#layer-bar .layer-preset').forEach(btn => {
    const allOn = activeLayers.network && activeLayers.filesystem && activeLayers.capabilities && activeLayers.observability && activeLayers.activity;
    const onlyNet = activeLayers.network && !activeLayers.filesystem && !activeLayers.capabilities && !activeLayers.observability && !activeLayers.activity;
    const onlyFs = !activeLayers.network && activeLayers.filesystem && !activeLayers.capabilities && !activeLayers.observability && !activeLayers.activity;
    const onlyObs = !activeLayers.network && !activeLayers.filesystem && !activeLayers.capabilities && activeLayers.observability && !activeLayers.activity;
    const onlyAct = !activeLayers.network && !activeLayers.filesystem && !activeLayers.capabilities && !activeLayers.observability && activeLayers.activity;
    const inferred = allOn ? 'all' : onlyNet ? 'net' : onlyFs ? 'fs' : onlyObs ? 'obs' : onlyAct ? 'act' : '';
    btn.classList.toggle('active', btn.dataset.preset === (presetName || inferred));
  });
  if (blueprint) {
    blueprint.setLayers(activeLayers);
    blueprint.fitToContent();
  }
}

function addSaasStack() {
  const defaultParent = (liveTopology?.zones || []).find(z => !isSystemZone(z))?.id || '0x0000000000000001';
  const stack = buildSaasStackPreset(defaultParent);
  const existing = new Set(designState.plannedZones.map(z => z.label.toLowerCase()));
  for (const z of stack) {
    if (!existing.has(z.label.toLowerCase())) {
      designState.plannedZones.push(z);
    }
  }
  cclDirty = false;
  setMode('design');
  recomputeBlueprint();
  blueprint.fitToContent();
  switchTab('drc');
}

function addPlannedZone(preset = {}) {
  const num = nextPlanSeq++;
  const defaultParent = (liveTopology?.zones || []).find(z => !isSystemZone(z))?.id || '0x0000000000000001';
  const label = preset.label || `Service-${num}`;
  const pz = normalizeZoneDecl({
    id: `planned:${slugifyZone(label)}-${num}`,
    parent: preset.parent || defaultParent,
    label,
    color: preset.color || '#10b981',
    principal: preset.principal || 'user',
    network_mode: preset.network_mode || 'web',
    shielded: preset.shielded ?? true,
    headless: preset.headless ?? true,
    ephemeral: preset.ephemeral ?? false,
    allow_write: preset.allow_write ?? true,
    require_hw: preset.require_hw ?? false,
    listen_first: preset.listen_first ?? 0,
    listen_last: preset.listen_last ?? 0,
    sub_path: preset.sub_path || '',
    is_planned: true,
  });
  designState.plannedZones.push(pz);
  cclDirty = false;
  setMode('design');
  recomputeBlueprint();
  blueprint.focusNode(pz.id);
  currentSelection = { type: 'zone', id: pz.id, data: { ...pz, _planned: true, _live: false } };
  renderInspector(currentSelection);
  switchTab('inspect');
}

function updatePlannedZone(id, patch) {
  const idx = designState.plannedZones.findIndex(z => z.id === id);
  if (idx < 0) return;
  designState.plannedZones[idx] = normalizeZoneDecl(designState.plannedZones[idx], { ...patch, is_planned: true });
  cclDirty = false;
  recomputeBlueprint();
}

function removePlannedZone(id) {
  designState.plannedZones = designState.plannedZones.filter(z => z.id !== id);
  cclDirty = false;
  if (currentSelection?.id === id) {
    currentSelection = null;
    if (blueprint) blueprint.selected = null;
    renderInspector(null);
  }
  recomputeBlueprint();
}

function discardDesignPlan() {
  designState = { plannedZones: [], freezeOverrides: {}, revokedIds: [], policyEdits: {} };
  cclParseErrors = [];
  cclDirty = false;
  recomputeBlueprint();
  if (activeMode === 'plan') setMode('live');
}

async function deployPlanToCuBit() {
  if (!currentPlan || currentPlan.totalActions === 0 || currentDRC.errorCount > 0) return;
  const summaryEl = document.getElementById('plan-summary');
  const deployBtn = document.getElementById('btn-plan-deploy');
  deployBtn.disabled = true;
  summaryEl.textContent = 'Deploying declarative plan to CuBit procmgr…';

  const failures = [];
  // 1. Spawn new Zones
  for (const pz of [...currentPlan.spawns]) {
    try {
      const { ok, data } = await apiJSON('/api/zones/spawn', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({
          parent: pz.parent,
          label: pz.label,
          color: pz.color,
          network: netModeOf(pz),
          shielded: Boolean(pz.shielded),
          headless: Boolean(pz.headless),
          ephemeral: Boolean(pz.ephemeral),
          allow_write: pz.allow_write !== false,
          require_hw: Boolean(pz.require_hw),
          port_first: Number(pz.listen_first || 0),
          port_last: Number(pz.listen_last || pz.listen_first || 0),
          sub_path: pz.sub_path || '',
          workload: pz.workload || '',
          restart: pz.restart || 'on-failure',
          persist: true,
        }),
      });
      if (ok && data.ok) {
        designState.plannedZones = designState.plannedZones.filter(x => x.id !== pz.id);
      } else {
        failures.push(`Spawn ${pz.label}: ${data.error || 'refused'}`);
      }
    } catch (err) {
      failures.push(`Spawn ${pz.label}: ${err.message}`);
    }
  }
  // 2. Freeze / Unfreeze
  for (const z of currentPlan.freezes) {
    const { ok, data } = await apiJSON('/api/zones/freeze', {
      method: 'POST',
      headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify({ domain: z.id }),
    });
    if (ok && data.ok) delete designState.freezeOverrides[z.id];
    else failures.push(`Freeze ${z.label}: ${data.error || 'refused'}`);
  }
  for (const z of currentPlan.unfreezes) {
    const { ok, data } = await apiJSON('/api/zones/unfreeze', {
      method: 'POST',
      headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify({ domain: z.id }),
    });
    if (ok && data.ok) delete designState.freezeOverrides[z.id];
    else failures.push(`Resume ${z.label}: ${data.error || 'refused'}`);
  }
  // 3. Revoke
  for (const z of currentPlan.revokes) {
    const { ok, data } = await apiJSON('/api/zones/revoke', {
      method: 'POST',
      headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify({ domain: z.id, label: z.label }),
    });
    if (ok && data.ok) designState.revokedIds = designState.revokedIds.filter(id => id !== z.id);
    else failures.push(`Revoke ${z.label}: ${data.error || 'refused'}`);
  }

  cclDirty = false;
  await pollTopology();
  if (failures.length) {
    summaryEl.textContent = `Partial deploy: ${failures.join('; ')}`;
  } else {
    setMode('live');
    setLens('capabilities');
  }
}

async function liveZoneAction(action, domainId) {
  const { ok, data } = await apiJSON(`/api/zones/${action}`, {
    method: 'POST',
    headers: { 'Content-Type': 'application/json' },
    body: JSON.stringify({ domain: domainId }),
  });
  if (!ok || !data.ok) {
    alert(data.error || `Zone ${action} refused by procmgr.`);
  }
  await pollTopology();
}

function syncFromCclText() {
  const editor = document.getElementById('ccl-source-editor');
  const statusEl = document.getElementById('ccl-source-status');
  const badge = document.getElementById('ccl-sync-badge');
  const res = parseBlueprintCCL(editor.value, liveTopology?.zones || []);
  cclParseErrors = res.errors;
  if (!res.ok) {
    statusEl.textContent = res.errors.join(' | ');
    statusEl.classList.add('err');
    badge.textContent = 'Syntax Error';
    recomputeBlueprint({ skipCclSync: true });
    return;
  }

  // Reconcile parsed zones into designState
  const liveUserZones = (liveTopology?.zones || []).filter(z => !isSystemZone(z));
  const liveById = new Map(liveUserZones.map(z => [z.id, z]));
  const keptLiveIds = new Set();
  const nextPlanned = [];
  const nextFreeze = {};
  const nextEdits = {};

  for (const pz of res.zones) {
    if (!pz.is_planned && liveById.has(pz.id)) {
      keptLiveIds.add(pz.id);
      const lz = liveById.get(pz.id);
      if (Boolean(pz.frozen) !== Boolean(lz.frozen)) nextFreeze[pz.id] = Boolean(pz.frozen);
      if (netModeOf(pz) !== netModeOf(lz) || Boolean(pz.shielded) !== Boolean(lz.shielded) ||
          Boolean(pz.allow_write) !== Boolean(lz.allow_write !== false)) {
        nextEdits[pz.id] = pz;
      }
    } else {
      nextPlanned.push(pz);
    }
  }
  const nextRevoked = liveUserZones.filter(z => !keptLiveIds.has(z.id)).map(z => z.id);
  designState = {
    plannedZones: nextPlanned,
    freezeOverrides: nextFreeze,
    revokedIds: nextRevoked,
    policyEdits: nextEdits,
  };
  cclDirty = false;
  statusEl.textContent = `Parsed ${res.zones.length} Trust Zone declaration(s) cleanly into Blueprint CAD.`;
  statusEl.classList.remove('err');
  badge.textContent = 'Synced';
  recomputeBlueprint({ skipCclSync: true });
}

// ============================================================================
// Left Outliner Tree, Macro->Micro Breadcrumb & Host Overview
// ============================================================================
function renderBreadcrumb(sel) {
  const nav = document.getElementById('nav-breadcrumb');
  if (!nav) return;
  const crumbs = [{ label: 'CuBit Host', active: !sel && inspectorMode !== 'drc', fn: () => clearSelectionToHost() }];

  if (inspectorMode === 'drc') {
    crumbs.push({ label: 'DRC Linter', active: true, fn: () => setInspectorMode('drc') });
  } else if (sel) {
    if (sel.type === 'zone') {
      const z = currentEffectiveZones.find(x => x.id === sel.id) || sel.data;
      crumbs.push({ label: z?.label || sel.id, active: true, fn: () => blueprint.focusNode(sel.id) });
    } else if (sel.type === 'proc') {
      const p = sel.data || {};
      const parentZone = currentEffectiveZones.find(x => x.id === (sel.zoneId || p.domain));
      if (parentZone) {
        crumbs.push({
          label: parentZone.label,
          active: false,
          fn: () => {
            blueprint.focusNode(parentZone.id);
            renderInspector({ type: 'zone', id: parentZone.id, data: parentZone });
          },
        });
      }
      crumbs.push({ label: p.name || `PID ${sel.id}`, active: true, fn: () => {} });
    } else if (sel.type === 'peer') {
      crumbs.push({ label: sel.data?.name || 'Bridge Peer', active: true, fn: () => {} });
    } else {
      crumbs.push({ label: sel.data?.label || 'Boundary', active: true, fn: () => {} });
    }
  }

  nav.innerHTML = '';
  crumbs.forEach((c, idx) => {
    if (idx > 0) {
      const sep = document.createElement('span');
      sep.className = 'crumb-sep';
      sep.textContent = '›';
      nav.appendChild(sep);
    }
    const btn = document.createElement('button');
    btn.className = `crumb${c.active ? ' active' : ''}`;
    btn.textContent = c.label;
    btn.addEventListener('click', c.fn);
    nav.appendChild(btn);
  });
}

function collectVolumeSummaries(topo) {
  const volMap = new Map();
  const addMount = (rawPath, fromLabel, mode) => {
    const p = String(rawPath || '').trim();
    if (!p) return;
    const m = /^(@[a-zA-Z0-9_:-]+(?:\/[^/\s]+)?)/.exec(p);
    const root = m ? m[1] : p.split('/').slice(0, 2).join('/') || p;
    if (!volMap.has(root)) volMap.set(root, { path: root, mounts: [], hasRW: false });
    const entry = volMap.get(root);
    if (!entry.mounts.some(x => x.fromLabel === fromLabel && x.mode === mode)) {
      entry.mounts.push({ fromLabel, mode });
    }
    if (mode === 'RW') entry.hasRW = true;
  };
  for (const p of (topo.processes || [])) {
    for (const f of parseFsSummary(p.fs_summary)) {
      addMount(f.path, p.name, f.mode || 'RO');
    }
  }
  for (const z of currentEffectiveZones) {
    if (z.storage_root && !z._revoked) {
      addMount(z.storage_root, `${z.label} Zone`, z.allow_write === false ? 'RO' : 'RW');
    }
  }
  return [...volMap.values()].sort((a, b) => a.path.localeCompare(b.path));
}

function renderOutlinerTree(topo) {
  const q = treeQuery.trim().toLowerCase();
  const procs = topo.processes || [];
  const workloads = topo.workloads || [];
  const sockets = topo.sockets || [];
  const sessions = topo.sessions || [];
  const viewer = topo.viewer || {};
  const activity = topo.activity || [];

  // Default: expand non-system zones on initial load so user workloads are immediately visible
  if (!initializedTreeDefaults && currentEffectiveZones.length > 0) {
    initializedTreeDefaults = true;
    for (const z of currentEffectiveZones) {
      if (!isSystemZone(z)) expandedTreeZones.add(z.id);
    }
  }

  // 1. Trust Zones -> Supervised Workloads & Live Processes
  const zEl = document.getElementById('tree-zones');
  const zBadge = document.getElementById('tree-zones-badge');
  if (zEl) {
    zEl.innerHTML = '';
    let visibleZones = 0;
    for (const z of currentEffectiveZones) {
      const zProcs = procs.filter(p => p.domain === z.id);
      const zWls = workloads.filter(w => w.domain === z.id);
      const zoneMatches = !q || z.label.toLowerCase().includes(q) || z.id.toLowerCase().includes(q);
      const matchingProcs = q ? zProcs.filter(p => (p.name || '').toLowerCase().includes(q) || String(p.pid).includes(q)) : zProcs;
      const matchingWls = q ? zWls.filter(w => (w.program || '').toLowerCase().includes(q)) : zWls;

      if (q && !zoneMatches && matchingProcs.length === 0 && matchingWls.length === 0) continue;
      visibleZones++;

      const isExpanded = q ? true : expandedTreeZones.has(z.id);
      const hasChildren = (zoneMatches ? zProcs.length + zWls.length : matchingProcs.length + matchingWls.length) > 0;
      const isSelected = currentSelection?.type === 'zone' && currentSelection.id === z.id && inspectorMode === 'context';
      const drcCount = (currentDRC.byZone.get(z.id) || []).length;

      let tagHtml = '';
      if (z._planned) tagHtml = '<span class="tree-tag plan">PLAN</span>';
      else if (z._revoked) tagHtml = '<span class="tree-tag err">DEL</span>';
      else if (z.frozen) tagHtml = '<span class="tree-tag warn">FRZ</span>';
      else if (z.shielded) tagHtml = '<span class="tree-tag shield">SHD</span>';

      const row = document.createElement('div');
      row.className = `tree-row${isSelected ? ' selected' : ''}`;
      row.innerHTML = `
        <div class="tree-row-left">
          <button class="tree-chevron" title="Expand / collapse">${hasChildren ? (isExpanded ? '▾' : '▸') : '·'}</button>
          <span class="tree-dot" style="background:${escapeHtml(z.color || '#38bdf8')};"></span>
          <span class="tree-name">${escapeHtml(z.label)}</span>
        </div>
        <span class="tree-meta">${tagHtml}${drcCount ? `<span class="tree-tag warn">⚠${drcCount}</span>` : ''}<span>${zProcs.length}p</span></span>
      `;
      row.querySelector('.tree-chevron').addEventListener('click', (e) => {
        e.stopPropagation();
        if (!hasChildren) return;
        if (expandedTreeZones.has(z.id)) expandedTreeZones.delete(z.id);
        else expandedTreeZones.add(z.id);
        renderOutlinerTree(topo);
      });
      row.addEventListener('click', () => {
        inspectorMode = 'context';
        blueprint.focusNode(z.id);
        renderInspector({ type: 'zone', id: z.id, data: z });
        renderOutlinerTree(topo);
      });
      zEl.appendChild(row);

      if (isExpanded && hasChildren) {
        const kids = document.createElement('div');
        kids.className = 'tree-children';
        const showWls = zoneMatches ? zWls : matchingWls;
        const showProcs = zoneMatches ? zProcs : matchingProcs;

        for (const w of showWls) {
          const wRow = document.createElement('div');
          wRow.className = 'tree-row tree-child';
          wRow.innerHTML = `
            <div class="tree-row-left">
              <span class="tree-glyph" style="color:var(--green);">⚡</span>
              <span class="tree-name">${escapeHtml(w.program)}</span>
            </div>
            <span class="tree-meta"><span class="tree-tag ${w.state === 'running' ? 'plan' : 'warn'}">${escapeHtml(w.state.slice(0, 3))}</span></span>
          `;
          wRow.addEventListener('click', () => {
            inspectorMode = 'context';
            blueprint.focusNode(z.id);
            renderInspector({ type: 'zone', id: z.id, data: z });
            renderOutlinerTree(topo);
          });
          kids.appendChild(wRow);
        }

        for (const p of showProcs) {
          const pSel = currentSelection?.type === 'proc' && currentSelection.id === p.pid && inspectorMode === 'context';
          const pRow = document.createElement('div');
          pRow.className = `tree-row tree-child${pSel ? ' selected' : ''}`;
          pRow.innerHTML = `
            <div class="tree-row-left">
              <span class="tree-glyph">•</span>
              <span class="tree-name">${escapeHtml(p.name)}</span>
            </div>
            <span class="tree-meta">#${p.pid}</span>
          `;
          pRow.addEventListener('click', () => {
            inspectorMode = 'context';
            renderInspector({ type: 'proc', id: p.pid, zoneId: z.id, data: p });
            renderOutlinerTree(topo);
          });
          kids.appendChild(pRow);
        }
        zEl.appendChild(kids);
      }
    }
    if (visibleZones === 0) {
      zEl.innerHTML = '<div class="tree-empty">No matching Trust Zones</div>';
    }
    if (zBadge) zBadge.textContent = String(currentEffectiveZones.length);
  }

  // 2. Network & Sockets (live netstack.svc)
  const sEl = document.getElementById('tree-sockets');
  const sBadge = document.getElementById('tree-socks-badge');
  if (sEl) {
    const filteredSocks = sockets.filter(s => {
      if (!q) return true;
      const desc = `${s.proto} ${s.local_ip}:${s.local_port} ${s.remote_ip}:${s.remote_port} ${s.state}`.toLowerCase();
      return desc.includes(q);
    });
    if (sBadge) sBadge.textContent = String(sockets.length);
    sEl.innerHTML = '';
    if (!filteredSocks.length) {
      sEl.innerHTML = `<div class="tree-empty">${sockets.length ? 'No matching sockets' : 'No active sockets'}</div>`;
    } else {
      for (const s of filteredSocks.slice(0, 24)) {
        const isEstab = s.state === 'ESTABLISHED';
        const isListen = s.state === 'LISTEN';
        const label = isListen ? `:${s.local_port}` : `:${s.local_port}→${s.remote_ip}:${s.remote_port}`;
        const row = document.createElement('div');
        row.className = 'tree-row';
        row.innerHTML = `
          <div class="tree-row-left">
            <span class="tree-glyph" style="color:${isEstab ? 'var(--green)' : isListen ? 'var(--accent-2)' : 'var(--text-dim)'};">⇄</span>
            <span class="tree-name" style="font-family:var(--mono);font-size:11px;">${escapeHtml(s.proto.toUpperCase())} ${escapeHtml(label)}</span>
          </div>
          <span class="tree-meta"><span class="tree-tag ${isEstab ? 'plan' : isListen ? 'shield' : ''}">${escapeHtml(s.state.slice(0, 6))}</span></span>
        `;
        row.addEventListener('click', () => {
          inspectorMode = 'context';
          renderInspector({ type: 'resource', id: 'res:ingress', data: { kind: 'ingress', label: 'Network & Live Sockets', listeners: [] } });
          renderOutlinerTree(topo);
        });
        sEl.appendChild(row);
      }
    }
  }

  // 3. Storage & Volumes
  const vEl = document.getElementById('tree-volumes');
  const vBadge = document.getElementById('tree-vols-badge');
  if (vEl) {
    const vols = collectVolumeSummaries(topo);
    const filteredVols = vols.filter(v => !q || v.path.toLowerCase().includes(q));
    if (vBadge) vBadge.textContent = String(vols.length);
    vEl.innerHTML = '';
    if (!filteredVols.length) {
      vEl.innerHTML = '<div class="tree-empty">No matching volumes</div>';
    } else {
      for (const v of filteredVols) {
        const isSel = currentSelection?.type === 'resource' && currentSelection.data?.path === v.path && inspectorMode === 'context';
        const row = document.createElement('div');
        row.className = `tree-row${isSel ? ' selected' : ''}`;
        row.innerHTML = `
          <div class="tree-row-left">
            <span class="tree-glyph" style="color:var(--violet);">◫</span>
            <span class="tree-name" style="font-family:var(--mono);font-size:11px;">${escapeHtml(v.path)}</span>
          </div>
          <span class="tree-meta"><span class="tree-tag ${v.hasRW ? 'shield' : ''}">${v.hasRW ? 'RW' : 'RO'}</span><span>${v.mounts.length}</span></span>
        `;
        row.addEventListener('click', () => {
          inspectorMode = 'context';
          renderInspector({ type: 'resource', id: `vol:${v.path}`, data: { kind: 'volume', label: `Volume ${v.path}`, path: v.path, mounts: v.mounts } });
          renderOutlinerTree(topo);
        });
        vEl.appendChild(row);
      }
    }
  }

  // 4. Security, Principals & Audit
  const secEl = document.getElementById('tree-security');
  const secBadge = document.getElementById('tree-sec-badge');
  if (secEl) {
    if (secBadge) secBadge.textContent = String(sessions.length);
    secEl.innerHTML = '';
    for (const s of sessions) {
      if (q && !(s.name || '').toLowerCase().includes(q)) continue;
      const canRevoke = Boolean(viewer.can_mutate_zones) && !s.revoked && s.fp && s.fp !== viewer.fp;
      const row = document.createElement('div');
      row.className = 'tree-row';
      row.innerHTML = `
        <div class="tree-row-left">
          <span class="tree-glyph" style="color:#f472b6;">👤</span>
          <span class="tree-name">${escapeHtml(s.name)}</span>
        </div>
        <span class="tree-meta">
          ${s.revoked ? '<span class="tree-tag err">REV</span>' : `<span class="tree-tag">${escapeHtml(s.auth)}</span>`}
          ${canRevoke ? `<button class="tree-mini-btn" data-tree-revoke="${escapeHtml(s.fp)}" data-tree-name="${escapeHtml(s.name)}" title="Revoke session">×</button>` : ''}
        </span>
      `;
      row.querySelector('[data-tree-revoke]')?.addEventListener('click', (e) => {
        e.stopPropagation();
        revokeRemoteSession(s.fp, s.name);
      });
      row.addEventListener('click', () => {
        blueprint.focusNode('peer:bridge');
        openDrawer('activity');
      });
      secEl.appendChild(row);
    }

    // Quick-jump DRC Linter row
    const drcRow = document.createElement('div');
    drcRow.className = `tree-row${inspectorMode === 'drc' ? ' selected' : ''}`;
    const drcTag = currentDRC.errorCount > 0
      ? `<span class="tree-tag err">${currentDRC.errorCount} ERR</span>`
      : currentDRC.warnCount > 0
      ? `<span class="tree-tag warn">${currentDRC.warnCount} WARN</span>`
      : '<span class="tree-tag plan">CLEAN</span>';
    drcRow.innerHTML = `
      <div class="tree-row-left">
        <span class="tree-glyph" style="color:var(--green);">✓</span>
        <span class="tree-name">DRC Linter</span>
      </div>
      <span class="tree-meta">${drcTag}</span>
    `;
    drcRow.addEventListener('click', () => setInspectorMode('drc'));
    secEl.appendChild(drcRow);

    // Quick-jump Activity & Audit row
    const deniedCnt = activity.filter(a => a.outcome === 'denied').length;
    const actRow = document.createElement('div');
    actRow.className = 'tree-row';
    actRow.innerHTML = `
      <div class="tree-row-left">
        <span class="tree-glyph" style="color:var(--accent);">▤</span>
        <span class="tree-name">Audit Log</span>
      </div>
      <span class="tree-meta">${deniedCnt > 0 ? `<span class="tree-tag err">${deniedCnt} DEN</span>` : `<span>${activity.length}</span>`}</span>
    `;
    actRow.addEventListener('click', () => openDrawer('activity'));
    secEl.appendChild(actRow);
  }
}

function renderHostOverview(topo) {
  const hostEl = document.getElementById('inspect-host');
  if (!hostEl) return;
  const ht = topo.host_telemetry || {};
  const viewer = topo.viewer || {};
  const procs = topo.processes || [];
  const sockets = topo.sockets || [];
  const up = humanize(UNITS.Milliseconds, topo.uptime_ms || 0);

  const cpuPct = ht.cpu_available ? Math.max(0, Math.min(100, Number(ht.cpu_pct || 0))) : 0;
  const ramPct = ht.ram_total_bytes ? Math.max(0, Math.min(100, Number(ht.ram_used_pct || 0))) : 0;
  const ramUsed = (ht.ram_total_bytes || 0) > (ht.ram_free_bytes || 0) ? (ht.ram_total_bytes - ht.ram_free_bytes) : 0;
  const cpus = Array.isArray(ht.cpus) ? ht.cpus : [];

  const posture = viewer.can_adhoc_dev ? 'Ad-Hoc Dev'
    : viewer.can_mutate_zones ? 'Ops / Mutate'
    : 'Read-Only Observe';
  const visLabel = viewer.visibility === 'zone' ? 'Zone-Scoped' : 'Host-Wide';
  const caps = [
    ['Observe', viewer.can_observe],
    ['Files', viewer.can_files],
    ['Builds', viewer.can_builds],
    ['Zone Control', viewer.can_mutate_zones],
    ['Deploy', viewer.can_deploy],
    ['Capture', viewer.can_capture],
    ['Ad-Hoc Dev', viewer.can_adhoc_dev],
  ];

  const drcStatus = currentDRC.errorCount > 0
    ? `<span class="cap-badge danger">${currentDRC.errorCount} Errors · ${currentDRC.warnCount} Warn</span>`
    : currentDRC.warnCount > 0
    ? `<span class="cap-badge warn">${currentDRC.warnCount} Warnings</span>`
    : '<span class="cap-badge planned">Clean (0 Issues)</span>';

  hostEl.innerHTML = `
    <div class="meter-card">
      <div class="panel-head">
        <h3>Live Host Telemetry</h3>
        <span class="entity-meta">up ${escapeHtml(up)}</span>
      </div>
      <div class="meter-row">
        <div class="meter-head"><span>Host CPU</span><strong>${ht.cpu_available ? `${cpuPct}%` : '—'}</strong></div>
        <div class="meter-track"><div class="meter-fill ${cpuPct > 85 ? 'danger' : cpuPct > 65 ? 'warn' : ''}" style="width:${cpuPct}%"></div></div>
        ${cpus.length ? `<div class="core-bars">${cpus.map((c, i) => `
          <div class="core-bar-item">
            <div class="core-bar-label"><span>C${i}</span><b>${c}%</b></div>
            <div class="core-bar-track"><div class="core-bar-fill" style="width:${Math.min(100, c)}%"></div></div>
          </div>
        `).join('')}</div>` : ''}
      </div>
      <div class="meter-row">
        <div class="meter-head">
          <span>Physical RAM</span>
          <strong>${ht.ram_total_bytes ? `${humanize(UNITS.Bytes, ramUsed)} / ${humanize(UNITS.Bytes, ht.ram_total_bytes)} (${ramPct}%)` : '—'}</strong>
        </div>
        <div class="meter-track"><div class="meter-fill mem ${ramPct > 90 ? 'danger' : ''}" style="width:${ramPct}%"></div></div>
      </div>
      <div class="kv-grid" style="margin:2px 0 0;">
        <span class="kv-k">Trust Zones</span><span class="kv-v">${currentEffectiveZones.length}</span>
        <span class="kv-k">Processes</span><span class="kv-v">${procs.length}</span>
        <span class="kv-k">Live Sockets</span><span class="kv-v">${ht.active_sockets ?? sockets.length} (drops: ${ht.net_drops ?? 0})</span>
      </div>
    </div>

    <div class="panel-group">
      <div class="panel-head">
        <h3>Your Trust Domain Scope</h3>
        <span class="pill pill-tls">${escapeHtml(visLabel)}</span>
      </div>
      <div class="muted" style="margin:0;">${escapeHtml(posture)} · ${viewer.auth === 'mtls' ? 'TLS 1.3 mTLS' : 'Enrolled Session'}</div>
      <div class="badge-row">
        ${caps.map(([name, ok]) => `<span class="cap-badge ${ok ? 'planned' : 'locked'}">${ok ? '✓' : '🔒'} ${escapeHtml(name)}</span>`).join('')}
      </div>
    </div>

    <div class="panel-group">
      <div class="panel-head">
        <h3>Architecture DRC</h3>
        ${drcStatus}
      </div>
      <div class="action-bar" style="margin-top:2px;">
        <button id="host-btn-drc" class="btn btn-xs">Open DRC Linter</button>
        <button id="host-btn-add-zone" class="btn btn-xs btn-primary">+ Design Zone</button>
        <button id="host-btn-add-saas" class="btn btn-xs btn-accent">+ 3-Tier SaaS</button>
      </div>
    </div>

    <div class="panel-group">
      <div class="panel-head">
        <h3>Workbench Drawers</h3>
      </div>
      <div class="action-bar" style="margin-top:2px;">
        <button id="host-btn-console" class="btn btn-xs">CCL Console</button>
        <button id="host-btn-logs" class="btn btn-xs">Typed Logs</button>
        <button id="host-btn-metrics" class="btn btn-xs">Metrics</button>
        <button id="host-btn-files" class="btn btn-xs">Workspace Files</button>
      </div>
    </div>
  `;

  hostEl.querySelector('#host-btn-drc')?.addEventListener('click', () => setInspectorMode('drc'));
  hostEl.querySelector('#host-btn-add-zone')?.addEventListener('click', () => addPlannedZone());
  hostEl.querySelector('#host-btn-add-saas')?.addEventListener('click', () => addSaasStack());
  hostEl.querySelector('#host-btn-console')?.addEventListener('click', () => openDrawer('console'));
  hostEl.querySelector('#host-btn-logs')?.addEventListener('click', () => { openDrawer('logs'); fetchLogs(); });
  hostEl.querySelector('#host-btn-metrics')?.addEventListener('click', () => openDrawer('metrics'));
  hostEl.querySelector('#host-btn-files')?.addEventListener('click', () => openDrawer('files'));
}

function renderDRCList() {
  const list = document.getElementById('drc-list');
  if (!list) return;
  if (!currentDRC.findings.length) {
    list.innerHTML = '<div class="drc-empty">All Infrastructure Design Rules Passed (0 Errors, 0 Warnings).</div>';
    return;
  }
  list.innerHTML = '';
  for (const f of currentDRC.findings) {
    const card = document.createElement('div');
    card.className = `drc-card sev-${f.severity}`;
    card.innerHTML = `
      <div class="drc-card-head">
        <span class="drc-rule">${escapeHtml(f.rule)}</span>
        <span class="entity-meta">${f.severity.toUpperCase()}</span>
      </div>
      <div class="drc-title">${escapeHtml(f.title)}</div>
      <div class="drc-detail">${escapeHtml(f.detail)}</div>
      ${f.fixLabel ? `<div class="drc-foot"><button class="btn btn-xs btn-primary" data-fix="1">${escapeHtml(f.fixLabel)}</button></div>` : ''}
    `;
    card.addEventListener('click', (e) => {
      if (e.target.closest('[data-fix]')) return;
      if (f.targetType === 'zone' && f.targetId) {
        blueprint.focusNode(f.targetId);
      }
    });
    const fixBtn = card.querySelector('[data-fix]');
    if (fixBtn && f.fixAction) {
      fixBtn.addEventListener('click', (e) => {
        e.stopPropagation();
        applyDrcFix(f.fixAction);
      });
    }
    list.appendChild(card);
  }
}

function applyDrcFix(action) {
  if (!action) return;
  if (action.type === 'patch_planned') {
    updatePlannedZone(action.id, action.patch);
  } else if (action.type === 'freeze_zone') {
    liveZoneAction('freeze', action.id);
  } else if (action.type === 'unfreeze_zone') {
    liveZoneAction('unfreeze', action.id);
  } else if (action.type === 'set_mode') {
    setMode(action.mode);
  }
}

function renderInspector(sel) {
  currentSelection = sel;
  const hostEl = document.getElementById('inspect-host');
  const detail = document.getElementById('inspect-detail');
  const drcEl = document.getElementById('inspect-drc');
  if (!sel) {
    if (inspectorMode !== 'drc') {
      hostEl?.classList.remove('hidden');
      detail?.classList.add('hidden');
      drcEl?.classList.add('hidden');
    }
    updateInspectorHeader();
    renderBreadcrumb(null);
    return;
  }
  if (inspectorMode === 'context') {
    hostEl?.classList.add('hidden');
    drcEl?.classList.add('hidden');
    detail?.classList.remove('hidden');
  }
  updateInspectorHeader();
  renderBreadcrumb(sel);

  if (sel.type === 'zone') {
    const z = currentEffectiveZones.find(x => x.id === sel.id) || sel.data;
    const isSys = isSystemZone(z);
    const procs = (currentFrameTopology()?.processes || []).filter(p => p.domain === z.id);
    const zFindings = currentDRC.byZone.get(z.id) || [];
    const nm = netModeOf(z);

    const badges = [];
    if (z._planned) badges.push('<span class="cap-badge planned">PLANNED +</span>');
    if (z._revoked) badges.push('<span class="cap-badge danger">MARKED FOR REVOKE</span>');
    if (z.frozen) badges.push('<span class="cap-badge frozen">FROZEN</span>');
    if (z.shielded) badges.push('<span class="cap-badge shielded">SHIELDED</span>');
    if (z.headless || z.allow_desktop === false) badges.push('<span class="cap-badge">HEADLESS</span>');
    if (nm === 'full') badges.push('<span class="cap-badge">WAN + LAN</span>');
    else if (nm === 'web') badges.push('<span class="cap-badge">PUBLIC WEB</span>');
    else badges.push('<span class="cap-badge">OFFLINE</span>');
    if (z.roles?.secrets) badges.push('<span class="cap-badge warn">SECRETS VAULT</span>');
    if (z.allow_debug || z.roles?.debug) badges.push('<span class="cap-badge warn">DEBUG</span>');

    detail.innerHTML = `
      <div class="panel-head">
        <h3>${escapeHtml(z.label)} Zone</h3>
        <button id="btn-inspect-back" class="btn btn-xs">← Host</button>
      </div>
      <div class="badge-row">${badges.join('')}</div>
      <div class="kv-grid">
        <span class="kv-k">Domain ID</span><span class="kv-v">${escapeHtml(z.id)}</span>
        <span class="kv-k">Principal</span><span class="kv-v">${escapeHtml((z.principal || 'user').toUpperCase())}</span>
        <span class="kv-k">Storage Root</span><span class="kv-v">${escapeHtml(z.storage_root || '—')}</span>
        <span class="kv-k">Storage Mode</span><span class="kv-v">${z.allow_write === false ? 'Read-Only' : (z.ephemeral ? 'Ephemeral RW' : 'Read/Write')}</span>
        <span class="kv-k">Listen Ports</span><span class="kv-v">${z.listen_first > 0 ? `:${z.listen_first}${z.listen_last > z.listen_first ? '-' + z.listen_last : ''}` : 'None'}</span>
        <span class="kv-k">Processes</span><span class="kv-v">${procs.length}</span>
        ${z.basis ? `<span class="kv-k">Policy Basis</span><span class="kv-v">${escapeHtml(z.basis)}</span>` : ''}
      </div>
      ${zFindings.length ? `<div class="muted-note" style="margin:4px 0;cursor:pointer;" id="zone-drc-link">⚠ DRC: ${zFindings.length} finding(s) on this Zone — click to inspect</div>` : ''}
      <div class="action-bar" id="zone-actions"></div>
      <div id="zone-design-slot"></div>
      <div id="zone-workloads-slot"></div>
      <h3 style="margin-top:10px;">Processes (${procs.length})</h3>
      <div class="entity-list" id="zone-procs-list"></div>
    `;

    detail.querySelector('#zone-drc-link')?.addEventListener('click', () => setInspectorMode('drc'));
    detail.querySelector('#btn-inspect-back').addEventListener('click', () => clearSelectionToHost());

    const actBar = detail.querySelector('#zone-actions');
    if (z._planned) {
      const rem = document.createElement('button');
      rem.className = 'btn btn-xs btn-danger';
      rem.textContent = 'Remove from Plan';
      rem.addEventListener('click', () => removePlannedZone(z.id));
      actBar.appendChild(rem);

      const dep = document.createElement('button');
      dep.className = 'btn btn-xs btn-primary';
      dep.textContent = 'Review & Deploy';
      dep.addEventListener('click', () => setMode('plan'));
      actBar.appendChild(dep);
    } else if (!isSys) {
      const frz = document.createElement('button');
      frz.className = 'btn btn-xs';
      frz.textContent = z.frozen ? 'Resume Zone' : 'Freeze Zone';
      frz.addEventListener('click', () => liveZoneAction(z.frozen ? 'unfreeze' : 'freeze', z.id));
      actBar.appendChild(frz);

      const rev = document.createElement('button');
      rev.className = 'btn btn-xs btn-danger';
      rev.textContent = z._revoked ? 'Undo Revoke' : (activeMode === 'live' ? 'Revoke Now' : 'Plan Revoke');
      rev.addEventListener('click', () => {
        if (activeMode === 'live') {
          if (confirm(`Revoke Zone "${z.label}" immediately?`)) liveZoneAction('revoke', z.id);
        } else {
          if (z._revoked) designState.revokedIds = designState.revokedIds.filter(id => id !== z.id);
          else designState.revokedIds.push(z.id);
          cclDirty = false;
          recomputeBlueprint();
        }
      });
      actBar.appendChild(rev);
    }

    const copyBtn = document.createElement('button');
    copyBtn.className = 'btn btn-xs';
    copyBtn.textContent = 'Copy .ccl';
    copyBtn.addEventListener('click', () => navigator.clipboard?.writeText(serializeZoneCCL(z)));
    actBar.appendChild(copyBtn);

    // Declarative Spec Editor for Planned Zones
    if (z._planned) {
      const slot = detail.querySelector('#zone-design-slot');
      slot.innerHTML = `
        <div class="spec-form">
          <div class="spec-row"><label>Label</label><input id="sp-label" class="input-sm" value="${escapeHtml(z.label)}" maxlength="24"></div>
          <div class="spec-row"><label>Color</label><input id="sp-color" type="color" value="${escapeHtml(z.color || '#10b981')}" style="height:26px;background:none;border:none;"></div>
          <div class="spec-row"><label>Network</label>
            <select id="sp-net" class="input-sm">
              <option value="none" ${nm === 'none' ? 'selected' : ''}>Offline (None)</option>
              <option value="web" ${nm === 'web' ? 'selected' : ''}>Public Web (No LAN)</option>
              <option value="full" ${nm === 'full' ? 'selected' : ''}>Full (WAN + LAN)</option>
            </select>
          </div>
          <div class="spec-row"><label>Listen Port</label><input id="sp-port" class="input-sm" type="number" min="0" max="65535" value="${Number(z.listen_first || 0)}" placeholder="0 (none) or 443"></div>
          <div class="spec-row"><label>Connect Ports</label><input id="sp-conn" class="input-sm" value="${escapeHtml(z.connect_ports || '')}" placeholder="e.g. 8080, 5432"></div>
          <div class="spec-row"><label>Storage Root</label><input id="sp-root" class="input-sm" value="${escapeHtml(z.storage_root || '')}" placeholder="@data/app"></div>
          <div class="spec-row"><label>Sub-Path</label><input id="sp-subpath" class="input-sm" value="${escapeHtml(z.sub_path || '')}" placeholder="optional (e.g. blog)"></div>
          <div class="spec-row"><label>Build Target</label><input id="sp-comp" class="input-sm" value="${escapeHtml(z.component || '')}" placeholder="ccl-build component"></div>
          <div class="spec-row"><label>Workload</label><input id="sp-workload" class="input-sm" value="${escapeHtml(z.workload || '')}" placeholder="e.g. sleep.app"></div>
          <div class="spec-row"><label>Restart Policy</label>
            <select id="sp-restart" class="input-sm">
              <option value="always" ${(z.restart || '') === 'always' ? 'selected' : ''}>Always</option>
              <option value="on-failure" ${(z.restart || 'on-failure') === 'on-failure' ? 'selected' : ''}>On Failure</option>
              <option value="never" ${(z.restart || '') === 'never' ? 'selected' : ''}>Never</option>
            </select>
          </div>
          <div class="spec-checks">
            <label><input id="sp-shielded" type="checkbox" ${z.shielded ? 'checked' : ''}> Shielded</label>
            <label><input id="sp-headless" type="checkbox" ${z.headless ? 'checked' : ''}> Headless</label>
            <label><input id="sp-write" type="checkbox" ${z.allow_write !== false ? 'checked' : ''}> Writable FS</label>
            <label><input id="sp-ephem" type="checkbox" ${z.ephemeral ? 'checked' : ''}> Ephemeral</label>
            <label><input id="sp-hw" type="checkbox" ${z.require_hw ? 'checked' : ''}> HW Key Floor</label>
          </div>
          ${z.component ? `<div class="action-bar"><button id="sp-build-btn" class="btn btn-xs btn-primary">Build "${escapeHtml(z.component)}" Now</button></div>` : ''}
        </div>
      `;
      const buildBtn = slot.querySelector('#sp-build-btn');
      if (buildBtn) {
        buildBtn.addEventListener('click', () => {
          document.getElementById('job-component').value = z.component;
          switchTab('system');
          startBuildJob();
        });
      }
      const bindSpec = () => {
        const net = slot.querySelector('#sp-net').value;
        const port = Math.max(0, Math.min(65535, parseInt(slot.querySelector('#sp-port').value || '0', 10) || 0));
        updatePlannedZone(z.id, {
          label: slot.querySelector('#sp-label').value.trim() || z.label,
          color: slot.querySelector('#sp-color').value,
          network_mode: net,
          allow_net: net !== 'none',
          allow_lan: net === 'full',
          listen_first: port,
          listen_last: port,
          connect_ports: slot.querySelector('#sp-conn').value.trim(),
          storage_root: slot.querySelector('#sp-root').value.trim() || z.storage_root,
          sub_path: slot.querySelector('#sp-subpath').value.trim(),
          component: slot.querySelector('#sp-comp').value.trim(),
          workload: slot.querySelector('#sp-workload').value.trim(),
          restart: slot.querySelector('#sp-restart').value,
          shielded: slot.querySelector('#sp-shielded').checked,
          headless: slot.querySelector('#sp-headless').checked,
          allow_desktop: !slot.querySelector('#sp-headless').checked,
          allow_write: slot.querySelector('#sp-write').checked,
          ephemeral: slot.querySelector('#sp-ephem').checked,
          require_hw: slot.querySelector('#sp-hw').checked,
        });
      };
      slot.querySelectorAll('input, select').forEach(el => el.addEventListener('change', bindSpec));
    } else if (!isSys) {
      const wlSlot = detail.querySelector('#zone-workloads-slot');
      const wls = (currentFrameTopology()?.workloads || []).filter(w => w.domain === z.id);
      const canMut = Boolean(liveTopology?.viewer?.can_mutate_zones);
      wlSlot.innerHTML = `
        <h3 style="margin-top:10px;">Supervised Workloads (${wls.length})</h3>
        <div class="entity-list" id="zone-wl-list">
          ${wls.map(w => `
            <div class="entity-item">
              <span class="entity-name">${escapeHtml(w.program)} <span class="cap-badge ${w.state === 'running' ? 'planned' : 'warn'}">${escapeHtml(w.state.toUpperCase())}</span></span>
              <span class="entity-meta">${escapeHtml(w.policy)} · restarts:${w.restarts}${canMut && w.state === 'running' ? ` <button class="btn btn-xs btn-danger" data-stop-wl="${w.id}">Stop</button>` : ''}</span>
            </div>
          `).join('') || '<div class="muted">No supervised workloads in this Zone.</div>'}
        </div>
        ${canMut ? `<div class="action-bar" style="margin-top:6px;"><button id="btn-launch-wl" class="btn btn-xs btn-primary">+ Launch sleep.app</button></div>` : ''}
      `;
      wlSlot.querySelectorAll('[data-stop-wl]').forEach(btn => {
        btn.addEventListener('click', async (e) => {
          e.stopPropagation();
          await apiJSON(`/api/workloads?id=${btn.dataset.stopWl}`, { method: 'DELETE' });
          pollTopology();
        });
      });
      const launchBtn = wlSlot.querySelector('#btn-launch-wl');
      if (launchBtn) {
        launchBtn.addEventListener('click', async () => {
          const prog = prompt('Signed workload binary to supervise in this Zone:', 'sleep.app');
          if (!prog) return;
          const { ok, data } = await apiJSON('/api/workloads', {
            method: 'POST',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify({ domain: z.id, zone: z.label, program: prog.trim(), restart: 'always' }),
          });
          if (!ok || !data?.ok) alert(data?.error || 'Workload launch refused.');
          pollTopology();
        });
      }
    }

    const pList = detail.querySelector('#zone-procs-list');
    for (const p of procs) {
      const row = document.createElement('div');
      row.className = 'entity-item';
      row.innerHTML = `<span class="entity-name">${escapeHtml(p.name)}</span><span class="entity-meta">${escapeHtml(p.state)} · ${humanize(UNITS.Bytes, (p.frames || 0) * 4096)}</span>`;
      row.addEventListener('click', () => {
        renderInspector({ type: 'proc', id: p.pid, zoneId: z.id, data: p });
        if (liveTopology) renderOutlinerTree(currentFrameTopology());
      });
      pList.appendChild(row);
    }
    return;
  }

  if (sel.type === 'proc') {
    const p = sel.data;
    const svcName = String(p.name || '').replace(/\.(svc|app|drv|elf)$/i, '');
    const netScopes = parseNetSummary(p.net_summary);
    const fsScopes = parseFsSummary(p.fs_summary);
    const procSockets = (currentFrameTopology()?.sockets || []).filter(s => Number(s.pid || 0) === Number(p.pid));
    const netHtml = netScopes.length
      ? netScopes.map(n => `<span class="cap-badge ${n.op === 'listen_tcp' ? 'planned' : ''}">${escapeHtml(n.label)}</span>`).join('')
      : '<span class="muted">No network scopes granted</span>';
    const fsHtml = fsScopes.length
      ? fsScopes.map(f => `<span class="cap-badge ${f.mode === 'RW' ? 'shielded' : ''}">${escapeHtml(f.mode)} ${escapeHtml(f.path)}</span>`).join('')
      : `<span class="muted">${escapeHtml(p.fs_summary || 'No manifest FS scopes')}</span>`;
    const sockHtml = procSockets.length
      ? `<h3 style="margin-top:8px;">Live Sockets (${procSockets.length})</h3><div class="entity-list">${procSockets.map(s => {
          const loc = `${s.local_ip || '0.0.0.0'}:${s.local_port}`;
          const rem = s.remote_port ? `${s.remote_ip}:${s.remote_port}` : '*:*';
          const cls = s.state === 'ESTABLISHED' ? 'planned' : s.state === 'LISTEN' ? 'shielded' : '';
          return `<div class="entity-item"><span class="entity-name">${escapeHtml(s.proto.toUpperCase())} ${escapeHtml(loc)} → ${escapeHtml(rem)}</span><span class="cap-badge ${cls}">${escapeHtml(s.state)}</span></div>`;
        }).join('')}</div>`
      : '';
    detail.innerHTML = `
      <div class="panel-head">
        <h3>${escapeHtml(p.name)}</h3>
        <button id="btn-inspect-back" class="btn btn-xs">← Host</button>
      </div>
      <div class="kv-grid">
        <span class="kv-k">PID</span><span class="kv-v">${escapeHtml(p.pid)}</span>
        <span class="kv-k">State</span><span class="kv-v">${escapeHtml(p.state)}</span>
        <span class="kv-k">Class</span><span class="kv-v">${escapeHtml(p.class)}</span>
        <span class="kv-k">CPU Core</span><span class="kv-v">#${p.cpu}</span>
        <span class="kv-k">Memory</span><span class="kv-v">${humanize(UNITS.Bytes, (p.frames || 0) * 4096)} (${p.frames} frames)</span>
        <span class="kv-k">Domain</span><span class="kv-v">${escapeHtml(p.domain)}</span>
        <span class="kv-k">Identity</span><span class="kv-v">${escapeHtml(p.identity || '—')}</span>
      </div>
      ${sockHtml}
      <h3 style="margin-top:8px;">Network Layer (${netScopes.length})</h3>
      <div class="badge-row">${netHtml}</div>
      <h3 style="margin-top:8px;">Filesystem Layer (${fsScopes.length})</h3>
      <div class="badge-row">${fsHtml}</div>
      <div class="action-bar">
        <button id="btn-proc-logs" class="btn btn-xs btn-primary">Tail Typed Logs</button>
        <button id="btn-proc-hotswap" class="btn btn-xs">Hot-Swap Version</button>
        <button id="btn-proc-zone" class="btn btn-xs">Focus Parent Zone</button>
      </div>
    `;
    detail.querySelector('#btn-inspect-back').addEventListener('click', () => clearSelectionToHost());
    detail.querySelector('#btn-proc-logs').addEventListener('click', () => {
      document.getElementById('log-service').value = svcName;
      openDrawer('logs');
      fetchLogs();
    });
    detail.querySelector('#btn-proc-hotswap').addEventListener('click', () => {
      document.getElementById('gen-service').value = p.name;
      openDrawer('system');
    });
    detail.querySelector('#btn-proc-zone').addEventListener('click', () => blueprint.focusNode(p.domain));
    return;
  }

  if (sel.type === 'peer') {
    const pr = sel.data || {};
    detail.innerHTML = `
      <div class="panel-head">
        <h3>Bridge Remote Peer</h3>
        <button id="btn-inspect-back" class="btn btn-xs">← Host</button>
      </div>
      <div class="kv-grid">
        <span class="kv-k">Operator</span><span class="kv-v">${escapeHtml(pr.name || 'Bridge')}</span>
        <span class="kv-k">Transport</span><span class="kv-v">${escapeHtml(pr.auth || 'TLS 1.3')}</span>
        <span class="kv-k">SAS ID</span><span class="kv-v">${formatSas(pr.fp)}</span>
        <span class="kv-k">Scoped Zone</span><span class="kv-v">${escapeHtml(pr.domain || '—')}</span>
      </div>
    `;
    detail.querySelector('#btn-inspect-back').addEventListener('click', () => clearSelectionToHost());
    return;
  }

  // External resource boundary (Volume / Inbound Ports / WAN / LAN / Secrets)
  const r = sel.data || {};
  let extra = '<p class="muted">Capability boundary node on the Blueprint. Wires connected here represent live kernel-enforced capabilities.</p>';
  if (r.kind === 'volume') {
    const mounts = r.mounts || [];
    extra = `
      <p class="muted">Filesystem Layer volume <code>${escapeHtml(r.path)}</code> — every live process &amp; Zone holding access:</p>
      <div class="entity-list">
        ${mounts.length ? mounts.map(m => `<div class="entity-item"><span class="entity-name">${escapeHtml(m.fromLabel)}</span><span class="cap-badge ${m.mode === 'RW' ? 'shielded' : ''}">${escapeHtml(m.mode)}</span></div>`).join('') : '<div class="muted">No active mounts</div>'}
      </div>
    `;
  } else if (r.kind === 'ingress' || r.kind === 'wan' || r.kind === 'lan') {
    const listeners = r.listeners || [];
    const liveSocks = currentFrameTopology()?.sockets || [];
    const ht = currentFrameTopology()?.host_telemetry || {};
    extra = `
      <p class="muted">Live <code>netstack.svc</code> runtime sockets (<code>ss -tunap</code>) &amp; declared capability boundaries (drops: ${ht.net_drops ?? 0}):</p>
      <div class="entity-list">
        ${liveSocks.map(s => {
          const loc = `${s.local_ip || '0.0.0.0'}:${s.local_port}`;
          const rem = s.remote_port ? `${s.remote_ip}:${s.remote_port}` : '*:*';
          const cls = s.state === 'ESTABLISHED' ? 'planned' : s.state === 'LISTEN' ? 'shielded' : '';
          return `<div class="entity-item"><span class="entity-name">${escapeHtml(s.proto.toUpperCase())} ${escapeHtml(loc)} → ${escapeHtml(rem)}</span><span class="cap-badge ${cls}">${escapeHtml(s.state)}</span></div>`;
        }).join('') || '<div class="muted">No active netstack sockets observed.</div>'}
        ${listeners.map(l => `<div class="entity-item"><span class="entity-name">${escapeHtml(l.proc.name)}</span><span class="cap-badge planned">${escapeHtml(l.scope.label)}</span></div>`).join('')}
        ${currentEffectiveZones.filter(z => !isSystemZone(z) && !z._revoked && Number(z.listen_first || 0) > 0 && Number(z.listen_last || 0) < 65000).map(z => `<div class="entity-item"><span class="entity-name">${escapeHtml(z.label)}</span><span class="cap-badge planned">LISTEN :${z.listen_first}</span></div>`).join('')}
      </div>
    `;
  } else if (r.kind === 'observability') {
    const ht = currentFrameTopology()?.host_telemetry || {};
    const cpusText = Array.isArray(ht.cpus) && ht.cpus.length ? ht.cpus.map((c, i) => `C${i}:${c}%`).join(' ') : '—';
    const ramUsed = (ht.ram_total_bytes || 0) > (ht.ram_free_bytes || 0) ? (ht.ram_total_bytes - ht.ram_free_bytes) : (r.totalMem || 0) * 4096;
    extra = `
      <p class="muted">Live telemetry sink aggregating <code>CPU_Times</code>, <code>netstack.svc</code>, <code>logstore.svc</code>, and <code>metrics.svc</code> — bounded strictly by your Trust Domain.</p>
      <div class="kv-grid">
        <span class="kv-k">Host CPU</span><span class="kv-v">${ht.cpu_available ? `${ht.cpu_pct}% (${escapeHtml(cpusText)})` : '—'}</span>
        <span class="kv-k">Host RAM</span><span class="kv-v">${ht.ram_total_bytes ? `${humanize(UNITS.Bytes, ramUsed)} / ${humanize(UNITS.Bytes, ht.ram_total_bytes)} (${ht.ram_used_pct}%)` : humanize(UNITS.Bytes, ramUsed)}</span>
        <span class="kv-k">Live Sockets</span><span class="kv-v">${ht.active_sockets ?? (currentFrameTopology()?.sockets || []).length} (drops: ${ht.net_drops ?? 0})</span>
        <span class="kv-k">Active Procs</span><span class="kv-v">${r.procCount || 0}</span>
        <span class="kv-k">Audit Events</span><span class="kv-v">${r.activityCount || 0}</span>
        <span class="kv-k">Denied Ops</span><span class="kv-v">${r.deniedCount || 0}</span>
      </div>
      <div class="action-bar">
        <button id="btn-obs-logs" class="btn btn-xs btn-primary">Open Probes &amp; Logs</button>
        <button id="btn-obs-act" class="btn btn-xs">Open Activity Audit</button>
      </div>
    `;
  }
  detail.innerHTML = `
    <div class="panel-head">
      <h3>${escapeHtml(r.label || 'Boundary')}</h3>
      <button id="btn-inspect-back" class="btn btn-xs">← Host</button>
    </div>
    ${extra}
  `;
  const obsLogsBtn = detail.querySelector('#btn-obs-logs');
  if (obsLogsBtn) obsLogsBtn.addEventListener('click', () => { openDrawer('logs'); fetchLogs(); });
  const obsActBtn = detail.querySelector('#btn-obs-act');
  if (obsActBtn) obsActBtn.addEventListener('click', () => openDrawer('activity'));
  detail.querySelector('#btn-inspect-back').addEventListener('click', () => clearSelectionToHost());
}

// ============================================================================
// Custom CAD Right-Click Context Menu
// ============================================================================
function hideContextMenu() {
  document.getElementById('cad-context-menu').classList.add('hidden');
}

function showContextMenu({ screenX, screenY, hit }) {
  const menu = document.getElementById('cad-context-menu');
  const items = [];
  let title = 'Blueprint Canvas';

  if (!hit) {
    items.push({ label: '+ Scaffold 3-Tier SaaS App Stack', kbd: 'A', fn: () => addSaasStack() });
    items.push({ label: '+ Add Headless Service Zone', kbd: 'N', fn: () => addPlannedZone({ label: 'Web-Svc', network_mode: 'web', headless: true, shielded: true, listen_first: 443, color: '#10b981' }) });
    items.push({ label: '+ Add Offline Vault Zone', fn: () => addPlannedZone({ label: 'Vault', network_mode: 'none', headless: false, shielded: true, require_hw: true, color: '#f59e0b' }) });
    items.push({ sep: true });
    items.push({ label: 'Layer: Network Only (Ports & Sockets)', fn: () => setLayers({ network: true, filesystem: false, capabilities: false }, 'net') });
    items.push({ label: 'Layer: Filesystem Only (Volumes & Mounts)', fn: () => setLayers({ network: false, filesystem: true, capabilities: false }, 'fs') });
    items.push({ label: 'Layer: Show All Layers', fn: () => setLayers({ network: true, filesystem: true, capabilities: true }, 'all') });
    items.push({ sep: true });
    items.push({ label: 'Toggle .ccl Split Source', kbd: 'S', fn: () => setView(activeView === 'split' ? 'diagram' : 'split') });
    items.push({ label: 'Open Architecture Linter (DRC)', kbd: 'D', fn: () => switchTab('drc') });
    items.push({ label: 'Fit Blueprint to Screen', kbd: '0', fn: () => blueprint.fitToContent() });
    items.push({ label: 'Tidy CAD Layout', fn: () => blueprint.tidyLayout() });
  } else if (hit.type === 'zone') {
    const z = currentEffectiveZones.find(x => x.id === hit.id) || hit.data;
    const isSys = isSystemZone(z);
    title = `Zone · ${z.label}`;
    items.push({ label: 'Inspect Declared vs. Observed', fn: () => { renderInspector(hit); switchTab('inspect'); } });
    items.push({ label: 'Copy .ccl Declaration', fn: () => navigator.clipboard?.writeText(serializeZoneCCL(z)) });
    items.push({ label: 'View in .ccl Source Split', fn: () => setView('split') });
    if (z._planned) {
      items.push({ sep: true });
      items.push({ label: 'Review & Deploy Plan', fn: () => setMode('plan') });
      items.push({ label: 'Remove Planned Zone', danger: true, fn: () => removePlannedZone(z.id) });
    } else if (!isSys) {
      items.push({ sep: true });
      items.push({ label: z.frozen ? 'Resume Zone' : 'Freeze Zone', fn: () => liveZoneAction(z.frozen ? 'unfreeze' : 'freeze', z.id) });
      items.push({ label: 'Clone as New Planned Zone', fn: () => addPlannedZone({ ...z, label: `${z.label}-Copy` }) });
      items.push({ label: 'Revoke Zone', danger: true, fn: () => { if (confirm(`Revoke Zone "${z.label}"?`)) liveZoneAction('revoke', z.id); } });
    }
  } else if (hit.type === 'proc') {
    const p = hit.data;
    const svc = String(p.name || '').replace(/\.(svc|app|drv|elf)$/i, '');
    title = `Process · ${p.name}`;
    items.push({ label: 'Inspect Process', fn: () => { renderInspector(hit); switchTab('inspect'); } });
    items.push({ label: `Tail Logs (${svc})`, kbd: 'L', fn: () => { document.getElementById('log-service').value = svc; switchTab('probes'); fetchLogs(); } });
    items.push({ label: 'Focus Parent Zone', fn: () => blueprint.focusNode(p.domain) });
  } else if (hit.type === 'drc') {
    const f = hit.data;
    title = `${f.rule} · ${f.severity.toUpperCase()}`;
    items.push({ label: 'Open in DRC Linter', fn: () => switchTab('drc') });
    if (f.fixLabel && f.fixAction) {
      items.push({ label: `Fix: ${f.fixLabel}`, fn: () => applyDrcFix(f.fixAction) });
    }
  } else {
    title = hit.data?.label || 'Boundary';
    items.push({ label: 'Inspect Boundary', fn: () => { renderInspector(hit); switchTab('inspect'); } });
    items.push({ label: 'Highlight Network Flow Lens', fn: () => setLens('flow') });
  }

  menu.innerHTML = `<div class="ctx-header">${escapeHtml(title)}</div>`;
  for (const it of items) {
    if (it.sep) {
      const sep = document.createElement('div');
      sep.className = 'ctx-sep';
      menu.appendChild(sep);
      continue;
    }
    const btn = document.createElement('button');
    btn.className = `ctx-item${it.danger ? ' danger' : ''}`;
    btn.innerHTML = `<span>${escapeHtml(it.label)}</span>${it.kbd ? `<span class="ctx-kbd">${escapeHtml(it.kbd)}</span>` : ''}`;
    btn.addEventListener('click', () => { hideContextMenu(); it.fn(); });
    menu.appendChild(btn);
  }

  menu.classList.remove('hidden');
  const mw = menu.offsetWidth || 230;
  const mh = menu.offsetHeight || 220;
  const x = Math.min(window.innerWidth - mw - 8, Math.max(8, screenX));
  const y = Math.min(window.innerHeight - mh - 8, Math.max(8, screenY));
  menu.style.left = `${x}px`;
  menu.style.top = `${y}px`;
}

// ============================================================================
// Floating ⌘K Quick Jump Command Palette
// ============================================================================
let cmdItems = [];
let cmdActiveIdx = 0;

function openCmdPalette() {
  const bd = document.getElementById('cmd-palette-backdrop');
  const inp = document.getElementById('cmd-input');
  bd.classList.remove('hidden');
  inp.value = '';
  renderCmdResults('');
  setTimeout(() => inp.focus(), 10);
}

function closeCmdPalette() {
  document.getElementById('cmd-palette-backdrop').classList.add('hidden');
}

function renderCmdResults(query) {
  const q = query.trim().toLowerCase();
  const pool = [
    { title: 'Add Declarative Trust Zone (Web Service)', sub: 'Design Mode', kind: 'CAD', fn: () => addPlannedZone({ label: 'Web-Svc', network_mode: 'web', headless: true, shielded: true, listen_first: 443 }) },
    { title: 'Scaffold 3-Tier SaaS App Stack', sub: 'Edge-Proxy + API-Worker + Data-Store', kind: 'CAD', fn: () => addSaasStack() },
    { title: 'Add Offline Vault Zone', sub: 'Design Mode', kind: 'CAD', fn: () => addPlannedZone({ label: 'Vault', network_mode: 'none', shielded: true, require_hw: true, color: '#f59e0b' }) },
    { title: 'Toggle Left Outliner Tree', sub: 'Ctrl+B', kind: 'Layout', fn: () => setOutlinerOpen(!outlinerOpen) },
    { title: 'Open CCL Console Drawer', sub: 'Ctrl+` · Live reactive probes', kind: 'Drawer', fn: () => openDrawer('console') },
    { title: 'Open Typed Logstore Drawer', sub: 'Live structured logs', kind: 'Drawer', fn: () => { openDrawer('logs'); fetchLogs(); } },
    { title: 'Open Metrics Drawer', sub: 'Host & service time-series', kind: 'Drawer', fn: () => openDrawer('metrics') },
    { title: 'Open Activity & Audit Drawer', sub: 'Principals & Trust Domain audit', kind: 'Drawer', fn: () => openDrawer('activity') },
    { title: 'Open Workspace Files Drawer', sub: 'Browse & edit zone files', kind: 'Drawer', fn: () => openDrawer('files') },
    { title: 'Open Snapshots & Builds Drawer', sub: 'Hot-Swap & detached builds', kind: 'Drawer', fn: () => openDrawer('system') },
    { title: 'Toggle .ccl Split Source View', sub: 'Diagram ↔ .ccl', kind: 'View', fn: () => setView(activeView === 'split' ? 'diagram' : 'split') },
    { title: 'Open Infrastructure DRC Linter', sub: `${currentDRC.errorCount} err · ${currentDRC.warnCount} warn`, kind: 'DRC', fn: () => switchTab('drc') },
    { title: 'Lens: Capabilities', sub: 'Show all capability conduits', kind: 'Lens', fn: () => setLens('capabilities') },
    { title: 'Lens: Network & IPC Flow', sub: 'Spotlight active network traffic', kind: 'Lens', fn: () => setLens('flow') },
    { title: 'Lens: Memory & Compute Pressure', sub: 'Heat-map live resource usage', kind: 'Lens', fn: () => setLens('pressure') },
    { title: 'Lens: Declarative Drift & Diff', sub: 'Spotlight pending plan or timeline delta', kind: 'Lens', fn: () => setLens('drift') },
    { title: 'Tidy & Fit Blueprint Layout', sub: 'Reset snapped positions', kind: 'CAD', fn: () => blueprint.tidyLayout() },
  ];

  for (const z of currentEffectiveZones) {
    pool.push({
      title: `Zone: ${z.label}`,
      sub: `${z.processes || 0} proc · ${netModeOf(z).toUpperCase()}`,
      kind: 'Zone',
      fn: () => { blueprint.focusNode(z.id); switchTab('inspect'); },
    });
  }
  for (const f of currentDRC.findings) {
    pool.push({
      title: `${f.rule}: ${f.title}`,
      sub: f.severity.toUpperCase(),
      kind: 'DRC',
      fn: () => { switchTab('drc'); if (f.targetType === 'zone') blueprint.focusNode(f.targetId); },
    });
  }
  for (const p of (currentFrameTopology()?.processes || []).slice(0, 40)) {
    pool.push({
      title: p.name,
      sub: `${p.state} · PID ${p.pid}`,
      kind: 'Process',
      fn: () => { renderInspector({ type: 'proc', id: p.pid, zoneId: p.domain, data: p }); switchTab('inspect'); },
    });
  }

  cmdItems = pool.filter(it => !q || it.title.toLowerCase().includes(q) || it.sub.toLowerCase().includes(q) || it.kind.toLowerCase().includes(q)).slice(0, 14);
  cmdActiveIdx = 0;

  const box = document.getElementById('cmd-results');
  box.innerHTML = '';
  cmdItems.forEach((it, idx) => {
    const row = document.createElement('div');
    row.className = `cmd-row${idx === cmdActiveIdx ? ' active' : ''}`;
    row.innerHTML = `<div><span class="cmd-row-title">${escapeHtml(it.title)}</span><span class="cmd-row-sub">${escapeHtml(it.sub)}</span></div><span class="cmd-row-kind">${escapeHtml(it.kind)}</span>`;
    row.addEventListener('click', () => { closeCmdPalette(); it.fn(); });
    box.appendChild(row);
  });
}

// ============================================================================
// 4th Dimension: DVR Timeline Scrubber & Diff
// ============================================================================
function updateDVRControls() {
  const slider = document.getElementById('dvr-slider');
  const max = Math.max(0, dvrBuffer.length - 1);
  slider.max = String(max);
  if (dvrLive) slider.value = String(max);
  document.getElementById('dvr-clock').textContent = dvrLive
    ? `LIVE (${dvrBuffer.length} frames)`
    : `Frame ${dvrIndex + 1} / ${dvrBuffer.length}`;
  drawDVRSparkline();
}

function drawDVRSparkline() {
  const canvas = document.getElementById('dvr-sparkline');
  const ctx = canvas.getContext('2d');
  const w = canvas.width;
  const h = canvas.height;
  ctx.clearRect(0, 0, w, h);
  if (dvrBuffer.length < 2) return;

  const counts = dvrBuffer.map(f => (f.processes || []).length);
  const maxC = Math.max(1, ...counts);
  ctx.strokeStyle = 'rgba(56, 189, 248, 0.55)';
  ctx.lineWidth = 1.5;
  ctx.beginPath();
  counts.forEach((c, i) => {
    const x = (i / (counts.length - 1)) * w;
    const y = h - 3 - (c / maxC) * (h - 6);
    if (i === 0) ctx.moveTo(x, y);
    else ctx.lineTo(x, y);
  });
  ctx.stroke();
}

function scrubTo(idx) {
  dvrIndex = Math.max(0, Math.min(dvrBuffer.length - 1, idx));
  dvrLive = (dvrIndex === dvrBuffer.length - 1);
  document.getElementById('dvr-live-btn').classList.toggle('active', dvrLive);
  document.getElementById('dvr-slider').value = String(dvrIndex);
  updateDVRControls();
  recomputeBlueprint();
}

// ============================================================================
// Typed Logstore, Metrics, Snapshots, Jobs, Files & Screen PiP
// ============================================================================
const SEV_RANK = { Trace: 0, Debug: 1, Information: 2, Warning: 3, Error: 4, Critical: 5 };
const SEV_SHORT = { Trace: 'TRC', Debug: 'DBG', Information: 'INF', Warning: 'WRN', Error: 'ERR', Critical: 'CRT' };
const GAP_REASON_TEXT = {
  Evicted: 'evicted (ring buffer wrapped)',
  Over_Budget: 'dropped (rate budget)',
  Publisher_Full: 'dropped (publisher queue full)',
};

function fmtBootTime(ms) {
  if (!Number.isFinite(ms) || ms < 0) return '0.000s';
  const totalSec = ms / 1000;
  if (totalSec < 60) return `${totalSec.toFixed(3)}s`;
  const m = Math.floor(totalSec / 60);
  const s = (totalSec % 60).toFixed(2).padStart(5, '0');
  return `${m}m${s}s`;
}

function unescapeCCLString(s) {
  return s.replace(/\\(["\\nrt])/g, (_, ch) => {
    if (ch === 'n') return '\n';
    if (ch === 'r') return '\r';
    if (ch === 't') return '\t';
    return ch;
  });
}

function parseLogItems(raw) {
  const s = String(raw || '').trim().replace(/^[A-Za-z_][A-Za-z0-9_<>,\s]*:\s*/, '');
  if (!s.startsWith('[')) return { parsed: false, items: [], tallies: [] };
  const items = [];
  const tallies = [];
  let depth = 0, inStr = false, esc = false, start = -1;
  const body = s.slice(1, s.endsWith(']') ? -1 : s.length);
  const tokens = [];
  for (let i = 0; i < body.length; i++) {
    const c = body[i];
    if (inStr) {
      if (esc) esc = false;
      else if (c === '\\') esc = true;
      else if (c === '"') inStr = false;
      continue;
    }
    if (c === '"') { inStr = true; continue; }
    if (c === '(') { if (depth === 0) start = i; depth++; }
    else if (c === ')') {
      depth--;
      if (depth === 0 && start >= 0) { tokens.push(body.slice(start, i + 1)); start = -1; }
    }
  }
  for (const tok of tokens) {
    const m = /^\(LogItem\.(Logged|Gap|Tally)\s+\((LogEntry|LogGap|LogTally)\s+([\s\S]*)\)\)$/.exec(tok);
    if (!m) continue;
    const kind = m[1], fields = m[3];
    if (kind === 'Logged') {
      const e = /^(-?\d+)\s+Severity\.(\w+)\s+(-?\d+)\s+"((?:[^"\\]|\\.)*)"$/.exec(fields);
      if (e) items.push({ kind: 'logged', timeMs: Number(e[1]), severity: e[2], source: Number(e[3]), message: unescapeCCLString(e[4]) });
    } else if (kind === 'Gap') {
      const g = /^(-?\d+)\s+(-?\d+)\s+(-?\d+)\s+GapReason\.(\w+)\s+"((?:[^"\\]|\\.)*)"$/.exec(fields);
      if (g) items.push({ kind: 'gap', timeMs: Number(g[1]), source: Number(g[2]), count: Number(g[3]), reason: g[4], message: unescapeCCLString(g[5]) });
    } else if (kind === 'Tally') {
      const t = /^(-?\d+)\s+(-?\d+)\s+(-?\d+)\s+(-?\d+)\s+(-?\d+)\s+(-?\d+)\s+"((?:[^"\\]|\\.)*)"$/.exec(fields);
      if (t) tallies.push({ source: Number(t[1]), published: Number(t[2]), retained: Number(t[3]), notRetained: Number(t[4]), overBudget: Number(t[5]), publisherFull: Number(t[6]) });
    }
  }
  return { parsed: true, items, tallies };
}

function highlightMatch(text, query) {
  const safe = escapeHtml(text);
  if (!query) return safe;
  return safe.replace(new RegExp(`(${query.replace(/[.*+?^${}()|[\]\\]/g, '\\$&')})`, 'gi'), '<span class="log-hl">$1</span>');
}

function renderLogsView() {
  const streamEl = document.getElementById('logs-stream');
  const rawEl = document.getElementById('logs-output');
  const tallyEl = document.getElementById('logs-tally');
  rawEl.textContent = logState.raw || '(no log entries)';
  rawEl.classList.toggle('hidden', !logState.showRaw);
  streamEl.classList.toggle('hidden', logState.showRaw);
  if (logState.showRaw) { tallyEl.classList.add('hidden'); return; }

  const q = logState.query.trim().toLowerCase();
  const minRank = logState.sevFilter === 'ERROR' ? 4 : logState.sevFilter === 'WARN' ? 3 : logState.sevFilter === 'INFO' ? 2 : logState.sevFilter === 'DEBUG' ? 1 : -1;
  const exactSev = logState.sevFilter === 'INFO' ? 'Information' : logState.sevFilter === 'DEBUG' ? 'Debug' : null;
  const filtered = logState.items.filter(it => {
    if (it.kind === 'gap') return true;
    if (exactSev) { if (it.severity !== exactSev) return false; }
    else if (minRank >= 0 && (SEV_RANK[it.severity] ?? 2) < minRank) return false;
    if (q && !it.message.toLowerCase().includes(q)) return false;
    return true;
  });

  if (filtered.length === 0) {
    streamEl.innerHTML = `<div class="log-empty">${logState.items.length === 0 ? escapeHtml(logState.raw || 'No log records for this service.') : 'No records match the active filter.'}</div>`;
  } else {
    streamEl.innerHTML = filtered.map(it => {
      if (it.kind === 'gap') return `<div class="log-gap">⋯ ${it.count} records ${escapeHtml(GAP_REASON_TEXT[it.reason] || it.reason)} ⋯</div>`;
      const sevCls = `sev-${it.severity.toLowerCase()}`;
      const badge = SEV_SHORT[it.severity] || it.severity.slice(0, 3).toUpperCase();
      const srcTag = it.source > 0 ? `<span class="log-src">#${it.source}</span>` : '';
      return `<div class="log-row ${sevCls}"><span class="log-ts">${fmtBootTime(it.timeMs)}</span><span class="log-sev ${sevCls}">${escapeHtml(badge)}</span><span class="log-msg">${srcTag}${highlightMatch(it.message, logState.query.trim())}</span></div>`;
    }).join('');
    streamEl.scrollTop = streamEl.scrollHeight;
  }

  if (logState.tallies.length > 0) {
    const totals = logState.tallies.reduce((acc, t) => ({
      pub: acc.pub + t.published, ret: acc.ret + t.retained,
      drop: acc.drop + t.notRetained + t.overBudget + t.publisherFull,
    }), { pub: 0, ret: 0, drop: 0 });
    tallyEl.innerHTML = `<span class="tally-chip">Shown ${filtered.filter(x => x.kind === 'logged').length}</span><span class="tally-chip">Pub ${totals.pub}</span><span class="tally-chip">Ret ${totals.ret}</span><span class="tally-chip ${totals.drop > 0 ? 'warn' : ''}">Drop ${totals.drop}</span>`;
    tallyEl.classList.remove('hidden');
  } else {
    tallyEl.classList.add('hidden');
  }
}

async function fetchLogs() {
  const svc = document.getElementById('log-service').value.trim() || 'procmgr';
  try {
    const { data } = await apiJSON(`/api/logs?service=${encodeURIComponent(svc)}`);
    const raw = data.result || data.error || '';
    const parsed = parseLogItems(raw);
    logState.raw = raw;
    logState.items = parsed.parsed ? parsed.items : [];
    logState.tallies = parsed.parsed ? parsed.tallies : [];
    renderLogsView();
  } catch (err) {
    logState.raw = String(err); logState.items = []; logState.tallies = []; renderLogsView();
  }
}

async function fetchMetricSeriesList() {
  try {
    const { data } = await apiJSON('/api/metrics');
    const sel = document.getElementById('metrics-select');
    sel.innerHTML = '';
    const matches = (data.result || '').match(/"([^"]+)"/g) || [];
    const unique = [...new Set(matches.map(s => s.slice(1, -1)))];
    if (unique.length === 0) {
      sel.innerHTML = '<option value="">(no series yet)</option>';
    } else {
      for (const s of unique) {
        const opt = document.createElement('option');
        opt.value = s; opt.textContent = s; sel.appendChild(opt);
      }
    }
  } catch {}
}

async function fetchMetricRange() {
  const series = document.getElementById('metrics-select').value;
  const out = document.getElementById('metrics-output');
  if (!series) { out.textContent = 'Select a series first.'; return; }
  out.textContent = `Fetching ${series}…`;
  try {
    const { data } = await apiJSON(`/api/metrics?series=${encodeURIComponent(series)}&last=60`);
    out.textContent = data.result || data.error || '';
    plotMetricsCanvas(data.result || '');
  } catch (err) { out.textContent = String(err); }
}

function plotMetricsCanvas(cclText) {
  const canvas = document.getElementById('metrics-chart');
  const ctx = canvas.getContext('2d');
  const w = canvas.width, h = canvas.height;
  ctx.clearRect(0, 0, w, h);
  const nums = [];
  const re = /\bvalue\s*=>\s*(-?\d+)/g;
  let m;
  while ((m = re.exec(cclText)) !== null) nums.push(Number(m[1]));
  if (nums.length < 2) {
    ctx.fillStyle = '#64748b'; ctx.font = '11px monospace';
    ctx.fillText('No bucketed points in last 60s', 12, h / 2);
    return;
  }
  const minV = Math.min(...nums), maxV = Math.max(minV + 1, ...nums);
  ctx.strokeStyle = '#38bdf8'; ctx.lineWidth = 2; ctx.beginPath();
  nums.forEach((v, i) => {
    const x = 10 + (i / (nums.length - 1)) * (w - 20);
    const y = h - 10 - ((v - minV) / (maxV - minV)) * (h - 20);
    if (i === 0) ctx.moveTo(x, y); else ctx.lineTo(x, y);
  });
  ctx.stroke();
}

async function refreshGenerations() {
  const box = document.getElementById('gen-list');
  try {
    const { data } = await apiJSON('/api/generations');
    box.textContent = data.records || data.error || '(no system snapshots recorded)';
  } catch (err) { box.textContent = String(err); }
}

async function activateGeneration() {
  const service = document.getElementById('gen-service').value.trim();
  const product = document.getElementById('gen-product').value.trim();
  const status = document.getElementById('gen-status');
  if (!service || !product) { status.textContent = 'Enter both service and workspace artifact path.'; return; }
  status.textContent = 'Activating new system snapshot…';
  try {
    const { data } = await apiJSON('/api/generations/activate', {
      method: 'POST', headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify({ service, product }),
    });
    status.textContent = data.summary || data.error || 'Done.';
    refreshGenerations();
  } catch (err) { status.textContent = String(err); }
}

async function rollbackGeneration() {
  if (!confirm('Atomically roll back to the previous system snapshot?')) return;
  const status = document.getElementById('gen-status');
  status.textContent = 'Rolling back…';
  try {
    const { data } = await apiJSON('/api/generations/rollback', { method: 'POST' });
    status.textContent = data.summary || data.error || 'Rollback complete.';
    refreshGenerations();
  } catch (err) { status.textContent = String(err); }
}

async function refreshJobs() {
  const list = document.getElementById('jobs-list');
  try {
    const { data } = await apiJSON('/api/jobs');
    list.innerHTML = '';
    const jobs = data.jobs || [];
    if (!jobs.length) { list.innerHTML = '<div class="muted">No detached build jobs started in this Bridge session.</div>'; return; }
    for (const j of jobs) {
      const item = document.createElement('div');
      item.className = 'panel-group';
      item.innerHTML = `
        <div class="panel-head">
          <strong>#${j.id} ${escapeHtml(j.component)}</strong>
          <span class="pill">${escapeHtml(j.state)} (exit ${j.exit_code})</span>
          ${j.state === 'running' ? `<button class="btn btn-xs btn-danger" data-cancel="${j.id}">Cancel</button>` : ''}
        </div>
        <pre class="code-box code-box-sm">${escapeHtml(j.output || '(no output yet)')}</pre>
      `;
      const cancelBtn = item.querySelector('[data-cancel]');
      if (cancelBtn) cancelBtn.addEventListener('click', async () => { await apiJSON(`/api/jobs/cancel?id=${j.id}`, { method: 'POST' }); refreshJobs(); });
      list.appendChild(item);
    }
  } catch {}
}

async function startBuildJob() {
  const comp = document.getElementById('job-component').value.trim();
  if (!comp) return;
  await apiJSON('/api/jobs', { method: 'POST', headers: { 'Content-Type': 'application/json' }, body: JSON.stringify({ component: comp }) });
  refreshJobs();
}

async function refreshFiles(dir) {
  currentDir = dir;
  document.getElementById('files-path').textContent = '/' + dir;
  const list = document.getElementById('files-list');
  list.innerHTML = '<div class="muted">Loading…</div>';
  try {
    const q = dir ? `?path=${encodeURIComponent(dir)}` : '';
    const { ok, data } = await apiJSON(`/api/files${q}`);
    list.innerHTML = '';
    if (!ok || !data.ok) { list.innerHTML = `<div class="muted">${escapeHtml(data.error || 'Workspace unavailable')}</div>`; return; }
    const lines = (data.entries || '').split('\n').filter(Boolean);
    if (!lines.length) { list.innerHTML = '<div class="muted">(empty directory)</div>'; return; }
    for (const line of lines) {
      const parts = line.split('\t');
      const kind = parts[0] || 'f', name = parts[1] || parts[0], size = parts[2] || '';
      const fullPath = dir ? `${dir}/${name}` : name;
      const row = document.createElement('div');
      row.className = 'entity-item';
      row.innerHTML = `<span class="entity-name">${kind === 'd' ? '📁' : '📄'} ${escapeHtml(name)}</span><span class="entity-meta">${kind === 'd' ? 'dir' : (size ? humanize(UNITS.Bytes, Number(size)) : '')}</span>`;
      row.addEventListener('click', () => { if (kind === 'd') refreshFiles(fullPath); else loadFileForEdit(fullPath); });
      list.appendChild(row);
    }
  } catch (err) { list.innerHTML = `<div class="muted">${escapeHtml(String(err))}</div>`; }
}

async function loadFileForEdit(path) {
  document.getElementById('file-edit-path').value = path;
  const status = document.getElementById('file-status');
  status.textContent = `Loading ${path}…`;
  try {
    const res = await fetch(`/api/files?mode=read&path=${encodeURIComponent(path)}`, { headers: authHeaders() });
    if (res.status === 401) { handleUnauthorized(); return; }
    document.getElementById('file-editor').value = await res.text();
    status.textContent = `Loaded ${path}`;
  } catch (err) { status.textContent = String(err); }
}

async function saveEditedFile() {
  const path = document.getElementById('file-edit-path').value.trim();
  const content = document.getElementById('file-editor').value;
  const status = document.getElementById('file-status');
  if (!path) { status.textContent = 'Enter a relative path first.'; return; }
  const bytes = new TextEncoder().encode(content);
  const CHUNK = 32768;
  status.textContent = `Committing ${bytes.length} bytes (SHA-256 verified)…`;
  try {
    if (bytes.length <= CHUNK) {
      const { ok, data } = await apiJSON(`/api/files?path=${encodeURIComponent(path)}`, { method: 'PUT', body: bytes });
      status.textContent = ok && data.ok ? `Saved ${path}` : (data.error || 'Save failed');
    } else {
      const digestBuf = await crypto.subtle.digest('SHA-256', bytes);
      const shaHex = Array.from(new Uint8Array(digestBuf)).map(b => b.toString(16).padStart(2, '0')).join('');
      for (let off = 0; off < bytes.length; off += CHUNK) {
        const end = Math.min(off + CHUNK, bytes.length);
        const isLast = end >= bytes.length;
        const q = `path=${encodeURIComponent(path)}&offset=${off}&commit=${isLast ? 1 : 0}` +
          (isLast ? `&size=${bytes.length}&sha256=${shaHex}` : '');
        status.textContent = `Uploading ${path} (${Math.round((end / bytes.length) * 100)}%)…`;
        const { ok, data } = await apiJSON(`/api/files?${q}`, { method: 'PUT', body: bytes.slice(off, end) });
        if (!ok || !data?.ok) { status.textContent = data?.error || `Chunk failed at offset ${off}`; return; }
      }
      status.textContent = `Saved ${path} (${bytes.length} B, SHA-256 verified)`;
    }
    refreshFiles(currentDir);
  } catch (err) { status.textContent = String(err); }
}

async function deleteEditedFile() {
  const path = document.getElementById('file-edit-path').value.trim();
  if (!path || !confirm(`Delete workspace file "${path}"?`)) return;
  const status = document.getElementById('file-status');
  try {
    const { ok, data } = await apiJSON(`/api/files?path=${encodeURIComponent(path)}`, { method: 'DELETE' });
    status.textContent = ok && data.ok ? `Deleted ${path}` : (data.error || 'Delete failed');
    refreshFiles(currentDir);
  } catch (err) { status.textContent = String(err); }
}

async function grabScreenPiP() {
  const img = document.getElementById('pip-img');
  const msg = document.getElementById('pip-msg');
  msg.textContent = 'Capturing live display…';
  try {
    const res = await fetch(`/api/screen.png?t=${Date.now()}`, { headers: authHeaders() });
    if (res.status === 401) { handleUnauthorized(); return; }
    if (!res.ok) {
      const err = await res.json().catch(() => ({ error: `HTTP ${res.status}` }));
      img.classList.add('hidden');
      msg.classList.remove('hidden');
      msg.textContent = err.error || `Capture denied (${res.status})`;
      return;
    }
    const blob = await res.blob();
    const url = URL.createObjectURL(blob);
    img.onload = () => URL.revokeObjectURL(url);
    img.src = url;
    img.classList.remove('hidden');
    msg.classList.add('hidden');
  } catch (err) {
    msg.classList.remove('hidden');
    msg.textContent = String(err);
  }
}

// ============================================================================
// Boot & Event Wiring
// ============================================================================
function initUI() {
  blueprint = new BlueprintCanvas(document.getElementById('viewport'), {
    onSelect: (sel) => {
      inspectorMode = 'context';
      renderInspector(sel);
      if (sel) {
        setInspectorMode('context');
      }
      if (liveTopology) renderOutlinerTree(currentFrameTopology());
    },
    onContextMenu: (ev) => showContextMenu(ev),
    onDrcClick: () => switchTab('drc'),
    onZoomChange: (z, alt) => {
      document.getElementById('hud-zoom-pct').textContent = `${Math.round(z * 100)}%`;
      document.querySelectorAll('#altitude-switcher .seg').forEach(b => {
        b.classList.toggle('active', b.dataset.alt === alt);
      });
    },
  });

  deck = new CCLCommandDeck(
    async (expr) => {
      const { data } = await apiJSON('/api/eval', {
        method: 'POST', headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ source: expr }),
      });
      return data;
    },
    async (cellId) => {
      const { data } = await apiJSON('/api/eval', {
        method: 'POST', headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ cell: String(cellId) }),
      });
      return data;
    }
  );

  // Dismiss context menu on outside click / Escape
  window.addEventListener('click', (e) => {
    if (!e.target.closest('#cad-context-menu')) hideContextMenu();
  });
  window.addEventListener('keydown', (e) => {
    if ((e.metaKey || e.ctrlKey) && e.key.toLowerCase() === 'k') {
      e.preventDefault();
      openCmdPalette();
      return;
    }
    if ((e.metaKey || e.ctrlKey) && e.key.toLowerCase() === 'b') {
      e.preventDefault();
      setOutlinerOpen(!outlinerOpen);
      return;
    }
    if ((e.metaKey || e.ctrlKey) && e.key === '`') {
      e.preventDefault();
      toggleDrawer();
      return;
    }
    if (e.key === 'Escape') {
      hideContextMenu();
      closeCmdPalette();
    }
  });

  // Top bar Pane Toggles, Breadcrumb Home & Mode / Lens / View / Altitude controls
  document.getElementById('btn-toggle-tree').addEventListener('click', () => setOutlinerOpen(!outlinerOpen));
  document.getElementById('btn-toggle-inspector').addEventListener('click', () => setInspectorOpen(!inspectorOpen));
  document.getElementById('btn-close-inspector').addEventListener('click', () => setInspectorOpen(false));
  document.getElementById('brand-home').addEventListener('click', () => { clearSelectionToHost(); setInspectorOpen(true); });
  document.getElementById('hdr-vitals').addEventListener('click', () => { clearSelectionToHost(); setInspectorOpen(true); });
  document.getElementById('btn-inspector-drc').addEventListener('click', () => {
    setInspectorMode(inspectorMode === 'drc' ? 'context' : 'drc');
  });

  // Left Outliner search box
  const treeSearch = document.getElementById('tree-search');
  const treeClear = document.getElementById('btn-tree-clear');
  treeSearch.addEventListener('input', () => {
    treeQuery = treeSearch.value;
    treeClear.classList.toggle('hidden', !treeQuery);
    if (liveTopology) renderOutlinerTree(currentFrameTopology());
  });
  treeClear.addEventListener('click', () => {
    treeQuery = '';
    treeSearch.value = '';
    treeClear.classList.add('hidden');
    if (liveTopology) renderOutlinerTree(currentFrameTopology());
    treeSearch.focus();
  });

  document.querySelectorAll('#mode-switcher .seg').forEach(b => b.addEventListener('click', () => setMode(b.dataset.mode)));
  document.querySelectorAll('#lens-switcher .seg').forEach(b => b.addEventListener('click', () => setLens(b.dataset.lens)));
  document.querySelectorAll('#view-switcher .seg').forEach(b => b.addEventListener('click', () => setView(b.dataset.view)));
  document.querySelectorAll('#altitude-switcher .seg').forEach(b => b.addEventListener('click', () => blueprint.setAltitude(b.dataset.alt)));

  document.getElementById('btn-drc-pill').addEventListener('click', () => setInspectorMode('drc'));
  document.getElementById('btn-add-saas').addEventListener('click', (e) => { e.preventDefault(); e.stopPropagation(); addSaasStack(); });
  document.getElementById('btn-add-zone').addEventListener('click', (e) => { e.preventDefault(); e.stopPropagation(); addPlannedZone(); });
  document.getElementById('dock-add-saas').addEventListener('click', () => addSaasStack());
  document.getElementById('dock-add-zone').addEventListener('click', () => addPlannedZone());
  document.getElementById('btn-cmdk').addEventListener('click', openCmdPalette);
  document.getElementById('btn-plan-discard').addEventListener('click', discardDesignPlan);
  document.getElementById('btn-plan-deploy').addEventListener('click', deployPlanToCuBit);

  // KiCad-style CAD Layer Toggles & Solo Presets
  document.querySelectorAll('#layer-bar .layer-toggle').forEach(btn => {
    btn.addEventListener('click', () => {
      const k = btn.dataset.layer;
      setLayers({ [k]: !activeLayers[k] });
    });
  });
  document.querySelectorAll('#layer-bar .layer-preset').forEach(btn => {
    btn.addEventListener('click', () => {
      const p = btn.dataset.preset;
      if (p === 'all') setLayers({ network: true, filesystem: true, capabilities: true, observability: true, activity: true }, 'all');
      else if (p === 'net') setLayers({ network: true, filesystem: false, capabilities: false, observability: false, activity: false }, 'net');
      else if (p === 'fs') setLayers({ network: false, filesystem: true, capabilities: false, observability: false, activity: false }, 'fs');
      else if (p === 'obs') setLayers({ network: false, filesystem: false, capabilities: false, observability: true, activity: false }, 'obs');
      else if (p === 'act') setLayers({ network: false, filesystem: false, capabilities: false, observability: false, activity: true }, 'act');
    });
  });
  document.querySelectorAll('#act-filters .sev-pill').forEach(btn => {
    btn.addEventListener('click', () => {
      document.querySelectorAll('#act-filters .sev-pill').forEach(b => b.classList.remove('active'));
      btn.classList.add('active');
      activityFilter = btn.dataset.af;
      if (liveTopology) renderActivityTab(currentFrameTopology());
    });
  });

  // Zoom / Tidy HUD
  document.getElementById('btn-zoom-in').addEventListener('click', () => blueprint.zoomBy(1.18));
  document.getElementById('btn-zoom-out').addEventListener('click', () => blueprint.zoomBy(0.84));
  document.getElementById('btn-fit-cam').addEventListener('click', () => blueprint.fitToContent());
  document.getElementById('btn-tidy-cam').addEventListener('click', () => blueprint.tidyLayout());

  // .ccl Source Editor controls
  const cclEditor = document.getElementById('ccl-source-editor');
  cclEditor.addEventListener('input', () => {
    cclDirty = true;
    document.getElementById('ccl-sync-badge').textContent = 'Modified';
  });
  document.getElementById('btn-ccl-apply-text').addEventListener('click', syncFromCclText);
  document.getElementById('btn-ccl-copy').addEventListener('click', () => navigator.clipboard?.writeText(cclEditor.value));
  document.getElementById('btn-ccl-download').addEventListener('click', () => {
    const blob = new Blob([cclEditor.value], { type: 'text/plain;charset=utf-8' });
    const a = document.createElement('a');
    a.href = URL.createObjectURL(blob);
    a.download = 'system-blueprint.ccl';
    a.click();
    setTimeout(() => URL.revokeObjectURL(a.href), 1000);
  });
  document.getElementById('btn-ccl-reset').addEventListener('click', () => {
    cclDirty = false;
    cclParseErrors = [];
    recomputeBlueprint();
  });

  // ⌘K Command Palette keyboard nav
  const cmdInp = document.getElementById('cmd-input');
  cmdInp.addEventListener('input', () => renderCmdResults(cmdInp.value));
  cmdInp.addEventListener('keydown', (e) => {
    if (e.key === 'ArrowDown') {
      e.preventDefault();
      cmdActiveIdx = Math.min(cmdItems.length - 1, cmdActiveIdx + 1);
      document.querySelectorAll('#cmd-results .cmd-row').forEach((r, i) => r.classList.toggle('active', i === cmdActiveIdx));
    } else if (e.key === 'ArrowUp') {
      e.preventDefault();
      cmdActiveIdx = Math.max(0, cmdActiveIdx - 1);
      document.querySelectorAll('#cmd-results .cmd-row').forEach((r, i) => r.classList.toggle('active', i === cmdActiveIdx));
    } else if (e.key === 'Enter' && cmdItems[cmdActiveIdx]) {
      e.preventDefault();
      const fn = cmdItems[cmdActiveIdx].fn;
      closeCmdPalette();
      fn();
    }
  });
  document.getElementById('cmd-palette-backdrop').addEventListener('click', (e) => {
    if (e.target.id === 'cmd-palette-backdrop') closeCmdPalette();
  });

  // Auth / PiP / Lock
  document.getElementById('enroll-btn').addEventListener('click', enrollBrowser);
  document.getElementById('btn-lock').addEventListener('click', handleUnauthorized);
  document.getElementById('btn-toggle-pip').addEventListener('click', () => {
    const pip = document.getElementById('screen-pip');
    pip.classList.toggle('hidden');
    if (!pip.classList.contains('hidden')) grabScreenPiP();
  });
  document.getElementById('pip-close').addEventListener('click', () => {
    document.getElementById('screen-pip').classList.add('hidden');
    document.getElementById('pip-auto-chk').checked = false;
    if (pipTimer) { clearInterval(pipTimer); pipTimer = null; }
  });
  document.getElementById('pip-refresh').addEventListener('click', grabScreenPiP);
  document.getElementById('pip-auto-chk').addEventListener('change', e => {
    if (e.target.checked) {
      grabScreenPiP();
      pipTimer = setInterval(() => { if (!document.hidden) grabScreenPiP(); }, 1500);
    } else if (pipTimer) { clearInterval(pipTimer); pipTimer = null; }
  });

  // Collapsible Bottom Workbench Drawer Tabs, Toggle & Drag-Resize
  document.querySelectorAll('.drawer-tab').forEach(tab => {
    tab.addEventListener('click', () => {
      const target = tab.dataset.drawer;
      toggleDrawer(target);
      if (drawerOpen && target === 'logs' && logState.items.length === 0) fetchLogs();
    });
  });
  document.getElementById('btn-drawer-toggle').addEventListener('click', () => toggleDrawer());
  (() => {
    const handle = document.getElementById('drawer-resize-handle');
    const drawer = document.getElementById('bottom-drawer');
    if (!handle || !drawer) return;
    let dragging = false;
    let startY = 0;
    let startH = 0;
    handle.addEventListener('pointerdown', (e) => {
      if (drawer.classList.contains('collapsed')) return;
      e.preventDefault();
      dragging = true;
      startY = e.clientY;
      startH = drawer.getBoundingClientRect().height;
      try { handle.setPointerCapture(e.pointerId); } catch {}
    });
    window.addEventListener('pointermove', (e) => {
      if (!dragging) return;
      const maxH = Math.max(220, window.innerHeight * 0.65);
      const nextH = Math.max(140, Math.min(maxH, startH + (startY - e.clientY)));
      drawer.style.height = `${Math.round(nextH)}px`;
    });
    window.addEventListener('pointerup', () => {
      if (!dragging) return;
      dragging = false;
      scheduleCanvasResize();
    });
  })();

  // 4D DVR Timeline
  document.getElementById('dvr-slider').addEventListener('input', e => scrubTo(Number(e.target.value)));
  document.getElementById('dvr-live-btn').addEventListener('click', () => {
    if (dvrPlayTimer) { clearInterval(dvrPlayTimer); dvrPlayTimer = null; document.getElementById('dvr-play-btn').textContent = '▶'; }
    dvrDiffActive = false;
    document.getElementById('dvr-diff-btn').classList.remove('btn-primary');
    scrubTo(dvrBuffer.length - 1);
  });
  document.getElementById('dvr-play-btn').addEventListener('click', () => {
    const btn = document.getElementById('dvr-play-btn');
    if (dvrPlayTimer) {
      clearInterval(dvrPlayTimer); dvrPlayTimer = null; btn.textContent = '▶';
    } else {
      if (dvrIndex >= dvrBuffer.length - 1) dvrIndex = 0;
      btn.textContent = '⏸';
      dvrPlayTimer = setInterval(() => {
        if (dvrIndex >= dvrBuffer.length - 1) {
          clearInterval(dvrPlayTimer); dvrPlayTimer = null; btn.textContent = '▶';
        } else {
          scrubTo(dvrIndex + 1);
        }
      }, 450);
    }
  });
  document.getElementById('dvr-diff-btn').addEventListener('click', () => {
    dvrDiffActive = !dvrDiffActive;
    document.getElementById('dvr-diff-btn').classList.toggle('btn-primary', dvrDiffActive);
    if (dvrDiffActive) {
      if (dvrLive && dvrBuffer.length > 1) scrubTo(0);
      setLens('drift');
    } else {
      recomputeBlueprint();
    }
  });

  // Logs, Metrics, Snapshots, Jobs, Files
  document.getElementById('btn-fetch-logs').addEventListener('click', fetchLogs);
  document.getElementById('log-service').addEventListener('keydown', e => { if (e.key === 'Enter') fetchLogs(); });
  document.getElementById('log-auto-chk').addEventListener('change', e => {
    if (e.target.checked) {
      fetchLogs();
      logTailTimer = setInterval(() => { if (!document.hidden) fetchLogs(); }, 2000);
    } else if (logTailTimer) { clearInterval(logTailTimer); logTailTimer = null; }
  });
  document.querySelectorAll('#log-sev-filters .sev-pill').forEach(btn => {
    btn.addEventListener('click', () => {
      document.querySelectorAll('#log-sev-filters .sev-pill').forEach(b => b.classList.remove('active'));
      btn.classList.add('active');
      logState.sevFilter = btn.dataset.sev;
      renderLogsView();
    });
  });
  document.getElementById('log-filter-text').addEventListener('input', e => { logState.query = e.target.value; renderLogsView(); });
  document.getElementById('btn-log-raw').addEventListener('click', e => {
    logState.showRaw = !logState.showRaw;
    e.target.classList.toggle('btn-primary', logState.showRaw);
    renderLogsView();
  });
  document.getElementById('btn-fetch-metrics').addEventListener('click', fetchMetricRange);
  document.getElementById('btn-gen-refresh').addEventListener('click', refreshGenerations);
  document.getElementById('btn-gen-activate').addEventListener('click', activateGeneration);
  document.getElementById('btn-gen-rollback').addEventListener('click', rollbackGeneration);
  document.getElementById('btn-jobs-refresh').addEventListener('click', refreshJobs);
  document.getElementById('btn-job-start').addEventListener('click', startBuildJob);
  document.getElementById('btn-files-refresh').addEventListener('click', () => refreshFiles(currentDir));
  document.getElementById('btn-files-up').addEventListener('click', () => {
    const parts = currentDir.split('/').filter(Boolean);
    parts.pop();
    refreshFiles(parts.join('/'));
  });
  document.getElementById('btn-file-save').addEventListener('click', saveEditedFile);
  document.getElementById('btn-file-delete').addEventListener('click', deleteEditedFile);

  checkAuthAndBoot();
}

window.addEventListener('DOMContentLoaded', initUI);
