// CuBit Bridge — Architectural Blueprint CAD Renderer
// Crisp HiDPI 2D schematic canvas: semantic zoom (Overview / Blueprint / Microscope),
// Manhattan-routed capability conduits, DRC diagnostic pins, CAD grid snapping,
// Lens overlays (Capabilities / Flow / Pressure / Drift), and custom right-click menus.

import { isSystemZone, netModeOf, parseFsSummary, parseNetSummary } from '/drc.js';

const GRID_STEP = 24;

function isHousekeepingProc(p) {
  const n = String(p?.name || '').trim().toLowerCase();
  return n === 'idle' || n === 'reaper' || n.startsWith('idle ') || n.startsWith('idle(');
}

function isDriverProc(p) {
  const n = String(p?.name || '').toLowerCase();
  return n.endsWith('.drv') || n.includes('virtio') || n.includes('nvme') ||
         n.includes('ahci') || n.includes('xhci') || n.includes('ps2') ||
         n.includes('hda') || n.includes('radeon') || n.includes('intel-gpu');
}

function parseHexColor(hex, fallback = '#38bdf8') {
  const s = String(hex || '').trim();
  return /^#[0-9a-fA-F]{6}$/.test(s) ? s : fallback;
}

function hexAlpha(hex, alpha) {
  const c = parseHexColor(hex);
  const r = parseInt(c.slice(1, 3), 16);
  const g = parseInt(c.slice(3, 5), 16);
  const b = parseInt(c.slice(5, 7), 16);
  return `rgba(${r},${g},${b},${alpha})`;
}

function roundRectPath(ctx, x, y, w, h, r) {
  const rad = Math.min(r, w / 2, h / 2);
  ctx.beginPath();
  ctx.moveTo(x + rad, y);
  ctx.lineTo(x + w - rad, y);
  ctx.quadraticCurveTo(x + w, y, x + w, y + rad);
  ctx.lineTo(x + w, y + h - rad);
  ctx.quadraticCurveTo(x + w, y + h, x + w - rad, y + h);
  ctx.lineTo(x + rad, y + h);
  ctx.quadraticCurveTo(x, y + h, x, y + h - rad);
  ctx.lineTo(x, y + rad);
  ctx.quadraticCurveTo(x, y, x + rad, y);
  ctx.closePath();
}

function truncate(str, max) {
  const s = String(str || '');
  return s.length <= max ? s : s.slice(0, max - 1) + '…';
}

function formatMemMB(frames) {
  const mb = (Number(frames || 0) * 4096) / (1024 * 1024);
  if (mb >= 10) return `${mb.toFixed(0)} MiB`;
  if (mb >= 1) return `${mb.toFixed(1)} MiB`;
  return `${Math.round(Number(frames || 0) * 4)} KiB`;
}

export class BlueprintCanvas {
  constructor(containerEl, callbacks = {}) {
    this.container = containerEl;
    this.onSelect = callbacks.onSelect || (() => {});
    this.onContextMenu = callbacks.onContextMenu || (() => {});
    this.onDrcClick = callbacks.onDrcClick || (() => {});
    this.onZoomChange = callbacks.onZoomChange || (() => {});

    this.canvas = document.createElement('canvas');
    this.canvas.className = 'blueprint-canvas';
    this.canvas.style.touchAction = 'none';
    this.container.insertBefore(this.canvas, this.container.firstChild);
    this.ctx = this.canvas.getContext('2d');

    this.topology = null;
    this.effectiveZones = [];
    this.drc = { findings: [], byZone: new Map(), byWire: new Map() };
    this.plan = null;
    this.diffBaseline = null; // optional DVR snapshot for Diff vs Live
    this.lens = 'capabilities'; // capabilities | flow | pressure | drift
    this.layers = {
      zones: true,
      network: true,
      filesystem: true,
      capabilities: true,
      observability: true,
      activity: true,
    };
    this.telemetryHistory = []; // recent per-zone MiB snapshots from real DVR frames
    this.selected = null; // { type: 'zone' | 'proc' | 'resource' | 'peer' | 'wire', id, data }
    this.hover = null;
    this.showHousekeeping = false;

    // Camera (world -> screen: sx = (wx - cam.x) * zoom + cx)
    this.cam = { x: 480, y: 270, zoom: 1.0, targetZoom: 1.0, targetX: 480, targetY: 270 };
    this.hasFittedOnce = false;

    // Custom dragged positions per node id (world coords, snapped to 24px grid)
    this.pinnedPos = new Map();

    // Computed layout elements (world coords) for hit-testing & rendering
    this.nodes = [];   // zones + external resources + peer
    this.procs = [];   // clickable process chips inside zones
    this.wires = [];   // orthogonal capability conduits
    this.drcPins = []; // clickable DRC badges

    this.drag = { mode: null, nodeId: null, startX: 0, startY: 0, origX: 0, origY: 0, moved: false };
    this.animT = 0;

    this._bindEvents();
    this._resize();
    this._loop();
  }

  _bindEvents() {
    window.addEventListener('resize', () => this._resize());

    this.canvas.addEventListener('contextmenu', (e) => {
      e.preventDefault();
      e.stopPropagation();
      const { wx, wy } = this.screenToWorld(e.clientX, e.clientY);
      const hit = this._hitTest(wx, wy);
      if (hit && hit.type !== 'drc') {
        this.selected = hit;
        this.onSelect(hit);
      }
      this.onContextMenu({
        screenX: e.clientX,
        screenY: e.clientY,
        worldX: wx,
        worldY: wy,
        hit,
      });
    });

    this.canvas.addEventListener('pointerdown', (e) => {
      if (e.button === 2) return; // handled by contextmenu
      this.canvas.setPointerCapture(e.pointerId);
      const { wx, wy } = this.screenToWorld(e.clientX, e.clientY);
      const hit = this._hitTest(wx, wy);

      if (e.button === 1 || !hit || hit.type === 'wire') {
        this.drag = {
          mode: 'pan',
          startX: e.clientX,
          startY: e.clientY,
          origX: this.cam.x,
          origY: this.cam.y,
          moved: false,
        };
      } else if (hit.type === 'zone' || hit.type === 'resource' || hit.type === 'peer') {
        const node = this.nodes.find(n => n.id === hit.id);
        this.drag = {
          mode: 'node',
          nodeId: hit.id,
          startX: e.clientX,
          startY: e.clientY,
          origX: node ? node.x : 0,
          origY: node ? node.y : 0,
          moved: false,
        };
      } else {
        this.drag = { mode: 'click', startX: e.clientX, startY: e.clientY, moved: false };
      }
    });

    this.canvas.addEventListener('pointermove', (e) => {
      const { wx, wy } = this.screenToWorld(e.clientX, e.clientY);
      if (this.drag.mode === 'pan') {
        const dx = e.clientX - this.drag.startX;
        const dy = e.clientY - this.drag.startY;
        if (Math.hypot(dx, dy) > 3) this.drag.moved = true;
        this.cam.x = this.drag.origX - dx / this.cam.zoom;
        this.cam.y = this.drag.origY - dy / this.cam.zoom;
        this.cam.targetX = this.cam.x;
        this.cam.targetY = this.cam.y;
        return;
      }
      if (this.drag.mode === 'node') {
        const dx = (e.clientX - this.drag.startX) / this.cam.zoom;
        const dy = (e.clientY - this.drag.startY) / this.cam.zoom;
        if (Math.hypot(dx, dy) > 4) this.drag.moved = true;
        if (this.drag.moved) {
          const nx = Math.round((this.drag.origX + dx) / GRID_STEP) * GRID_STEP;
          const ny = Math.round((this.drag.origY + dy) / GRID_STEP) * GRID_STEP;
          this.pinnedPos.set(this.drag.nodeId, { x: nx, y: ny });
          this._rebuildLayout();
        }
        return;
      }

      const hit = this._hitTest(wx, wy);
      this.hover = hit;
      this.canvas.style.cursor = hit
        ? (hit.type === 'drc' || hit.type === 'proc' ? 'pointer' : 'grab')
        : 'default';
      this._updateTooltip(e.clientX, e.clientY, hit);
    });

    const endPointer = (e) => {
      if (this.canvas.hasPointerCapture(e.pointerId)) {
        this.canvas.releasePointerCapture(e.pointerId);
      }
      const wasMoved = this.drag.moved;
      const mode = this.drag.mode;
      this.drag.mode = null;

      if (!wasMoved && mode) {
        const { wx, wy } = this.screenToWorld(e.clientX, e.clientY);
        const hit = this._hitTest(wx, wy);
        if (hit && hit.type === 'drc') {
          this.onDrcClick(hit.data);
          return;
        }
        this.selected = hit;
        this.onSelect(hit);
      }
    };
    this.canvas.addEventListener('pointerup', endPointer);
    this.canvas.addEventListener('pointercancel', endPointer);

    this.canvas.addEventListener('wheel', (e) => {
      e.preventDefault();
      const before = this.screenToWorld(e.clientX, e.clientY);
      const factor = e.deltaY < 0 ? 1.12 : 0.89;
      const nextZ = Math.max(0.42, Math.min(2.2, this.cam.zoom * factor));
      this.cam.zoom = nextZ;
      this.cam.targetZoom = nextZ;
      const after = this.screenToWorld(e.clientX, e.clientY);
      this.cam.x += (before.wx - after.wx);
      this.cam.y += (before.wy - after.wy);
      this.cam.targetX = this.cam.x;
      this.cam.targetY = this.cam.y;
      this.onZoomChange(this.cam.zoom, this.getAltitude());
    }, { passive: false });
  }

  _resize() {
    const rect = this.container.getBoundingClientRect();
    const dpr = Math.min(window.devicePixelRatio || 1, 2);
    this.width = Math.max(320, rect.width);
    this.height = Math.max(240, rect.height);
    this.canvas.width = Math.floor(this.width * dpr);
    this.canvas.height = Math.floor(this.height * dpr);
    this.canvas.style.width = `${this.width}px`;
    this.canvas.style.height = `${this.height}px`;
    this.ctx.setTransform(dpr, 0, 0, dpr, 0, 0);
  }

  screenToWorld(clientX, clientY) {
    const rect = this.canvas.getBoundingClientRect();
    const sx = clientX - rect.left;
    const sy = clientY - rect.top;
    return {
      wx: (sx - this.width / 2) / this.cam.zoom + this.cam.x,
      wy: (sy - this.height / 2) / this.cam.zoom + this.cam.y,
    };
  }

  worldToScreen(wx, wy) {
    return {
      sx: (wx - this.cam.x) * this.cam.zoom + this.width / 2,
      sy: (wy - this.cam.y) * this.cam.zoom + this.height / 2,
    };
  }

  getAltitude() {
    if (this.cam.zoom < 0.72) return 'overview';
    if (this.cam.zoom > 1.32) return 'microscope';
    return 'blueprint';
  }

  setAltitude(mode) {
    const z = mode === 'overview' ? 0.62 : mode === 'microscope' ? 1.52 : 1.0;
    this.cam.targetZoom = z;
    this.onZoomChange(z, mode);
  }

  zoomBy(factor) {
    const z = Math.max(0.42, Math.min(2.2, this.cam.targetZoom * factor));
    this.cam.targetZoom = z;
    this.onZoomChange(z, this.getAltitude());
  }

  tidyLayout() {
    this.pinnedPos.clear();
    this._rebuildLayout();
    this.fitToContent();
  }

  fitToContent() {
    if (!this.nodes.length) return;
    let minX = Infinity, minY = Infinity, maxX = -Infinity, maxY = -Infinity;
    for (const n of this.nodes) {
      minX = Math.min(minX, n.x);
      minY = Math.min(minY, n.y);
      maxX = Math.max(maxX, n.x + n.w);
      maxY = Math.max(maxY, n.y + n.h);
    }
    const pad = 72;
    const bw = Math.max(200, maxX - minX + pad * 2);
    const bh = Math.max(200, maxY - minY + pad * 2 + 48);
    const z = Math.max(0.5, Math.min(1.12, Math.min(this.width / bw, this.height / bh)));
    this.cam.targetX = (minX + maxX) / 2;
    this.cam.targetY = (minY + maxY) / 2 + 16;
    this.cam.targetZoom = z;
    if (!this.hasFittedOnce) {
      this.cam.x = this.cam.targetX;
      this.cam.y = this.cam.targetY;
      this.cam.zoom = z;
      this.hasFittedOnce = true;
    }
    this.onZoomChange(z, this.getAltitude());
  }

  focusNode(id) {
    const n = this.nodes.find(x => x.id === id);
    if (!n) return;
    this.cam.targetX = n.x + n.w / 2;
    this.cam.targetY = n.y + n.h / 2;
    if (this.cam.targetZoom < 0.95) this.cam.targetZoom = 1.05;
    this.selected = { type: n.kind, id: n.id, data: n.data };
    this.onSelect(this.selected);
  }

  setLens(lens) {
    this.lens = lens;
  }

  setLayers(layers) {
    this.layers = { ...this.layers, ...layers };
    this._rebuildLayout();
  }

  setDiffBaseline(baselineTopo) {
    this.diffBaseline = baselineTopo || null;
  }

  setData({ topology, effectiveZones, drc, plan, telemetryHistory }) {
    this.topology = topology;
    this.effectiveZones = effectiveZones || [];
    this.drc = drc || { findings: [], byZone: new Map(), byWire: new Map() };
    this.plan = plan || null;
    if (Array.isArray(telemetryHistory)) this.telemetryHistory = telemetryHistory;
    this._rebuildLayout();
    if (!this.hasFittedOnce && this.nodes.length > 0) {
      this.fitToContent();
    }
  }

  _rebuildLayout() {
    this.nodes = [];
    this.procs = [];
    this.wires = [];
    this.drcPins = [];
    if (!this.topology) return;

    const allProcs = (this.topology.processes || []).filter(
      p => this.showHousekeeping || !isHousekeepingProc(p)
    );
    const procsByZone = new Map();
    for (const p of allProcs) {
      const dom = p.domain || '0x0000000000000001';
      if (!procsByZone.has(dom)) procsByZone.set(dom, []);
      procsByZone.get(dom).push(p);
    }

    const sysZone = this.effectiveZones.find(z => isSystemZone(z)) || {
      id: '0x0000000000000001',
      label: 'System',
      color: '#38bdf8',
      is_system: true,
      processes: (procsByZone.get('0x0000000000000001') || []).length,
    };
    const userZones = this.effectiveZones.filter(z => !isSystemZone(z));

    const place = (id, defX, defY) => {
      const pin = this.pinnedPos.get(id);
      return pin ? { x: pin.x, y: pin.y } : { x: defX, y: defY };
    };

    const showNet = Boolean(this.layers.network);
    const showFs = Boolean(this.layers.filesystem);
    const showCaps = Boolean(this.layers.capabilities);
    const showObs = Boolean(this.layers.observability);
    const showAct = Boolean(this.layers.activity);

    // Collect live per-process network & filesystem scopes from procmgr Authority_Snapshot
    const liveListeners = [];
    const liveOutbound = [];
    const volumeMap = new Map(); // normalized path -> { path, mounts: [{ fromId, fromLabel, mode }] }

    const normVolPath = (p) => {
      const clean = String(p || '').trim().replace(/\/+$/, '');
      if (!clean || !clean.startsWith('@')) return '';
      const segs = clean.split('/');
      return segs.length >= 3 ? `${segs[0]}/${segs[1]}` : clean;
    };

    const recordVolume = (rawPath, fromId, fromLabel, mode) => {
      const path = normVolPath(rawPath);
      if (!path) return;
      if (!volumeMap.has(path)) volumeMap.set(path, { path, mounts: [] });
      const entry = volumeMap.get(path);
      const exists = entry.mounts.find(m => m.fromId === fromId && m.mode === mode);
      if (!exists) entry.mounts.push({ fromId, fromLabel, mode });
    };

    for (const p of allProcs) {
      const domId = p.domain || sysZone.id;
      for (const ns of parseNetSummary(p.net_summary)) {
        if (ns.op === 'listen_tcp') liveListeners.push({ proc: p, domId, scope: ns });
        else liveOutbound.push({ proc: p, domId, scope: ns });
      }
      for (const fs of parseFsSummary(p.fs_summary)) {
        recordVolume(fs.path, domId, p.name, fs.mode);
      }
    }

    // 1. Left column: Network Layer nodes + Users & Activity Session Operator nodes
    let leftY = 36;
    if (showNet) {
      const inPos = place('res:ingress', 24, leftY);
      const listenerCount = liveListeners.length + userZones.filter(z => !z._revoked && Number(z.listen_first || 0) > 0 && Number(z.listen_last || 0) < 65000).length;
      this.nodes.push({
        id: 'res:ingress', kind: 'resource', layer: 'network',
        x: inPos.x, y: inPos.y, w: 196, h: 60,
        title: 'Inbound Ports', subtitle: `${listenerCount} active/planned listener(s)`, color: '#10b981',
        icon: 'IN', data: { id: 'res:ingress', label: 'Inbound TCP Listeners', kind: 'ingress', listeners: liveListeners },
      });
      leftY += 80;

      const wanPos = place('res:wan', 24, leftY);
      this.nodes.push({
        id: 'res:wan', kind: 'resource', layer: 'network',
        x: wanPos.x, y: wanPos.y, w: 196, h: 60,
        title: 'Internet Egress', subtitle: 'WAN · TLS / TCP / DNS', color: '#38bdf8',
        icon: 'WAN', data: { id: 'res:wan', label: 'Internet Egress (WAN)', kind: 'wan', outbound: liveOutbound },
      });
      leftY += 80;

      const lanPos = place('res:lan', 24, leftY);
      this.nodes.push({
        id: 'res:lan', kind: 'resource', layer: 'network',
        x: lanPos.x, y: lanPos.y, w: 196, h: 60,
        title: 'Local Network', subtitle: 'LAN · Private Subnets', color: '#60a5fa',
        icon: 'LAN', data: { id: 'res:lan', label: 'Local Network (LAN)', kind: 'lan' },
      });
      leftY += 84;
    }

    // Users & Activity Layer: live Remote Operators / Active Sessions (falls back to active peer)
    const sessions = (this.topology.sessions && this.topology.sessions.length)
      ? this.topology.sessions
      : (this.topology.peer?.name ? [{
          name: this.topology.peer.name,
          fp: this.topology.peer.fp || '',
          auth: this.topology.peer.auth || 'mtls',
          domain: this.topology.peer.domain || '0x0',
          scopes: this.topology.peer.scopes || 0,
          requests: 1,
        }] : []);

    if (showAct || showNet) {
      const visibleSessions = showAct ? sessions.slice(0, 4) : sessions.slice(0, 1);
      visibleSessions.forEach((s, si) => {
        const sid = si === 0 ? 'peer:bridge' : `peer:sess:${si}`;
        const pPos = place(sid, 24, leftY);
        const authTag = s.auth === 'mtls' ? 'TLS 1.3 mTLS' : 'Consent Enrolled';
        this.nodes.push({
          id: sid, kind: 'peer', layer: 'activity',
          x: pPos.x, y: pPos.y, w: 196, h: 70,
          title: s.name || 'Operator',
          subtitle: `${authTag} · ${s.requests || 1} req`,
          color: '#f472b6', icon: showAct ? 'USR' : 'TLS',
          data: { ...s, isSession: true },
        });
        leftY += 84;
      });
    }

    // 2. Center/Top Grid: User, Agent, Service, and Planned Trust Zones
    const cols = userZones.length <= 2 ? 2 : Math.min(3, Math.ceil(Math.sqrt(userZones.length)));
    const zoneW = 288;
    const colGap = 48;
    const rowGap = 36;
    const startX = 288;
    const startY = 36;
    let userMaxY = 216;

    userZones.forEach((z, idx) => {
      const zProcs = procsByZone.get(z.id) || [];
      const col = idx % cols;
      const row = Math.floor(idx / cols);
      const visibleCount = Math.min(zProcs.length, 6);
      const procRows = Math.ceil(visibleCount / 2);
      const zH = Math.max(144, 96 + procRows * 30 + (zProcs.length > 6 ? 20 : 0));
      const defX = startX + col * (zoneW + colGap);
      const defY = startY + row * (172 + rowGap);
      const pos = place(z.id, defX, defY);
      userMaxY = Math.max(userMaxY, pos.y + zH);

      const node = {
        id: z.id, kind: 'zone', isSystem: false,
        x: pos.x, y: pos.y, w: zoneW, h: zH,
        color: parseHexColor(z.color, '#2563eb'),
        data: z, procs: zProcs,
      };
      this.nodes.push(node);

      if (!z._revoked) {
        const mode = z.allow_write === false ? 'RO' : (z.ephemeral ? 'TMP' : 'RW');
        recordVolume(z.storage_root || `@system/zones/${String(z.label || 'zone').toLowerCase()}`, z.id, z.label, mode);
      }

      const pw = 124, ph = 24;
      zProcs.slice(0, 6).forEach((p, pi) => {
        const pc = pi % 2;
        const pr = Math.floor(pi / 2);
        this.procs.push({
          id: p.pid, zoneId: z.id,
          x: node.x + 14 + pc * (pw + 12),
          y: node.y + 66 + pr * (ph + 6),
          w: pw, h: ph, isDriver: false, data: p,
        });
      });
    });

    // 3. Bottom-Center: SYSTEM ZONE (Core Services + Hardware Drivers) placed cleanly below User Zones
    const sysProcs = procsByZone.get(sysZone.id) || [];
    const drivers = sysProcs.filter(isDriverProc);
    const services = sysProcs.filter(p => !isDriverProc(p));
    const svcRows = Math.max(1, Math.ceil(services.length / 3));
    const drvRows = drivers.length ? Math.ceil(drivers.length / 3) : 0;
    const sysW = 432;
    const sysH = 74 + svcRows * 28 + (drvRows ? 26 + drvRows * 28 : 0) + 16;
    const sysPos = place(sysZone.id, 288, Math.max(252, userMaxY + 44));
    const sysNode = {
      id: sysZone.id, kind: 'zone', isSystem: true,
      x: sysPos.x, y: sysPos.y, w: sysW, h: sysH,
      color: '#38bdf8', data: sysZone, services, drivers,
    };
    this.nodes.push(sysNode);

    const chipW = 128, chipH = 22, chipGapX = 8, chipGapY = 6;
    services.forEach((p, i) => {
      const col = i % 3;
      const row = Math.floor(i / 3);
      this.procs.push({
        id: p.pid, zoneId: sysZone.id,
        x: sysNode.x + 14 + col * (chipW + chipGapX),
        y: sysNode.y + 62 + row * (chipH + chipGapY),
        w: chipW, h: chipH, isDriver: false, data: p,
      });
    });
    const drvStartY = sysNode.y + 62 + svcRows * (chipH + chipGapY) + 22;
    drivers.forEach((p, i) => {
      const col = i % 3;
      const row = Math.floor(i / 3);
      this.procs.push({
        id: p.pid, zoneId: sysZone.id,
        x: sysNode.x + 14 + col * (chipW + chipGapX),
        y: drvStartY + row * (chipH + chipGapY),
        w: chipW, h: chipH, isDriver: true, data: p,
      });
    });

    // 4. Right Perimeter: Dynamic Filesystem Layer Volumes (prioritize Zone / SaaS volumes first!)
    const rightX = Math.max(984, startX + cols * (zoneW + colGap) + 48);
    let rightY = 36;

    if (showFs) {
      const volPriority = (v) => {
        if (v.path.startsWith('@data/')) return 0;
        if (v.path.startsWith('@system/zones')) return 1;
        if (v.path.startsWith('@nvme:0/work')) return 2;
        if (v.path.startsWith('@system/tls')) return 3;
        return 4;
      };
      const volumes = [...volumeMap.values()]
        .sort((a, b) => volPriority(a) - volPriority(b))
        .slice(0, 7);
      if (volumes.length === 0) {
        volumes.push({ path: '@system/zones', mounts: [] });
      }
      volumes.forEach((v) => {
        const vid = `vol:${v.path}`;
        const vPos = place(vid, rightX, rightY);
        const hasRW = v.mounts.some(m => m.mode === 'RW');
        const rwCount = v.mounts.filter(m => m.mode === 'RW').length;
        const roCount = v.mounts.filter(m => m.mode === 'RO').length;
        const sub = `${rwCount ? `${rwCount} RW` : ''}${rwCount && roCount ? ' · ' : ''}${roCount ? `${roCount} RO` : ''}` || 'VFS Mount';
        this.nodes.push({
          id: vid, kind: 'resource', layer: 'filesystem',
          x: vPos.x, y: vPos.y, w: 204, h: 58,
          title: v.path, subtitle: sub,
          color: hasRW ? '#a78bfa' : '#818cf8',
          icon: hasRW ? 'RW' : 'RO',
          data: { id: vid, label: `Volume ${v.path}`, kind: 'volume', path: v.path, mounts: v.mounts },
        });
        rightY += 74;
      });
    }

    if (showCaps) {
      const secPos = place('res:secrets', rightX, Math.max(rightY + 12, 260));
      this.nodes.push({
        id: 'res:secrets', kind: 'resource', layer: 'capabilities',
        x: secPos.x, y: secPos.y, w: 204, h: 64,
        title: 'Secrets Vault', subtitle: 'secrets.svc · AES-256-GCM', color: '#fbbf24',
        icon: 'KEY', data: { id: 'res:secrets', label: 'Secrets Vault (secrets.svc)', kind: 'secrets' },
      });
      rightY = Math.max(rightY + 12, 260) + 78;
    }

    if (showObs) {
      const totalMem = allProcs.reduce((acc, p) => acc + Number(p.frames || 0), 0);
      const actCount = (this.topology.activity || []).length;
      const deniedCount = (this.topology.activity || []).filter(a => a.outcome === 'denied').length;
      const obsPos = place('res:observability', rightX, Math.max(rightY + 8, 344));
      this.nodes.push({
        id: 'res:observability', kind: 'resource', layer: 'observability',
        x: obsPos.x, y: obsPos.y, w: 204, h: 66,
        title: 'Observability Hub',
        subtitle: `${formatMemMB(totalMem)} · ${actCount} evt${deniedCount ? ` · ${deniedCount} deny` : ''}`,
        color: '#22d3ee', icon: 'OBS',
        data: {
          id: 'res:observability',
          label: 'Observability Hub (logstore + metrics)',
          kind: 'observability',
          totalMem,
          procCount: allProcs.length,
          activityCount: actCount,
          deniedCount,
        },
      });
    }

    // 5. Build Layered Capability Conduits (Manhattan orthogonal routing)
    const byId = new Map(this.nodes.map(n => [n.id, n]));
    const inNode = byId.get('res:ingress');
    const wanNode = byId.get('res:wan');
    const lanNode = byId.get('res:lan');
    const peerNode = byId.get('peer:bridge');
    const secNode = byId.get('res:secrets');
    const obsNode = byId.get('res:observability');
    const peer = this.topology.peer || {};

    const addWire = (id, fromNode, toNode, kind, layer, color, label, dashed = false, sideFrom = 'left', sideTo = 'right', offsetFrom = 0.5, offsetTo = 0.5, bendFrac = 0.5) => {
      if (!fromNode || !toNode) return;
      const pts = this._routeOrthogonal(fromNode, toNode, sideFrom, sideTo, offsetFrom, offsetTo, bendFrac);
      const mid = pts[Math.floor(pts.length / 2)];
      const prev = pts[Math.max(0, Math.floor(pts.length / 2) - 1)];
      const lx = (mid.x + prev.x) / 2;
      const ly = (mid.y + prev.y) / 2;
      const wireFindings = this.drc.byWire?.get(id) || [];
      this.wires.push({
        id, from: fromNode.id, to: toNode.id, kind, layer, color, label, dashed, pts, lx, ly,
        findings: wireFindings,
      });
      if (wireFindings.length) {
        const sev = wireFindings.some(f => f.severity === 'error') ? 'error' : 'warn';
        this.drcPins.push({
          x: lx, y: ly - 16, r: 9, severity: sev, count: wireFindings.length,
          data: wireFindings[0],
        });
      }
    };

    // NETWORK LAYER WIRES
    if (showNet) {
      // Live Bridge Peer -> System Zone + scoped Agent Zone
      addWire('peer->sys', peerNode, sysNode, 'peer', 'network', '#f472b6', 'TLS 1.3 :8445', false, 'right', 'left', 0.5, 0.3, 0.5);
      if (peer.domain && peer.domain !== '0x0' && byId.has(peer.domain)) {
        addWire('peer->scope', peerNode, byId.get(peer.domain), 'peer', 'network', '#f472b6', 'Scoped', true, 'right', 'left', 0.3, 0.7, 0.35);
      }

      // Live process inbound listeners from procmgr (e.g. ccl-remote.app LISTEN tcp:8445)
      liveListeners.forEach((item, idx) => {
        const hostNode = byId.get(item.domId);
        addWire(
          `listen:${item.proc.pid}:${idx}`,
          inNode, hostNode, 'listen', 'network', '#10b981',
          `${item.proc.name.replace(/\.(app|svc)$/i, '')} :${item.scope.ports}`,
          false, 'right', 'left', 0.5, 0.16 + (idx % 4) * 0.12, 0.28 + (idx % 3) * 0.08
        );
      });

      // Live process outbound scopes (e.g. tls.svc CONNECT tcp:443+dns)
      const seenOutDom = new Set();
      liveOutbound.forEach((item, idx) => {
        const key = `${item.domId}:${item.scope.ports}`;
        if (seenOutDom.has(key)) return;
        seenOutDom.add(key);
        const hostNode = byId.get(item.domId);
        addWire(
          `out:${item.proc.pid}:${idx}`,
          hostNode, wanNode, 'wan', 'network', '#22d3ee',
          `${item.scope.label}`,
          false, 'left', 'right', 0.78, 0.72, 0.45
        );
      });

      // Zone-level Network Layer wires & SaaS inter-service port links
      const listenersByPort = new Map();
      for (const z of userZones) {
        if (!z._revoked && Number(z.listen_first || 0) > 0 && Number(z.listen_last || 0) < 65000) {
          listenersByPort.set(String(z.listen_first), z);
        }
      }

      userZones.forEach((z, zi) => {
        const zn = byId.get(z.id);
        if (!zn || z._revoked) return;
        const nm = netModeOf(z);
        const lane = (zi % 3) * 0.09;
        const pFirst = Number(z.listen_first || 0);
        const pLast = Number(z.listen_last || pFirst);
        if (pFirst > 0 && pLast < 65000) {
          addWire(`${z.id}->ingress`, inNode, zn, 'listen', 'network', '#10b981',
            `LISTEN :${pFirst}${pLast > pFirst ? '-' + pLast : ''}`, Boolean(z.frozen),
            'right', 'left', 0.35 + lane, 0.24, 0.32 + lane);
        }
        if (nm !== 'none') {
          addWire(`${z.id}->wan`, zn, wanNode, 'wan', 'network', '#38bdf8',
            z.frozen ? 'PAUSED' : (pFirst > 0 && pLast >= 65000 ? 'WAN :*' : 'WAN'), Boolean(z.frozen),
            'left', 'right', 0.48, 0.38 + lane, 0.46 + lane);
        }
        if (nm === 'full') {
          addWire(`${z.id}->lan`, zn, lanNode, 'lan', 'network', '#60a5fa',
            z.frozen ? 'PAUSED' : 'LAN', Boolean(z.frozen),
            'left', 'right', 0.72, 0.5, 0.64 - lane);
        }
        // Inter-service SaaS connection wires (e.g. Edge-Proxy -> API-Worker :8080 -> Data-Store :5432)
        for (const portTok of String(z.connect_ports || '').split(/[,\s]+/).filter(Boolean)) {
          const targetZ = listenersByPort.get(portTok);
          if (targetZ && targetZ.id !== z.id && byId.has(targetZ.id)) {
            addWire(`${z.id}->svc:${targetZ.id}:${portTok}`, zn, byId.get(targetZ.id), 'service', 'network',
              '#34d399', `TCP :${portTok}`, false, 'right', 'left', 0.5, 0.5, 0.5);
          }
        }
      });
    }

    // FILESYSTEM LAYER WIRES (Real per-process & per-zone mount traces!)
    if (showFs) {
      let fsIdx = 0;
      for (const [path, info] of volumeMap.entries()) {
        const vn = byId.get(`vol:${path}`);
        if (!vn) continue;
        info.mounts.forEach((m, mi) => {
          const srcNode = byId.get(m.fromId);
          if (!srcNode) return;
          const isRW = m.mode === 'RW';
          const isTmp = m.mode === 'TMP';
          const color = isRW ? '#a78bfa' : isTmp ? '#22d3ee' : '#818cf8';
          const bend = 0.32 + ((fsIdx + mi) % 4) * 0.14;
          addWire(
            `fs:${m.fromId}->${path}`,
            srcNode, vn, 'storage', 'filesystem', color,
            `${m.mode}`, !isRW, 'right', 'left',
            0.28 + ((fsIdx + mi) % 3) * 0.16, 0.5, bend
          );
        });
        fsIdx++;
      }
    }

    // CAPABILITIES & SECRETS LAYER WIRES
    if (showCaps) {
      userZones.forEach((z, zi) => {
        const zn = byId.get(z.id);
        if (!zn || z._revoked) return;
        const lane = (zi % 3) * 0.1;
        if (z.roles?.secrets && secNode) {
          addWire(`${z.id}->secrets`, zn, secNode, 'secrets', 'capabilities', '#fbbf24', 'VAULT', !z.shielded, 'right', 'left', 0.78, 0.5, 0.68 - lane);
        }
        addWire(`sys->${z.id}`, sysNode, zn, 'ipc', 'capabilities', '#475569', '', true, 'top', 'bottom', 0.3 + lane, 0.5, 0.5);
      });
    }

    // OBSERVABILITY LAYER WIRES (logstore + metrics telemetry feeds)
    if (showObs && obsNode) {
      addWire('obs->sys', sysNode, obsNode, 'telemetry', 'observability', '#22d3ee', 'LOGS + METRICS', true, 'right', 'left', 0.84, 0.55, 0.58);
      userZones.forEach((z, zi) => {
        const zn = byId.get(z.id);
        if (!zn || z._revoked) return;
        addWire(`obs->${z.id}`, zn, obsNode, 'telemetry', 'observability', '#22d3ee',
          z._planned ? 'HEALTH' : 'TELEM', true, 'right', 'left', 0.86, 0.35 + (zi % 3) * 0.15, 0.76);
      });
    }

    // USERS & ACTIVITY LAYER WIRES (active operators -> their bound Trust Zones + recent action tags)
    if (showAct) {
      const recentAct = (this.topology.activity || [])[0];
      sessions.slice(0, 4).forEach((s, si) => {
        const sid = si === 0 ? 'peer:bridge' : `peer:sess:${si}`;
        const sn = byId.get(sid);
        if (!sn) return;
        const targetZone = (s.domain && s.domain !== '0x0' && byId.has(s.domain))
          ? byId.get(s.domain)
          : sysNode;
        const actLabel = (recentAct && recentAct.actor === s.name)
          ? `${recentAct.action}${recentAct.outcome === 'denied' ? ' · DENY' : ''}`
          : (s.auth === 'mtls' ? 'mTLS' : 'Enrolled');
        const col = (recentAct && recentAct.actor === s.name && recentAct.outcome === 'denied') ? '#ef4444' : '#f472b6';
        if (!(showNet && sid === 'peer:bridge' && targetZone === sysNode)) {
          addWire(`act:${sid}->${targetZone.id}`, sn, targetZone, 'peer', 'activity', col, actLabel, false, 'right', 'left', 0.5, 0.5, 0.44);
        }
      });
    }

    // 6. Pin DRC Diagnostic Badges onto Zone corners
    for (const n of this.nodes) {
      if (n.kind !== 'zone') continue;
      const zf = this.drc.byZone?.get(n.id) || [];
      if (!zf.length) continue;
      const sev = zf.some(f => f.severity === 'error')
        ? 'error'
        : zf.some(f => f.severity === 'warn') ? 'warn' : 'info';
      this.drcPins.push({
        x: n.x + n.w - 4,
        y: n.y - 4,
        r: 11,
        severity: sev,
        count: zf.length,
        data: zf[0],
      });
    }
  }

  _anchorOf(node, side, offset = 0.5) {
    const f = Math.max(0.15, Math.min(0.85, offset));
    switch (side) {
      case 'left':   return { x: node.x, y: node.y + node.h * f };
      case 'right':  return { x: node.x + node.w, y: node.y + node.h * f };
      case 'top':    return { x: node.x + node.w * f, y: node.y };
      case 'bottom': return { x: node.x + node.w * f, y: node.y + node.h };
      default:       return { x: node.x + node.w * 0.5, y: node.y + node.h * 0.5 };
    }
  }

  _routeOrthogonal(a, b, sideA, sideB, offA = 0.5, offB = 0.5, bendFrac = 0.5) {
    const p1 = this._anchorOf(a, sideA, offA);
    const p2 = this._anchorOf(b, sideB, offB);
    if (sideA === 'top' || sideA === 'bottom') {
      const midY = p1.y + (p2.y - p1.y) * bendFrac;
      return [p1, { x: p1.x, y: midY }, { x: p2.x, y: midY }, p2];
    }
    const midX = p1.x + (p2.x - p1.x) * bendFrac;
    return [p1, { x: midX, y: p1.y }, { x: midX, y: p2.y }, p2];
  }

  _hitTest(wx, wy) {
    // 1. DRC diagnostic pins first (highest priority)
    for (let i = this.drcPins.length - 1; i >= 0; i--) {
      const pin = this.drcPins[i];
      if (Math.hypot(wx - pin.x, wy - pin.y) <= pin.r + 4) {
        return { type: 'drc', id: pin.data.id, data: pin.data };
      }
    }
    // 2. Process chips inside zones (only at Blueprint / Microscope altitude)
    if (this.getAltitude() !== 'overview') {
      for (let i = this.procs.length - 1; i >= 0; i--) {
        const p = this.procs[i];
        if (wx >= p.x && wx <= p.x + p.w && wy >= p.y && wy <= p.y + p.h) {
          return { type: 'proc', id: p.id, zoneId: p.zoneId, data: p.data };
        }
      }
    }
    // 3. Zones & external resources
    for (let i = this.nodes.length - 1; i >= 0; i--) {
      const n = this.nodes[i];
      if (wx >= n.x && wx <= n.x + n.w && wy >= n.y && wy <= n.y + n.h) {
        return { type: n.kind, id: n.id, data: n.data };
      }
    }
    return null;
  }

  _updateTooltip(clientX, clientY, hit) {
    const tip = document.getElementById('hud-tooltip');
    if (!tip) return;
    if (!hit) {
      tip.classList.add('hidden');
      return;
    }
    let html = '';
    if (hit.type === 'drc') {
      const f = hit.data;
      html = `<strong>${f.rule}: ${f.title}</strong><div class="tip-sub">${f.detail}</div>`;
    } else if (hit.type === 'zone') {
      const z = hit.data;
      const flags = [];
      if (z._planned) flags.push('PLANNED +');
      if (z._revoked) flags.push('REVOKE -');
      if (z.frozen) flags.push('FROZEN');
      if (z.shielded) flags.push('SHIELDED');
      flags.push(netModeOf(z).toUpperCase());
      html = `<strong>${z.label}</strong><div class="tip-sub">${flags.join(' · ')} · ${z.processes || 0} proc(s) · Right-click for actions</div>`;
    } else if (hit.type === 'proc') {
      const p = hit.data;
      html = `<strong>${p.name}</strong><div class="tip-sub">PID ${p.pid} · ${p.state} · ${formatMemMB(p.frames)} · ${p.class}</div>`;
    } else if (hit.type === 'resource') {
      html = `<strong>${hit.data.label}</strong><div class="tip-sub">Capability Boundary Node</div>`;
    } else if (hit.type === 'peer') {
      html = `<strong>${hit.data.name || 'Bridge Peer'}</strong><div class="tip-sub">Active TLS 1.3 Remote Operator</div>`;
    }
    tip.innerHTML = html;
    const rect = this.container.getBoundingClientRect();
    tip.style.left = `${Math.min(rect.width - 280, Math.max(12, clientX - rect.left + 14))}px`;
    tip.style.top = `${Math.min(rect.height - 72, Math.max(12, clientY - rect.top + 14))}px`;
    tip.classList.remove('hidden');
  }

  _loop() {
    this.animT += 0.016;
    // Smooth camera easing
    this.cam.x += (this.cam.targetX - this.cam.x) * 0.18;
    this.cam.y += (this.cam.targetY - this.cam.y) * 0.18;
    this.cam.zoom += (this.cam.targetZoom - this.cam.zoom) * 0.18;

    this._render();
    requestAnimationFrame(() => this._loop());
  }

  _render() {
    const ctx = this.ctx;
    const w = this.width;
    const h = this.height;
    ctx.clearRect(0, 0, w, h);

    // 1. Obsidian-slate CAD background
    ctx.fillStyle = '#0a0f18';
    ctx.fillRect(0, 0, w, h);

    // 2. World transform
    ctx.save();
    ctx.translate(w / 2, h / 2);
    ctx.scale(this.cam.zoom, this.cam.zoom);
    ctx.translate(-this.cam.x, -this.cam.y);

    this._drawGrid(ctx);
    this._drawWires(ctx);
    for (const n of this.nodes) {
      if (n.kind === 'zone') this._drawZoneNode(ctx, n);
      else this._drawResourceNode(ctx, n);
    }
    this._drawDrcPins(ctx);

    ctx.restore();
  }

  _drawGrid(ctx) {
    const halfW = (this.width / 2) / this.cam.zoom + 60;
    const halfH = (this.height / 2) / this.cam.zoom + 60;
    const minX = Math.floor((this.cam.x - halfW) / GRID_STEP) * GRID_STEP;
    const maxX = Math.ceil((this.cam.x + halfW) / GRID_STEP) * GRID_STEP;
    const minY = Math.floor((this.cam.y - halfH) / GRID_STEP) * GRID_STEP;
    const maxY = Math.ceil((this.cam.y + halfH) / GRID_STEP) * GRID_STEP;

    // Major architectural blueprint lines (every 120px)
    ctx.strokeStyle = 'rgba(56, 189, 248, 0.045)';
    ctx.lineWidth = 1 / this.cam.zoom;
    ctx.beginPath();
    for (let x = minX; x <= maxX; x += GRID_STEP) {
      if (x % (GRID_STEP * 5) === 0) {
        ctx.moveTo(x, minY);
        ctx.lineTo(x, maxY);
      }
    }
    for (let y = minY; y <= maxY; y += GRID_STEP) {
      if (y % (GRID_STEP * 5) === 0) {
        ctx.moveTo(minX, y);
        ctx.lineTo(maxX, y);
      }
    }
    ctx.stroke();

    // Subtle CAD dot-grid
    if (this.cam.zoom > 0.55) {
      ctx.fillStyle = 'rgba(148, 163, 184, 0.13)';
      const dot = 1.2 / this.cam.zoom;
      for (let x = minX; x <= maxX; x += GRID_STEP) {
        for (let y = minY; y <= maxY; y += GRID_STEP) {
          ctx.fillRect(x - dot / 2, y - dot / 2, dot, dot);
        }
      }
    }
  }

  _wireAlpha(wire) {
    const selId = this.selected?.id;
    const connected = selId && (wire.from === selId || wire.to === selId);
    if (this.lens === 'flow') {
      if (wire.kind === 'wan' || wire.kind === 'lan' || wire.kind === 'peer') return 0.95;
      return 0.14;
    }
    if (this.lens === 'pressure') return connected ? 0.85 : 0.18;
    if (this.lens === 'drift') {
      const hasFindings = wire.findings && wire.findings.length > 0;
      return hasFindings || connected ? 0.9 : 0.15;
    }
    if (selId && this.selected.type === 'zone') {
      return connected ? 0.95 : 0.22;
    }
    return wire.kind === 'ipc' ? 0.25 : 0.68;
  }

  _drawWires(ctx) {
    for (const w of this.wires) {
      const hasErr = w.findings?.some(f => f.severity === 'error');
      const hasWarn = !hasErr && w.findings?.some(f => f.severity === 'warn');
      const stroke = hasErr ? '#ef4444' : hasWarn ? '#f59e0b' : w.color;
      const alpha = (hasErr || hasWarn) ? 0.95 : this._wireAlpha(w);

      ctx.save();
      ctx.globalAlpha = alpha;
      ctx.strokeStyle = stroke;
      ctx.lineWidth = (hasErr || this.lens === 'flow') ? 2.2 : 1.5;
      if (w.dashed) ctx.setLineDash([5, 5]);

      ctx.beginPath();
      w.pts.forEach((p, idx) => {
        if (idx === 0) ctx.moveTo(p.x, p.y);
        else ctx.lineTo(p.x, p.y);
      });
      ctx.stroke();
      ctx.setLineDash([]);

      // Endpoints (CAD solder dots)
      const p0 = w.pts[0];
      const pEnd = w.pts[w.pts.length - 1];
      ctx.fillStyle = stroke;
      ctx.beginPath(); ctx.arc(p0.x, p0.y, 3, 0, Math.PI * 2); ctx.fill();
      ctx.beginPath(); ctx.arc(pEnd.x, pEnd.y, 3, 0, Math.PI * 2); ctx.fill();

      // Animated telemetry pulse along active conduits (Flow or Capabilities lens)
      if ((this.lens === 'flow' || w.kind === 'peer' || w.kind === 'wan') && !w.dashed && alpha > 0.35) {
        const pos = this._samplePolyline(w.pts, (this.animT * 0.35 + (w.id.length * 0.13)) % 1);
        ctx.fillStyle = '#ffffff';
        ctx.beginPath();
        ctx.arc(pos.x, pos.y, 2.5, 0, Math.PI * 2);
        ctx.fill();
      }

      // Conduit inline pill label
      if (w.label && alpha > 0.25) {
        ctx.font = '600 9.5px ui-monospace, SFMono-Regular, Menlo, monospace';
        const tw = ctx.measureText(w.label).width + 12;
        const th = 16;
        roundRectPath(ctx, w.lx - tw / 2, w.ly - th / 2, tw, th, 4);
        ctx.fillStyle = '#0d1522';
        ctx.fill();
        ctx.strokeStyle = stroke;
        ctx.lineWidth = 1;
        ctx.stroke();
        ctx.fillStyle = stroke;
        ctx.textAlign = 'center';
        ctx.textBaseline = 'middle';
        ctx.fillText(w.label, w.lx, w.ly + 0.5);
      }
      ctx.restore();
    }
  }

  _samplePolyline(pts, t) {
    let total = 0;
    const segs = [];
    for (let i = 0; i < pts.length - 1; i++) {
      const len = Math.hypot(pts[i + 1].x - pts[i].x, pts[i + 1].y - pts[i].y);
      segs.push({ a: pts[i], b: pts[i + 1], len });
      total += len;
    }
    let d = t * total;
    for (const s of segs) {
      if (d <= s.len || s.len === 0) {
        const u = s.len ? d / s.len : 0;
        return { x: s.a.x + (s.b.x - s.a.x) * u, y: s.a.y + (s.b.y - s.a.y) * u };
      }
      d -= s.len;
    }
    return pts[pts.length - 1];
  }

  _nodeOpacity(n) {
    if (this.lens !== 'drift') return 1.0;
    const z = n.data || {};
    if (z._planned || z._revoked || z._modified || z._freezeDelta) return 1.0;
    if (this.diffBaseline && n.kind === 'zone') {
      const baseZ = (this.diffBaseline.zones || []).find(b => b.id === n.id);
      if (!baseZ || baseZ.processes !== z.processes || baseZ.frozen !== z.frozen) return 1.0;
    }
    return 0.32;
  }

  _drawResourceNode(ctx, n) {
    const isSel = this.selected?.id === n.id;
    ctx.save();
    ctx.globalAlpha = this._nodeOpacity(n);
    roundRectPath(ctx, n.x, n.y, n.w, n.h, 10);
    ctx.fillStyle = isSel ? '#131d2e' : '#0f1724';
    ctx.fill();
    ctx.strokeStyle = isSel ? '#ffffff' : hexAlpha(n.color, 0.72);
    ctx.lineWidth = isSel ? 2 : 1.25;
    ctx.stroke();

    // Left icon badge
    roundRectPath(ctx, n.x + 10, n.y + 12, 34, n.h - 24, 6);
    ctx.fillStyle = hexAlpha(n.color, 0.14);
    ctx.fill();
    ctx.strokeStyle = hexAlpha(n.color, 0.45);
    ctx.lineWidth = 1;
    ctx.stroke();

    ctx.fillStyle = n.color;
    ctx.font = '700 10px ui-monospace, SFMono-Regular, Menlo, monospace';
    ctx.textAlign = 'center';
    ctx.textBaseline = 'middle';
    ctx.fillText(n.icon, n.x + 27, n.y + n.h / 2);

    ctx.textAlign = 'left';
    ctx.fillStyle = '#f1f5f9';
    ctx.font = '600 12px -apple-system, BlinkMacSystemFont, "Segoe UI", sans-serif';
    ctx.fillText(truncate(n.title, 18), n.x + 54, n.y + n.h / 2 - 7);

    ctx.fillStyle = '#94a3b8';
    ctx.font = '500 10px ui-monospace, SFMono-Regular, Menlo, monospace';
    ctx.fillText(truncate(n.subtitle, 22), n.x + 54, n.y + n.h / 2 + 9);
    ctx.restore();
  }

  _drawZoneNode(ctx, n) {
    const z = n.data;
    const isSel = this.selected?.id === n.id;
    const alt = this.getAltitude();
    const isMicro = alt === 'microscope' || isSel;

    let accent = n.color;
    if (z._planned) accent = '#10b981';
    else if (z._revoked) accent = '#ef4444';
    else if (z.frozen) accent = '#38bdf8';

    // Pressure lens heat border
    const zProcs = n.isSystem ? [...(n.services || []), ...(n.drivers || [])] : (n.procs || []);
    const totalFrames = zProcs.reduce((acc, p) => acc + Number(p.frames || 0), 0);
    if (this.lens === 'pressure') {
      accent = totalFrames > 8192 ? '#f59e0b' : totalFrames > 2048 ? '#38bdf8' : '#34d399';
    }

    ctx.save();
    ctx.globalAlpha = this._nodeOpacity(n);

    // Enclosure fill & border
    roundRectPath(ctx, n.x, n.y, n.w, n.h, 12);
    ctx.fillStyle = z.frozen
      ? 'rgba(14, 30, 48, 0.92)'
      : z._planned
        ? 'rgba(10, 28, 24, 0.92)'
        : z._revoked
          ? 'rgba(34, 14, 18, 0.85)'
          : 'rgba(14, 21, 34, 0.94)';
    ctx.fill();

    if (z.shielded || z._planned) ctx.setLineDash([6, 4]);
    ctx.strokeStyle = isSel ? '#ffffff' : hexAlpha(accent, 0.82);
    ctx.lineWidth = isSel ? 2.2 : 1.4;
    ctx.stroke();
    ctx.setLineDash([]);

    // Top header tint bar
    roundRectPath(ctx, n.x + 1, n.y + 1, n.w - 2, 34, 11);
    ctx.fillStyle = hexAlpha(accent, 0.12);
    ctx.fill();

    // Zone title
    ctx.fillStyle = z._revoked ? '#fca5a5' : '#f8fafc';
    ctx.font = '700 12.5px -apple-system, BlinkMacSystemFont, "Segoe UI", sans-serif';
    ctx.textAlign = 'left';
    ctx.textBaseline = 'middle';
    ctx.fillText(truncate(String(z.label || 'Zone').toUpperCase(), 20), n.x + 14, n.y + 18);

    // Right status pill(s) in header
    const badges = [];
    if (n.isSystem) badges.push({ text: 'TCB · SYSTEM', color: '#38bdf8' });
    else {
      if (z._planned) badges.push({ text: 'PLAN +', color: '#10b981' });
      if (z._revoked) badges.push({ text: 'REVOKE -', color: '#ef4444' });
      if (z.frozen) badges.push({ text: 'FROZEN', color: '#38bdf8' });
      if (z.shielded) badges.push({ text: 'SHIELDED', color: '#a78bfa' });
      if (z.headless || z.allow_desktop === false) badges.push({ text: 'HEADLESS', color: '#34d399' });
      const nm = netModeOf(z);
      badges.push({
        text: nm === 'none' ? 'OFFLINE' : nm === 'web' ? 'WEB' : 'NET',
        color: nm === 'none' ? '#64748b' : '#38bdf8',
      });
    }

    let bx = n.x + n.w - 10;
    ctx.font = '600 9px ui-monospace, SFMono-Regular, Menlo, monospace';
    for (let i = badges.length - 1; i >= 0 && i >= badges.length - 3; i--) {
      const b = badges[i];
      const bw = ctx.measureText(b.text).width + 10;
      bx -= bw;
      roundRectPath(ctx, bx, n.y + 10, bw, 16, 4);
      ctx.fillStyle = hexAlpha(b.color, 0.16);
      ctx.fill();
      ctx.strokeStyle = hexAlpha(b.color, 0.45);
      ctx.lineWidth = 0.8;
      ctx.stroke();
      ctx.fillStyle = b.color;
      ctx.textAlign = 'center';
      ctx.fillText(b.text, bx + bw / 2, n.y + 18.5);
      bx -= 5;
    }

    // Subheader metadata line
    ctx.textAlign = 'left';
    ctx.font = '500 10px ui-monospace, SFMono-Regular, Menlo, monospace';
    ctx.fillStyle = '#94a3b8';
    const subLeft = n.isSystem
      ? `${(n.services || []).length} services · ${(n.drivers || []).length} drivers`
      : `${z.storage_root || '@system/zones/' + String(z.label || 'zone').toLowerCase()}`;
    ctx.fillText(truncate(subLeft, 34), n.x + 14, n.y + 48);

    ctx.textAlign = 'right';
    ctx.fillStyle = this.lens === 'pressure' || this.layers.observability ? '#22d3ee' : '#64748b';
    const subRight = `${zProcs.length} proc · ${formatMemMB(totalFrames)}`;
    ctx.fillText(subRight, n.x + n.w - 14, n.y + 48);

    // Observability Layer: draw live memory sparkline bar along Zone footer from real DVR samples
    if (this.layers.observability && this.telemetryHistory.length >= 2) {
      const pts = this.telemetryHistory.slice(-24).map(h => h.zoneMem?.[n.id] ?? totalFrames);
      const maxV = Math.max(1, ...pts);
      const sx0 = n.x + 14;
      const sx1 = n.x + n.w - 14;
      const syBase = n.y + n.h - 6;
      const sh = 10;
      ctx.save();
      ctx.strokeStyle = 'rgba(34, 211, 238, 0.65)';
      ctx.lineWidth = 1.2;
      ctx.beginPath();
      pts.forEach((v, idx) => {
        const x = sx0 + (idx / Math.max(1, pts.length - 1)) * (sx1 - sx0);
        const y = syBase - (v / maxV) * sh;
        if (idx === 0) ctx.moveTo(x, y); else ctx.lineTo(x, y);
      });
      ctx.stroke();
      ctx.restore();
    }

    // Users & Activity Layer: subtle principal badge on bottom-left of non-system Zone
    if (this.layers.activity && !n.isSystem) {
      const pTag = `${String(z.principal || 'user').toUpperCase()}${z.auth_level && z.auth_level !== 'none' ? ' · ' + String(z.auth_level).toUpperCase() : ''}`;
      ctx.save();
      ctx.textAlign = 'left';
      ctx.font = '600 8.5px ui-monospace, SFMono-Regular, Menlo, monospace';
      ctx.fillStyle = 'rgba(244, 114, 182, 0.85)';
      ctx.fillText(`USR ${pTag}`, n.x + 14, n.y + n.h - 10);
      ctx.restore();
    }

    // Overview altitude: clean summary instead of individual process chips
    if (alt === 'overview') {
      ctx.textAlign = 'left';
      ctx.fillStyle = '#cbd5e1';
      ctx.font = '600 11px -apple-system, BlinkMacSystemFont, "Segoe UI", sans-serif';
      const summary = n.isSystem
        ? 'Kernel Core & Device Drivers'
        : `${(z.principal || 'user').toUpperCase()} · ${z.allow_write === false ? 'Read-Only' : 'Read/Write'}`;
      ctx.fillText(summary, n.x + 14, n.y + n.h - 22);
      ctx.restore();
      return;
    }

    // Section labels for System Zone
    if (n.isSystem) {
      const svcRows = Math.max(1, Math.ceil((n.services || []).length / 3));
      if ((n.drivers || []).length > 0) {
        const drvLblY = n.y + 62 + svcRows * 28 + 10;
        ctx.textAlign = 'left';
        ctx.font = '600 9.5px ui-monospace, SFMono-Regular, Menlo, monospace';
        ctx.fillStyle = '#64748b';
        ctx.fillText('HARDWARE DRIVERS', n.x + 14, drvLblY);
      }
    }

    // Draw process chips inside this zone
    const myChips = this.procs.filter(p => p.zoneId === n.id);
    if (!n.isSystem && myChips.length === 0) {
      ctx.textAlign = 'center';
      ctx.fillStyle = '#475569';
      ctx.font = '500 10.5px ui-monospace, SFMono-Regular, Menlo, monospace';
      ctx.fillText(
        z._planned ? 'Planned Zone · Ready to Deploy' : 'No active processes',
        n.x + n.w / 2,
        n.y + n.h / 2 + 16
      );
    }

    for (const c of myChips) {
      const pSel = this.selected?.type === 'proc' && this.selected.id === c.id;
      const p = c.data;
      const dotColor = p.state === 'running' ? '#34d399'
        : p.state === 'suspended' ? '#38bdf8'
        : c.isDriver ? '#60a5fa' : '#94a3b8';

      roundRectPath(ctx, c.x, c.y, c.w, c.h, 5);
      ctx.fillStyle = pSel ? '#1e293b' : '#0b1220';
      ctx.fill();
      ctx.strokeStyle = pSel ? '#38bdf8' : 'rgba(148, 163, 184, 0.22)';
      ctx.lineWidth = pSel ? 1.4 : 0.9;
      ctx.stroke();

      // Status dot
      ctx.fillStyle = dotColor;
      ctx.beginPath();
      ctx.arc(c.x + 9, c.y + c.h / 2, 3, 0, Math.PI * 2);
      ctx.fill();

      // Process name
      ctx.textAlign = 'left';
      ctx.textBaseline = 'middle';
      ctx.fillStyle = '#e2e8f0';
      ctx.font = '500 10px ui-monospace, SFMono-Regular, Menlo, monospace';
      const pNet = this.layers.network ? parseNetSummary(p.net_summary) : [];
      const pFs = this.layers.filesystem ? parseFsSummary(p.fs_summary) : [];
      const pinTag = pNet.length
        ? (pNet[0].op === 'listen_tcp' ? `:${pNet[0].ports}` : 'NET')
        : (pFs.length && !this.layers.network ? `${pFs.length}FS` : '');
      ctx.fillText(truncate(p.name, (isMicro || pinTag) ? 10 : 15), c.x + 17, c.y + c.h / 2 + 0.5);

      // Network / FS Layer inline pin badge or Microscope memory readout
      if (pinTag) {
        ctx.textAlign = 'right';
        ctx.fillStyle = pNet.length ? (pNet[0].op === 'listen_tcp' ? '#34d399' : '#38bdf8') : '#a78bfa';
        ctx.font = '700 8.5px ui-monospace, SFMono-Regular, Menlo, monospace';
        ctx.fillText(pinTag, c.x + c.w - 5, c.y + c.h / 2 + 0.5);
      } else if (isMicro || this.lens === 'pressure') {
        ctx.textAlign = 'right';
        ctx.fillStyle = '#64748b';
        ctx.font = '500 8.5px ui-monospace, SFMono-Regular, Menlo, monospace';
        ctx.fillText(formatMemMB(p.frames), c.x + c.w - 6, c.y + c.h / 2 + 0.5);
      }
    }

    if (!n.isSystem && zProcs.length > 6) {
      ctx.textAlign = 'left';
      ctx.fillStyle = '#64748b';
      ctx.font = '500 9.5px ui-monospace, SFMono-Regular, Menlo, monospace';
      ctx.fillText(`+${zProcs.length - 6} more processes`, n.x + 14, n.y + n.h - 12);
    }

    ctx.restore();
  }

  _drawDrcPins(ctx) {
    for (const pin of this.drcPins) {
      const bg = pin.severity === 'error' ? '#ef4444'
        : pin.severity === 'warn' ? '#f59e0b' : '#38bdf8';
      ctx.save();
      ctx.beginPath();
      ctx.arc(pin.x, pin.y, pin.r, 0, Math.PI * 2);
      ctx.fillStyle = bg;
      ctx.fill();
      ctx.strokeStyle = '#0a0f18';
      ctx.lineWidth = 2;
      ctx.stroke();

      ctx.fillStyle = '#0a0f18';
      ctx.font = '800 10px -apple-system, BlinkMacSystemFont, "Segoe UI", sans-serif';
      ctx.textAlign = 'center';
      ctx.textBaseline = 'middle';
      ctx.fillText(pin.count > 1 ? String(pin.count) : (pin.severity === 'error' ? '!' : '▲'), pin.x, pin.y + 0.5);
      ctx.restore();
    }
  }
}
