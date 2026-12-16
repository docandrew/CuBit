// CuBit Bridge — Declarative .ccl Blueprint Round-Trip, Plan Diff & DRC Linter
// Pure ES module (zero dependencies). Treats the live CuBit topology and
// desired .ccl architecture as one unified declarative netlist.

export function slugifyZone(label) {
  const s = String(label || 'zone')
    .toLowerCase()
    .replace(/[^a-z0-9]+/g, '-')
    .replace(/^-+|-+$/g, '');
  return s || 'zone';
}

// Parse procmgr Authority_Snapshot.Net_Summary ("LISTEN tcp:8445, CONNECT tcp:443+dns, DNS")
export function parseNetSummary(summary) {
  const out = [];
  for (const raw of String(summary || '').split(',')) {
    const t = raw.trim();
    if (!t) continue;
    let m;
    if ((m = /^LISTEN\s+tcp:(\d+(?:-\d+)?)$/i.exec(t))) {
      out.push({ op: 'listen_tcp', ports: m[1], label: `LISTEN :${m[1]}` });
    } else if ((m = /^CONNECT\s+tcp:(\d+(?:-\d+)?)(\+dns)?$/i.exec(t))) {
      out.push({ op: 'connect_tcp', ports: m[1], dns: Boolean(m[2]), label: `OUT :${m[1]}` });
    } else if ((m = /^UDP:(\d+(?:-\d+)?)$/i.exec(t))) {
      out.push({ op: 'connect_udp', ports: m[1], label: `UDP :${m[1]}` });
    } else if (/^DNS$/i.test(t)) {
      out.push({ op: 'resolve', ports: '53', label: 'DNS' });
    }
  }
  return out;
}

// Parse procmgr Authority_Snapshot.FS_Summary ("RW @nvme:0/work, RO @system/Assets")
export function parseFsSummary(summary) {
  const out = [];
  for (const raw of String(summary || '').split(',')) {
    const t = raw.trim();
    if (!t) continue;
    const m = /^(RW|RO)\s+(@[^\s,]+)$/i.exec(t);
    if (m) {
      out.push({ mode: m[1].toUpperCase(), path: m[2].replace(/\/+$/, '') || m[2] });
    }
  }
  return out;
}

// Canonical SaaS 3-tier Blueprint stack (Edge Proxy + API Worker + Data Store)
export function buildSaasStackPreset(parentId = '0x0000000000000001') {
  return [
    normalizeZoneDecl({
      id: 'planned:edge-proxy',
      parent: parentId,
      label: 'Edge-Proxy',
      color: '#10b981',
      principal: 'user',
      network_mode: 'web',
      shielded: true,
      headless: true,
      allow_write: false,
      listen_first: 443,
      listen_last: 443,
      connect_ports: '8080',
      storage_root: '@data/certs',
      sub_path: 'certs',
      component: 'edge-proxy',
      workload: 'sleep.app',
      restart: 'always',
      is_planned: true,
    }),
    normalizeZoneDecl({
      id: 'planned:api-worker',
      parent: parentId,
      label: 'API-Worker',
      color: '#38bdf8',
      principal: 'user',
      network_mode: 'web',
      shielded: true,
      headless: true,
      allow_write: true,
      listen_first: 8080,
      listen_last: 8080,
      connect_ports: '5432, 443',
      storage_root: '@data/api',
      sub_path: 'api',
      component: 'api-worker',
      workload: 'sleep.app',
      restart: 'always',
      roles: { secrets: true },
      is_planned: true,
    }),
    normalizeZoneDecl({
      id: 'planned:data-store',
      parent: parentId,
      label: 'Data-Store',
      color: '#a78bfa',
      principal: 'user',
      network_mode: 'none',
      shielded: true,
      headless: true,
      allow_write: true,
      require_hw: true,
      listen_first: 5432,
      listen_last: 5432,
      storage_root: '@data/db',
      sub_path: 'db',
      component: 'data-store',
      workload: 'sleep.app',
      restart: 'always',
      is_planned: true,
    }),
  ];
}

export function hexToRgb(hex) {
  const m = String(hex || '').trim().match(/^#?([0-9a-fA-F]{6})$/);
  if (!m) return { r: 37, g: 99, b: 235 };
  const n = parseInt(m[1], 16);
  return { r: (n >> 16) & 255, g: (n >> 8) & 255, b: n & 255 };
}

export function rgbToHex(r, g, b) {
  const clamp = v => Math.max(0, Math.min(255, Number(v) | 0));
  return '#' + [clamp(r), clamp(g), clamp(b)]
    .map(v => v.toString(16).padStart(2, '0'))
    .join('');
}

export function isSystemZone(z) {
  if (!z) return false;
  return Boolean(
    z.is_system ||
    z.id === '0x0000000000000001' ||
    String(z.label || '').toLowerCase() === 'system'
  );
}

export function netModeOf(z) {
  if (!z) return 'none';
  if (z.network_mode) return z.network_mode;
  if (!z.allow_net) return 'none';
  return z.allow_lan ? 'full' : 'web';
}

export function principalEnumName(p) {
  switch (String(p || 'user').toLowerCase()) {
    case 'owner': return 'Zone_Principal.Machine_Owner';
    case 'admin': return 'Zone_Principal.Admin_User';
    case 'agent': return 'Zone_Principal.Autonomous_Agent';
    case 'guest': return 'Zone_Principal.Ephemeral_Guest';
    default:      return 'Zone_Principal.Standard_User';
  }
}

export function parsePrincipalEnum(tok) {
  const t = String(tok || '').toLowerCase();
  if (t.includes('owner')) return 'owner';
  if (t.includes('admin')) return 'admin';
  if (t.includes('agent')) return 'agent';
  if (t.includes('guest')) return 'guest';
  return 'user';
}

export function networkEnumName(mode) {
  if (mode === 'none') return 'Zone_Network.None';
  if (mode === 'web') return 'Zone_Network.Public_Web';
  return 'Zone_Network.Full';
}

export function rolesStringOf(z) {
  const r = z.roles || {};
  const list = [];
  if (r.desktop || z.allow_desktop) list.push('desktop');
  if (r.filesystem !== false) list.push('filesystem');
  if (r.netstack || z.allow_net) list.push('network-stack', 'tls');
  if (r.mixer) list.push('mixer');
  if (r.config !== false) list.push('config');
  if (r.secrets) list.push('secrets');
  if (r.printer) list.push('printer');
  if (r.debug || z.allow_debug) list.push('debug-session');
  return [...new Set(list)].join(' ');
}

export function normalizeZoneDecl(z, overrides = {}) {
  const merged = { ...z, ...overrides };
  const netMode = netModeOf(merged);
  return {
    id: merged.id,
    parent: merged.parent || '0x0000000000000001',
    label: merged.label || 'Zone',
    color: merged.color || '#2563eb',
    principal: merged.principal || 'user',
    auth_level: merged.auth_level || (merged.require_hw ? 'hwkey' : 'none'),
    network_mode: netMode,
    allow_net: netMode !== 'none',
    allow_lan: netMode === 'full',
    allow_desktop: merged.headless ? false : (merged.allow_desktop !== false),
    headless: Boolean(merged.headless || merged.allow_desktop === false),
    shielded: Boolean(merged.shielded),
    ephemeral: Boolean(merged.ephemeral),
    frozen: Boolean(merged.frozen),
    allow_write: merged.allow_write !== false,
    system_ro: merged.system_ro !== false,
    require_hw: Boolean(merged.require_hw),
    allow_debug: Boolean(merged.allow_debug),
    storage_root: merged.storage_root || `@system/zones/${slugifyZone(merged.label)}`,
    sub_path: merged.sub_path || '',
    fs_summary: merged.fs_summary || '',
    listen_first: Number(merged.listen_first || 0),
    listen_last: Number(merged.listen_last || merged.listen_first || 0),
    connect_ports: String(merged.connect_ports || ''),
    component: String(merged.component || ''),
    workload: String(merged.workload || '').trim(),
    restart: String(merged.restart || 'on-failure').trim().toLowerCase(),
    max_connections: Number(merged.max_connections || (netMode === 'none' ? 0 : netMode === 'web' ? 64 : 256)),
    roles: {
      desktop: !merged.headless && merged.allow_desktop !== false,
      filesystem: true,
      netstack: netMode !== 'none',
      mixer: Boolean(merged.roles?.mixer),
      config: true,
      secrets: Boolean(merged.roles?.secrets),
      printer: Boolean(merged.roles?.printer),
      debug: Boolean(merged.roles?.debug || merged.allow_debug),
    },
    is_planned: Boolean(merged.is_planned),
    processes: Number(merged.processes || 0),
    rank: Number(merged.rank ?? 1),
    depth: Number(merged.depth ?? 1),
    basis: merged.basis || '',
  };
}

// Compute the declarative convergence plan between Observed Live Zones and Design State.
export function computePlan(liveZones = [], designState = {}) {
  const plannedZones = designState.plannedZones || [];
  const freezeOverrides = designState.freezeOverrides || {};
  const revokedIds = new Set(designState.revokedIds || []);
  const policyEdits = designState.policyEdits || {};

  const liveById = new Map();
  for (const z of liveZones) liveById.set(z.id, z);

  const spawns = [];
  const freezes = [];
  const unfreezes = [];
  const revokes = [];
  const modified = [];
  const statusById = new Map();

  for (const z of liveZones) {
    if (isSystemZone(z)) {
      statusById.set(z.id, 'live');
      continue;
    }
    if (revokedIds.has(z.id)) {
      revokes.push(z);
      statusById.set(z.id, 'planned_revoke');
      continue;
    }
    const desiredFrozen = Object.prototype.hasOwnProperty.call(freezeOverrides, z.id)
      ? Boolean(freezeOverrides[z.id])
      : Boolean(z.frozen);
    if (desiredFrozen !== Boolean(z.frozen)) {
      if (desiredFrozen) freezes.push(z);
      else unfreezes.push(z);
      statusById.set(z.id, 'planned_freeze');
    } else if (policyEdits[z.id]) {
      modified.push({ live: z, desired: normalizeZoneDecl(z, policyEdits[z.id]) });
      statusById.set(z.id, 'planned_modify');
    } else {
      statusById.set(z.id, 'live');
    }
  }

  for (const pz of plannedZones) {
    spawns.push(pz);
    statusById.set(pz.id, 'planned_add');
  }

  const totalActions = spawns.length + freezes.length + unfreezes.length + revokes.length;
  const hasChanges = totalActions > 0 || modified.length > 0;

  const parts = [];
  if (spawns.length) parts.push(`+${spawns.length} spawn`);
  if (freezes.length) parts.push(`~${freezes.length} freeze`);
  if (unfreezes.length) parts.push(`~${unfreezes.length} resume`);
  if (modified.length) parts.push(`~${modified.length} spec`);
  if (revokes.length) parts.push(`-${revokes.length} revoke`);

  return {
    spawns,
    freezes,
    unfreezes,
    revokes,
    modified,
    statusById,
    totalActions,
    hasChanges,
    summary: parts.length ? parts.join(' · ') : 'In sync with observed CuBit state',
  };
}

// Merge live observed zones with Design overlays so the Blueprint & DRC see the full picture.
export function buildEffectiveZones(liveZones = [], designState = {}) {
  const freezeOverrides = designState.freezeOverrides || {};
  const revokedIds = new Set(designState.revokedIds || []);
  const policyEdits = designState.policyEdits || {};
  const plannedZones = designState.plannedZones || [];

  const result = [];
  for (const z of liveZones) {
    const edited = policyEdits[z.id] ? { ...z, ...policyEdits[z.id] } : { ...z };
    if (Object.prototype.hasOwnProperty.call(freezeOverrides, z.id)) {
      edited.frozen = Boolean(freezeOverrides[z.id]);
    }
    edited._revoked = revokedIds.has(z.id);
    edited._modified = Boolean(policyEdits[z.id]);
    edited._freezeDelta =
      Object.prototype.hasOwnProperty.call(freezeOverrides, z.id) &&
      Boolean(freezeOverrides[z.id]) !== Boolean(z.frozen);
    edited._live = true;
    result.push(edited);
  }
  for (const pz of plannedZones) {
    result.push({
      ...normalizeZoneDecl(pz, { is_planned: true }),
      _live: false,
      _planned: true,
    });
  }
  return result;
}

// Serialize one Zone to canonical CuBit system.ccl syntax.
export function serializeZoneCCL(z, index = 10) {
  const d = normalizeZoneDecl(z);
  const slug = slugifyZone(d.label);
  const { r, g, b } = hexToRgb(d.color);
  const key = `trust.zone.${String(index).padStart(2, '0')}-${slug}`;

  const storageAttrs = [`home => "${d.storage_root}"`];
  if (d.sub_path) storageAttrs.push(`sub_path => "${d.sub_path}"`);
  if (!d.allow_write) storageAttrs.push('write => false');
  if (!d.system_ro) storageAttrs.push('sys_ro => false');
  if (d.ephemeral) storageAttrs.push('ephemeral => true');

  const netAttrs = [`profile => ${networkEnumName(d.network_mode)}`];
  netAttrs.push(`lan => ${d.allow_lan ? 'true' : 'false'}`);
  if (d.listen_first > 0) {
    netAttrs.push(`listen_first => ${d.listen_first}`);
    netAttrs.push(`listen_last => ${d.listen_last || d.listen_first}`);
  }
  if (d.max_connections > 0) netAttrs.push(`max_conn => ${d.max_connections}`);

  const unlockAttrs = [];
  if (d.require_hw || d.auth_level === 'hwkey') unlockAttrs.push('auth => Zone_Auth.Hardware_Key');
  else if (d.auth_level === 'password') unlockAttrs.push('auth => Zone_Auth.Password');
  else if (d.auth_level === 'mfa') unlockAttrs.push('auth => Zone_Auth.Federated_MFA');

  const flags = [];
  if (d.shielded) flags.push('shielded => true');
  if (d.headless) flags.push('headless => true');
  if (d.frozen) flags.push('frozen => true');
  if (d.allow_debug) flags.push('debug => true');

  const tag = z._planned
    ? '  # [PLANNED +] New Zone — click Deploy to spawn via procmgr\n'
    : z._revoked
      ? '  # [PLANNED -] Marked for Revoke — click Deploy to revoke\n'
      : (z._modified || z._freezeDelta)
        ? '  # [PLANNED ~] Modified from live observed state\n'
        : '';

  const roles = rolesStringOf(d);
  const lines = [
    `${tag}  (setting "${key}"`,
    `    (Trust_Zone label => "${d.label}" principal => ${principalEnumName(d.principal)}`,
    `      color => (Zone_RGB red => ${r} green => ${g} blue => ${b})`,
    `      storage => (Zone_Storage ${storageAttrs.join(' ')})`,
    `      network => (Zone_Net ${netAttrs.join(' ')})`,
  ];
  if (unlockAttrs.length) {
    lines.push(`      unlock => (Zone_Unlock ${unlockAttrs.join(' ')})`);
  }
  if (flags.length) {
    lines.push(`      ${flags.join(' ')}`);
  }
  if (d.workload) {
    lines.push(`      workload => "${d.workload}" restart => "${d.restart}"`);
  }
  lines.push(`      roles => "${roles}"))`);
  return lines.join('\n');
}

// Serialize full Blueprint to a clean Git-committable CuBit .ccl file.
export function serializeBlueprintCCL(topology, designState = {}) {
  const effective = buildEffectiveZones(topology?.zones || [], designState);
  const userZones = effective.filter(z => !isSystemZone(z));
  const peer = topology?.peer?.name || 'Bridge';
  const plan = computePlan(topology?.zones || [], designState);

  const header = [
    '# CuBit Declarative Architecture Blueprint (.ccl)',
    `# Live Host: CuBit (uptime ${Math.floor((topology?.uptime_ms || 0) / 1000)}s) · Peer: ${peer}`,
    `# Convergence Plan: ${plan.summary}`,
    '# Save to Git or edit directly — changes round-trip live with the Blueprint CAD.',
    '(system-config v1',
    '  (setting "trust.policy" (Trust_Policy admin_min_auth => Policy_Auth.Password))',
  ];

  let idx = 10;
  const blocks = userZones.map(z => {
    const out = serializeZoneCCL(z, idx);
    idx += 10;
    return out;
  });

  return [...header, '', ...blocks, ')'].join('\n') + '\n';
}

// Lightweight declarative S-expression parser for (Trust_Zone ...) blocks in .ccl
export function parseBlueprintCCL(text, liveZones = []) {
  const errors = [];
  const parsed = [];
  const src = String(text || '');

  // Strip # line comments while preserving strings
  let clean = '';
  let inStr = false;
  for (let i = 0; i < src.length; i++) {
    const ch = src[i];
    if (ch === '"' && src[i - 1] !== '\\') {
      inStr = !inStr;
      clean += ch;
    } else if (!inStr && ch === '#') {
      while (i < src.length && src[i] !== '\n') i++;
      clean += '\n';
    } else {
      clean += ch;
    }
  }

  // Balanced paren check
  let depth = 0;
  inStr = false;
  for (let i = 0; i < clean.length; i++) {
    const ch = clean[i];
    if (ch === '"' && clean[i - 1] !== '\\') inStr = !inStr;
    else if (!inStr && ch === '(') depth++;
    else if (!inStr && ch === ')') {
      depth--;
      if (depth < 0) {
        errors.push('Unexpected closing parenthesis ")" in .ccl source.');
        return { ok: false, zones: [], errors };
      }
    }
  }
  if (inStr) {
    errors.push('Unterminated string literal in .ccl source.');
    return { ok: false, zones: [], errors };
  }
  if (depth !== 0) {
    errors.push(`Unbalanced parentheses in .ccl source (${depth} unclosed "(").`);
    return { ok: false, zones: [], errors };
  }

  // Find each (Trust_Zone ...) block
  const tzRegex = /\(\s*Trust_Zone\b/g;
  let m;
  let seq = 1;
  while ((m = tzRegex.exec(clean)) !== null) {
    const start = m.index;
    let d = 0;
    let s = false;
    let end = start;
    for (let i = start; i < clean.length; i++) {
      const c = clean[i];
      if (c === '"' && clean[i - 1] !== '\\') s = !s;
      else if (!s && c === '(') d++;
      else if (!s && c === ')') {
        d--;
        if (d === 0) { end = i + 1; break; }
      }
    }
    const block = clean.slice(start, end);
    const getStr = key => {
      const r = new RegExp(`\\b${key}\\s*=>\\s*"([^"]*)"`);
      const mm = block.match(r);
      return mm ? mm[1] : null;
    };
    const getBool = (key, def) => {
      const r = new RegExp(`\\b${key}\\s*=>\\s*(true|false)\\b`);
      const mm = block.match(r);
      return mm ? mm[1] === 'true' : def;
    };
    const getNum = (key, def = 0) => {
      const r = new RegExp(`\\b${key}\\s*=>\\s*(\\d+)\\b`);
      const mm = block.match(r);
      return mm ? parseInt(mm[1], 10) : def;
    };
    const getSym = key => {
      const r = new RegExp(`\\b${key}\\s*=>\\s*([A-Za-z0-9_.-]+)`);
      const mm = block.match(r);
      return mm ? mm[1] : null;
    };

    const label = getStr('label');
    if (!label) {
      errors.push(`Trust_Zone block #${seq} is missing required \`label => "..."\`.`);
      seq++;
      continue;
    }

    const r = getNum('red', 37);
    const g = getNum('green', 99);
    const b = getNum('blue', 235);
    const profileSym = getSym('profile') || 'Zone_Network.Full';
    let netMode = 'full';
    if (profileSym.includes('None')) netMode = 'none';
    else if (profileSym.includes('Public_Web')) netMode = 'web';
    const lan = getBool('lan', netMode === 'full');
    if (netMode === 'full' && !lan) netMode = 'web';

    const authSym = getSym('auth') || '';
    const requireHw = authSym.includes('Hardware_Key');
    const rolesText = getStr('roles') || '';
    const hasRole = tok => {
      const toks = rolesText.split(/\s+/);
      return toks.includes(tok) || toks.includes('*');
    };

    const existing = liveZones.find(
      z => !isSystemZone(z) && String(z.label || '').toLowerCase() === label.toLowerCase()
    );

    parsed.push(normalizeZoneDecl({
      id: existing ? existing.id : `planned:${slugifyZone(label)}`,
      parent: existing ? existing.parent : (liveZones.find(z => !isSystemZone(z))?.id || '0x0000000000000001'),
      label,
      color: rgbToHex(r, g, b),
      principal: parsePrincipalEnum(getSym('principal')),
      network_mode: netMode,
      allow_net: netMode !== 'none',
      allow_lan: netMode === 'full' && lan,
      shielded: getBool('shielded', false),
      headless: getBool('headless', false),
      frozen: getBool('frozen', false),
      allow_write: getBool('write', true),
      system_ro: getBool('sys_ro', true),
      ephemeral: getBool('ephemeral', false),
      require_hw: requireHw,
      allow_debug: getBool('debug', false),
      storage_root: getStr('home') || `@system/zones/${slugifyZone(label)}`,
      sub_path: getStr('sub_path') || '',
      workload: getStr('workload') || '',
      restart: getStr('restart') || 'on-failure',
      listen_first: getNum('listen_first', 0),
      listen_last: getNum('listen_last', getNum('listen_first', 0)),
      max_connections: getNum('max_conn', netMode === 'none' ? 0 : 64),
      roles: {
        desktop: !getBool('headless', false),
        filesystem: true,
        netstack: netMode !== 'none',
        mixer: hasRole('mixer'),
        config: true,
        secrets: hasRole('secrets'),
        printer: hasRole('printer'),
        debug: hasRole('debug-session') || getBool('debug', false),
      },
      is_planned: !existing,
    }));
    seq++;
  }

  // Detect duplicate labels
  const seen = new Set();
  for (const z of parsed) {
    const k = z.label.toLowerCase();
    if (seen.has(k)) errors.push(`Duplicate Trust_Zone label "${z.label}".`);
    seen.add(k);
  }

  return { ok: errors.length === 0, zones: parsed, errors };
}

// Infrastructure Design Rule Check (DRC) — KiCad-style architectural linter!
export function runDRC(topology, designState = {}, plan = null, parseErrors = []) {
  const effective = buildEffectiveZones(topology?.zones || [], designState);
  const actualPlan = plan || computePlan(topology?.zones || [], designState);
  const findings = [];
  const byZone = new Map();
  const byWire = new Map();

  const push = (f) => {
    findings.push(f);
    if (f.targetType === 'zone' && f.targetId) {
      if (!byZone.has(f.targetId)) byZone.set(f.targetId, []);
      byZone.get(f.targetId).push(f);
    }
    if (f.wireId) {
      if (!byWire.has(f.wireId)) byWire.set(f.wireId, []);
      byWire.get(f.wireId).push(f);
    }
  };

  // Syntax / declaration errors from .ccl editor
  parseErrors.forEach((err, i) => {
    push({
      id: `drc-009-${i}`,
      rule: 'DRC-009',
      severity: 'error',
      targetType: 'system',
      targetId: 'system',
      title: 'Invalid .ccl Declaration',
      detail: err,
    });
  });

  // Duplicate live/planned label detection
  const labelCounts = new Map();
  for (const z of effective) {
    if (z._revoked) continue;
    const k = String(z.label || '').toLowerCase();
    labelCounts.set(k, (labelCounts.get(k) || 0) + 1);
  }

  for (const z of effective) {
    if (isSystemZone(z) || z._revoked) continue;
    const id = z.id;
    const label = z.label || id;
    const principal = String(z.principal || 'user').toLowerCase();
    const isAgent = principal === 'agent' || label.toLowerCase().includes('agent');
    const isUntrusted = isAgent || principal === 'guest' || label.toLowerCase().includes('sandbox');
    const netMode = netModeOf(z);
    const hasWan = netMode !== 'none';
    const hasLan = netMode === 'full';
    const hasWrite = z.allow_write !== false;
    const hasSecrets = Boolean(z.roles?.secrets);
    const hasDebug = Boolean(z.allow_debug || z.roles?.debug);
    const hasListen = Number(z.listen_first || 0) > 0;

    if ((labelCounts.get(label.toLowerCase()) || 0) > 1) {
      push({
        id: `drc-009-dup-${id}`,
        rule: 'DRC-009',
        severity: 'error',
        targetType: 'zone',
        targetId: id,
        title: `Duplicate Zone name "${label}"`,
        detail: 'Two active or planned Trust Zones share the same label; rename one before deploying.',
      });
    }

    // DRC-001: Exfiltration path on Autonomous Agent / untrusted zone
    if (isAgent && hasWrite && hasWan) {
      push({
        id: `drc-001-${id}`,
        rule: 'DRC-001',
        severity: 'error',
        targetType: 'zone',
        targetId: id,
        wireId: `${id}->wan`,
        title: `Exfiltration Path on "${label}"`,
        detail: 'Autonomous Agent zone combines writable storage with outbound WAN egress. Isolate network egress or make storage read-only.',
        fixLabel: z._planned ? 'Set Network Offline' : 'Freeze Zone',
        fixAction: z._planned
          ? { type: 'patch_planned', id, patch: { network_mode: 'none', allow_net: false, allow_lan: false } }
          : { type: 'freeze_zone', id },
      });
    }

    // DRC-002: Inbound listener without shielding/headless isolation (skip Owner's default Home seat)
    if (hasListen && !z.shielded && !z.headless && principal !== 'owner') {
      push({
        id: `drc-002-${id}`,
        rule: 'DRC-002',
        severity: 'error',
        targetType: 'zone',
        targetId: id,
        wireId: `${id}->wan`,
        title: `Unshielded Inbound Listener on "${label}"`,
        detail: `Exposes inbound port :${z.listen_first}${z.listen_last > z.listen_first ? '-' + z.listen_last : ''} on a desktop-capable unshielded zone. Prefer a headless + shielded service zone.`,
        fixLabel: z._planned ? 'Make Headless + Shielded' : null,
        fixAction: z._planned
          ? { type: 'patch_planned', id, patch: { headless: true, shielded: true, allow_desktop: false } }
          : null,
      });
    }

    // DRC-003: Secrets Vault crossing into unshielded or agent zone
    if (hasSecrets && (isAgent || !z.shielded)) {
      push({
        id: `drc-003-${id}`,
        rule: 'DRC-003',
        severity: 'warn',
        targetType: 'zone',
        targetId: id,
        wireId: `${id}->secrets`,
        title: isAgent
          ? `Secrets Vault exposed to Agent "${label}"`
          : `Secrets Vault wire enters unshielded "${label}"`,
        detail: isAgent
          ? 'Agent zones should not hold direct secrets.svc capability unless explicitly scoped.'
          : 'Secrets Vault capability crosses into a non-shielded desktop zone (screen capture could observe unlocked secrets).',
        fixLabel: z._planned ? 'Enable Shielding' : null,
        fixAction: z._planned
          ? { type: 'patch_planned', id, patch: { shielded: true } }
          : null,
      });
    }

    // DRC-004: Debug capability + WAN egress without hardware key
    if (hasDebug && hasWan && !z.require_hw) {
      push({
        id: `drc-004-${id}`,
        rule: 'DRC-004',
        severity: 'warn',
        targetType: 'zone',
        targetId: id,
        wireId: `${id}->wan`,
        title: `Debug + WAN Egress on "${label}"`,
        detail: 'Zone holds debug privileges alongside unrestricted outbound network access without a Hardware Key floor.',
      });
    }

    // DRC-005: Lateral LAN access on non-owner / untrusted zone
    if (hasLan && isUntrusted) {
      push({
        id: `drc-005-${id}`,
        rule: 'DRC-005',
        severity: 'warn',
        targetType: 'zone',
        targetId: id,
        wireId: `${id}->lan`,
        title: `LAN Lateral Surface on "${label}"`,
        detail: 'Untrusted / Agent / Sandbox zone has Local Network (LAN) reachability. Restrict to Public Web or Offline.',
        fixLabel: z._planned ? 'Restrict to Public Web' : null,
        fixAction: z._planned
          ? { type: 'patch_planned', id, patch: { network_mode: 'web', allow_net: true, allow_lan: false } }
          : null,
      });
    }

    // DRC-006: Frozen zone still holding live processes
    if (z.frozen && Number(z.processes || 0) > 0 && z._live) {
      push({
        id: `drc-006-${id}`,
        rule: 'DRC-006',
        severity: 'warn',
        targetType: 'zone',
        targetId: id,
        title: `Frozen Zone "${label}" holds ${z.processes} proc(s)`,
        detail: 'Execution is paused inside this zone. Resume it or revoke the zone if work is complete.',
        fixLabel: 'Resume Zone',
        fixAction: { type: 'unfreeze_zone', id },
      });
    }

    // DRC-007: Dormant live non-default zone
    if (z._live && !z._planned && !z.frozen && Number(z.processes || 0) === 0 && label.toLowerCase() !== 'home') {
      push({
        id: `drc-007-${id}`,
        rule: 'DRC-007',
        severity: 'info',
        targetType: 'zone',
        targetId: id,
        title: `Dormant Zone "${label}" (0 processes)`,
        detail: 'Zone is allocated in procmgr with zero running processes.',
      });
    }

    // DRC-011: Wildcard inbound listen port ceiling (1..65535) on non-owner zone
    if (Number(z.listen_first || 0) === 1 && Number(z.listen_last || 0) >= 65535 && principal !== 'owner') {
      push({
        id: `drc-011-${id}`,
        rule: 'DRC-011',
        severity: 'warn',
        targetType: 'zone',
        targetId: id,
        wireId: `${id}->wan`,
        title: `Wildcard Port Range (:1-65535) on "${label}"`,
        detail: 'Pin listen_first/listen_last to exact application ports (e.g. :443 or :8080) instead of opening all TCP ports.',
      });
    }
  }

  // DRC-012: Shared writable storage root mounted across multiple non-system zones
  const rwMounts = new Map();
  for (const z of effective) {
    if (isSystemZone(z) || z._revoked || z.allow_write === false) continue;
    const root = String(z.storage_root || '').trim().toLowerCase();
    if (!root || root.startsWith('(')) continue;
    if (!rwMounts.has(root)) rwMounts.set(root, []);
    rwMounts.get(root).push(z);
  }
  for (const [root, zList] of rwMounts.entries()) {
    if (zList.length > 1) {
      push({
        id: `drc-012-${slugifyZone(root)}`,
        rule: 'DRC-012',
        severity: 'error',
        targetType: 'zone',
        targetId: zList[0].id,
        title: `Shared RW Storage Conflict on "${root}"`,
        detail: `Zones ${zList.map(z => `"${z.label}"`).join(', ')} all mount "${root}" Read/Write. Isolate each Zone to its own sub_path or grant RO.`,
      });
    }
  }

  // DRC-010: Live process holding broad root RW filesystem scope alongside network access
  for (const p of (topology?.processes || [])) {
    const fsList = parseFsSummary(p.fs_summary);
    const netList = parseNetSummary(p.net_summary);
    const broadRW = fsList.find(s => s.mode === 'RW' && (s.path === '@nvme:0' || s.path === '@system'));
    if (broadRW && netList.length > 0) {
      push({
        id: `drc-010-${p.pid}`,
        rule: 'DRC-010',
        severity: 'warn',
        targetType: 'zone',
        targetId: p.domain || '0x0000000000000001',
        title: `Broad RW Volume (${broadRW.path}) + Network on "${p.name}"`,
        detail: `Process "${p.name}" combines root-level RW storage (${broadRW.path}) with active network scope (${p.net_summary}). Narrow to a workspace subpath in production.`,
      });
    }
  }

  // DRC-008: Unapplied Blueprint drift
  if (actualPlan.hasChanges) {
    push({
      id: 'drc-008-drift',
      rule: 'DRC-008',
      severity: 'info',
      targetType: 'system',
      targetId: 'system',
      title: `Pending Declarative Plan (${actualPlan.summary})`,
      detail: 'Desired .ccl Blueprint differs from observed CuBit kernel state. Switch to Plan view to review and deploy.',
      fixLabel: 'Open Plan View',
      fixAction: { type: 'set_mode', mode: 'plan' },
    });
  }

  const order = { error: 0, warn: 1, info: 2 };
  findings.sort((a, b) => order[a.severity] - order[b.severity]);

  return {
    findings,
    errorCount: findings.filter(f => f.severity === 'error').length,
    warnCount: findings.filter(f => f.severity === 'warn').length,
    infoCount: findings.filter(f => f.severity === 'info').length,
    byZone,
    byWire,
  };
}
