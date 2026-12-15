import { runs } from '/highlight.js';
import { humanize, UNITS } from '/units.js';

// Known CuBit typed CCL record schemas (matching userspace/ccl/src/ccl-interfaces-*.ads)
const SCHEMAS = {
  Process: [
    { name: 'pid', numeric: true },
    { name: 'name' },
    { name: 'identity' },
    { name: 'state', kind: 'enum' },
    { name: 'memory', numeric: true, unit: UNITS.Bytes },
    { name: 'launcher', numeric: true },
    { name: 'age', numeric: true, unit: UNITS.Milliseconds },
  ],
  Trust_Zone: [
    { name: 'name' },
    { name: 'processes', numeric: true },
    { name: 'shielded', kind: 'bool', tone: 'shielded' },
    { name: 'frozen', kind: 'bool', tone: 'frozen' },
    { name: 'network', kind: 'bool' },
    { name: 'lan', kind: 'bool' },
    { name: 'depth', numeric: true },
  ],
  Effective_Authority: [
    { name: 'pid', numeric: true },
    { name: 'zone' },
    { name: 'who' },
    { name: 'where' },
    { name: 'when_active' },
    { name: 'what_network' },
    { name: 'what_fs' },
    { name: 'what_brokers' },
    { name: 'why' },
    { name: 'shielded', kind: 'bool', tone: 'shielded' },
    { name: 'frozen', kind: 'bool', tone: 'frozen' },
  ],
  Metric_Series: [
    { name: 'id', numeric: true },
    { name: 'name' },
    { name: 'source' },
    { name: 'program' },
    { name: 'instance' },
    { name: 'kind', kind: 'enum' },
    { name: 'unit', kind: 'enum' },
    { name: 'published', numeric: true },
    { name: 'retained', numeric: true },
    { name: 'shed', numeric: true },
    { name: 'evicted', numeric: true },
    { name: 'first', numeric: true },
    { name: 'last', numeric: true },
    { name: 'last_value', numeric: true },
  ],
  File_Metadata: [
    { name: 'name' },
    { name: 'kind', kind: 'enum' },
    { name: 'size', numeric: true, unit: UNITS.Bytes },
    { name: 'modified', numeric: true, unit: UNITS.Timestamp },
    { name: 'mode', numeric: true, unit: UNITS.UNIX_File_Permissions },
    { name: 'links', numeric: true },
  ],
  Place: [
    { name: 'root' },
    { name: 'path' },
  ],
  LogEntry: [
    { name: 'time', numeric: true, unit: UNITS.Milliseconds },
    { name: 'severity', kind: 'severity' },
    { name: 'source', numeric: true },
    { name: 'message' },
  ],
  Metric_Stats: [
    { name: 'series', numeric: true },
    { name: 'count', numeric: true },
    { name: 'sum', numeric: true },
    { name: 'min', numeric: true },
    { name: 'max', numeric: true },
    { name: 'last', numeric: true },
    { name: 'p50', numeric: true },
    { name: 'p90', numeric: true },
    { name: 'p99', numeric: true },
    { name: 'p999', numeric: true },
    { name: 'rate_milli', numeric: true },
    { name: 'missing', numeric: true },
  ],
};

const SEV_SHORT = { Trace: 'TRC', Debug: 'DBG', Information: 'INF', Warning: 'WRN', Error: 'ERR', Critical: 'CRT' };

function escapeHtml(text) {
  return String(text ?? '')
    .replaceAll('&', '&amp;')
    .replaceAll('<', '&lt;')
    .replaceAll('>', '&gt;')
    .replaceAll('"', '&quot;');
}

export function highlightCCL(source) {
  return runs(source)
    .map(r => `<span class="tok-${r.cls}">${escapeHtml(r.text)}</span>`)
    .join('');
}

function unquote(tok) {
  if (typeof tok === 'string' && tok.length >= 2 && tok[0] === '"' && tok[tok.length - 1] === '"') {
    return tok.slice(1, -1).replace(/\\(.)/g, (_, c) => (c === 'n' ? '\n' : c === 't' ? '\t' : c === 'r' ? '\r' : c));
  }
  return tok;
}

// Tokenize a balanced CCL expression body into top-level atoms / (...) / [...]
function tokenizeTopLevel(body) {
  const out = [];
  let i = 0;
  const n = body.length;
  while (i < n) {
    while (i < n && /[\s,]/.test(body[i])) i++;
    if (i >= n) break;
    const start = i;
    const ch = body[i];
    if (ch === '"') {
      i++;
      while (i < n) {
        if (body[i] === '\\' && i + 1 < n) { i += 2; continue; }
        if (body[i] === '"') { i++; break; }
        i++;
      }
      out.push(body.slice(start, i));
    } else if (ch === '(' || ch === '[') {
      const close = ch === '(' ? ')' : ']';
      let depth = 1;
      i++;
      let inStr = false;
      while (i < n && depth > 0) {
        const c = body[i];
        if (inStr) {
          if (c === '\\' && i + 1 < n) { i += 2; continue; }
          if (c === '"') inStr = false;
        } else {
          if (c === '"') inStr = true;
          else if (c === ch) depth++;
          else if (c === close) depth--;
        }
        i++;
      }
      out.push(body.slice(start, i));
    } else {
      while (i < n && !/[\s,()\[\]]/.test(body[i])) i++;
      out.push(body.slice(start, i));
    }
  }
  return out;
}

function parseRecordExpr(expr) {
  const s = (expr || '').trim();
  if (!s.startsWith('(') || !s.endsWith(')')) return null;
  const toks = tokenizeTopLevel(s.slice(1, -1));
  if (toks.length === 0) return null;
  const head = toks[0];
  if (!/^[A-Z][A-Za-z0-9_.]*$/.test(head)) return null;

  // Handle variant wrapper like (LogItem.Logged (LogEntry ...))
  if (head.includes('.') && toks.length === 2 && toks[1].startsWith('(')) {
    const inner = parseRecordExpr(toks[1]);
    if (inner) return { variant: head, ...inner };
  }

  const args = toks.slice(1);
  // Check for named fields: field => value
  const named = [];
  let isNamed = args.length >= 3 && args[1] === '=>';
  if (isNamed) {
    for (let k = 0; k + 2 < args.length; k += 3) {
      if (args[k + 1] !== '=>') { isNamed = false; break; }
      named.push({ name: args[k], raw: args[k + 2] });
    }
  }
  if (isNamed && named.length > 0) {
    return { type: head, fields: named };
  }
  const schema = SCHEMAS[head];
  const fields = args.map((raw, idx) => ({
    name: schema && schema[idx] ? schema[idx].name : `f${idx + 1}`,
    meta: schema && schema[idx] ? schema[idx] : {},
    raw,
  }));
  return { type: head, fields };
}

function parseTypedResult(text) {
  const trimmed = (text || '').trim();
  const m = /^([A-Za-z_][A-Za-z0-9_<>, ]*):\s+([\s\S]*)$/.exec(trimmed);
  if (!m) return { kind: 'text', type: null, raw: trimmed };

  const typeName = m[1].trim();
  const valueText = m[2].trim();

  // List<T>: [...]
  const listMatch = /^List<(.+)>$/.exec(typeName);
  if (listMatch) {
    const elemType = listMatch[1].trim();
    if (!valueText.startsWith('[') || !valueText.endsWith(']')) {
      return { kind: 'text', type: typeName, raw: valueText };
    }
    const items = tokenizeTopLevel(valueText.slice(1, -1));
    if (items.length === 0) {
      return { kind: 'empty-list', type: typeName, elemType, raw: valueText };
    }
    // Special rich handling for List<LogItem>
    if (elemType === 'LogItem') {
      const parsed = items.map(parseRecordExpr).filter(Boolean);
      if (parsed.length > 0) return { kind: 'log-list', type: typeName, elemType, rows: parsed, raw: valueText };
    }
    // List of records -> sortable typed Data Grid!
    if (items[0].startsWith('(')) {
      const rows = items.map(parseRecordExpr).filter(Boolean);
      if (rows.length > 0) {
        return { kind: 'grid', type: typeName, elemType, rows, raw: valueText };
      }
    }
    return { kind: 'scalar-list', type: typeName, elemType, items, raw: valueText };
  }

  // Single record -> Typed Object Card!
  if (valueText.startsWith('(') && valueText.endsWith(')')) {
    const rec = parseRecordExpr(valueText);
    if (rec && rec.fields && rec.fields.length > 0) {
      return { kind: 'card', type: typeName, record: rec, raw: valueText };
    }
  }

  // Scalar (Integer, Boolean, String, Enum)
  return { kind: 'scalar', type: typeName, raw: valueText };
}

function formatCellHTML(raw, meta = {}) {
  const val = unquote(raw);
  if (meta.kind === 'bool' || raw === 'true' || raw === 'false') {
    const on = raw === 'true';
    const tone = on ? (meta.tone || 'true') : 'false';
    return `<span class="ccl-bool ccl-bool-${tone}">${on ? '✓ true' : '✕ false'}</span>`;
  }
  if (meta.kind === 'severity' || /^Severity\.\w+$/.test(raw)) {
    const sev = raw.replace(/^Severity\./, '');
    const cls = `sev-${sev.toLowerCase()}`;
    return `<span class="log-sev ${cls}">${escapeHtml(SEV_SHORT[sev] || sev)}</span>`;
  }
  if (meta.kind === 'enum' || /^[A-Z][A-Za-z0-9_]*\.[A-Z][A-Za-z0-9_]*$/.test(raw)) {
    const shortVal = raw.includes('.') ? raw.split('.').pop() : raw;
    if (raw.startsWith('File_Kind.')) {
      const icon = shortVal === 'Directory' ? '📁 ' : shortVal === 'Link' ? '🔗 ' : '📄 ';
      return `<span class="ccl-enum">${icon}${escapeHtml(shortVal)}</span>`;
    }
    const runCls = shortVal === 'Running' ? 'enum-green' : shortVal === 'Ready' ? 'enum-cyan' : '';
    return `<span class="ccl-enum ${runCls}">${escapeHtml(shortVal)}</span>`;
  }
  if (meta.unit && /^\d+$/.test(raw)) {
    return `<span class="ccl-num" title="${escapeHtml(raw)}">${escapeHtml(humanize(meta.unit, raw))}</span>`;
  }
  if (/^-?\d+$/.test(raw)) {
    return `<span class="ccl-num">${escapeHtml(Number(raw).toLocaleString('en-US'))}</span>`;
  }
  return `<span class="ccl-str">${escapeHtml(val)}</span>`;
}

function numericValue(raw) {
  return /^-?\d+$/.test(raw) ? Number(raw) : null;
}

export class CCLCommandDeck {
  constructor(evalFn, reevalCellFn) {
    this.evalFn = evalFn;
    this.reevalCellFn = reevalCellFn;
    this.input = document.getElementById('ccl-input');
    this.layer = document.getElementById('ccl-highlight-layer');
    this.historyEl = document.getElementById('ccl-history') || document.getElementById('deck-history');
    this.timingEl = document.getElementById('deck-timing');
    this.deckEl = document.getElementById('ccl-deck');
    this.cmdHistory = [];
    this.histIdx = -1;
    // Addressable reactive cell graph (mirrors ccl_console_view.adb: event-driven
    // watch cells + DAG propagation with value-equality early cut-off, plus
    // optional explicit :watch [seconds] timers — never blind universal polling).
    this.cells = new Map();
    this.cellOrder = [];
    this.propagating = false;
    this.watchTimers = new Map();

    if (this.input) {
      this.input.addEventListener('input', () => this.syncHighlight());
      this.input.addEventListener('keydown', e => this._onKeyDown(e));
    }
    const form = document.getElementById('ccl-form');
    if (form) {
      form.addEventListener('submit', e => { e.preventDefault(); this.submit(); });
    }
    const runBtn = document.getElementById('btn-ccl-run');
    if (runBtn) runBtn.addEventListener('click', () => this.submit());

    const clearBtn = document.getElementById('btn-ccl-clear');
    if (clearBtn) {
      clearBtn.addEventListener('click', () => {
        this.stopAllLive();
        this.cells.clear();
        this.cellOrder = [];
        if (this.historyEl) this.historyEl.innerHTML = '';
        if (this.timingEl) this.timingEl.textContent = 'Cleared';
      });
    }

    const expandBtn = document.getElementById('btn-ccl-expand');
    if (expandBtn && this.deckEl) {
      expandBtn.addEventListener('click', () => {
        const tall = this.deckEl.classList.toggle('expanded');
        this.deckEl.style.height = '';
        expandBtn.textContent = tall ? 'Compact' : 'Expand';
      });
    }

    this._initResizeHandle();

    for (const chip of document.querySelectorAll('.quick-chips .chip')) {
      chip.addEventListener('click', () => {
        this.runExpression(chip.dataset.ccl);
      });
    }
  }

  _initResizeHandle() {
    const handle = document.getElementById('ccl-resize-handle');
    if (!handle) return;
    let dragging = false;
    let startY = 0;
    let startH = 0;
    handle.addEventListener('pointerdown', e => {
      e.preventDefault();
      dragging = true;
      startY = e.clientY;
      startH = this.deckEl.getBoundingClientRect().height;
      this.deckEl.classList.remove('expanded');
      try { handle.setPointerCapture(e.pointerId); } catch {}
    });
    window.addEventListener('pointermove', e => {
      if (!dragging) return;
      const maxH = Math.max(240, window.innerHeight * 0.72);
      const nextH = Math.max(120, Math.min(maxH, startH + (startY - e.clientY)));
      this.deckEl.style.height = `${Math.round(nextH)}px`;
    });
    window.addEventListener('pointerup', () => { dragging = false; });
  }

  syncHighlight() {
    if (this.layer && this.input) {
      this.layer.innerHTML = highlightCCL(this.input.value);
    }
  }

  setInput(text) {
    this.input.value = text;
    this.syncHighlight();
    this.input.focus();
  }

  insertInput(text) {
    const cur = this.input.value;
    const pos = this.input.selectionStart ?? cur.length;
    const sep = pos > 0 && cur[pos - 1] !== ' ' && cur[pos - 1] !== '(' ? ' ' : '';
    this.input.value = cur.slice(0, pos) + sep + text + cur.slice(pos);
    this.syncHighlight();
    this.input.focus();
  }

  _onKeyDown(e) {
    if (e.key === 'Enter') {
      e.preventDefault();
      this.submit();
    } else if (e.key === 'ArrowUp') {
      if (this.cmdHistory.length === 0) return;
      e.preventDefault();
      this.histIdx = Math.min(this.cmdHistory.length - 1, this.histIdx + 1);
      this.input.value = this.cmdHistory[this.cmdHistory.length - 1 - this.histIdx];
      this.syncHighlight();
    } else if (e.key === 'ArrowDown') {
      if (this.histIdx <= 0) {
        this.histIdx = -1;
        this.input.value = '';
      } else {
        this.histIdx--;
        this.input.value = this.cmdHistory[this.cmdHistory.length - 1 - this.histIdx];
      }
      this.syncHighlight();
    }
  }

  submit() {
    const expr = this.input.value.trim();
    if (!expr) return;
    this.input.value = '';
    this.syncHighlight();
    this.runExpression(expr);
  }

  stopAllLive() {
    for (const tid of this.watchTimers.values()) clearInterval(tid);
    this.watchTimers.clear();
    for (const cell of this.cells.values()) {
      cell.live = false;
      cell.explicitIntervalSec = 0;
      cell.updateLivePill?.();
    }
  }

  // Called by Bridge when a real OS event occurs ('processes' on Zone/process
  // delta, 'fs' on workspace file mutation) — zero idle polling!
  async notifyEvent(watchKind) {
    if (document.hidden || this.propagating) return;
    const roots = this.cellOrder
      .map(id => this.cells.get(id))
      .filter(c => c && c.live && c.el.isConnected && c.watch === watchKind);
    if (roots.length === 0) return;
    await this._propagateFrom(roots);
  }

  async _propagateFrom(roots) {
    if (this.propagating) return;
    this.propagating = true;
    try {
      const changedIds = new Set();
      // Pass 1: re-evaluate triggered root cells in place via CCL.Sessions
      for (const root of roots) {
        if (!root.live || !root.el.isConnected) continue;
        const changed = await this._reevalOne(root);
        if (changed && root.cellId > 0) changedIds.add(root.cellId);
      }
      // Pass 2: Kahn-style topological DAG propagation with value-equality cut-off
      if (changedIds.size > 0) {
        for (const id of this.cellOrder) {
          const cell = this.cells.get(id);
          if (!cell || !cell.live || !cell.el.isConnected) continue;
          if (changedIds.has(id)) continue;
          const dirty = cell.deps.some(d => changedIds.has(d));
          if (!dirty) continue;
          const changed = await this._reevalOne(cell);
          if (changed) changedIds.add(id);
        }
      }
    } finally {
      this.propagating = false;
    }
  }

  async _reevalOne(cell) {
    try {
      const resp = cell.cellId > 0
        ? await this.reevalCellFn(cell.cellId)
        : await this.evalFn(cell.expr);
      cell.applyResponse(resp, true);
      return Boolean(resp.changed);
    } catch {
      cell.live = false;
      this._clearExplicitWatch(cell);
      cell.updateLivePill();
      return false;
    }
  }

  _setExplicitWatch(cell, seconds) {
    this._clearExplicitWatch(cell);
    cell.live = true;
    cell.explicitIntervalSec = seconds;
    cell.updateLivePill();
    const tid = setInterval(() => {
      if (!document.hidden && cell.live && cell.el.isConnected) {
        this._propagateFrom([cell]);
      }
    }, seconds * 1000);
    this.watchTimers.set(cell.localId, tid);
  }

  _clearExplicitWatch(cell) {
    const tid = this.watchTimers.get(cell.localId);
    if (tid) {
      clearInterval(tid);
      this.watchTimers.delete(cell.localId);
    }
    cell.explicitIntervalSec = 0;
  }

  _handleWatchCommand(expr) {
    const trimmed = expr.trim();
    if (trimmed === ':unwatch') {
      this.stopAllLive();
      if (this.timingEl) this.timingEl.textContent = 'All watches paused';
      return true;
    }
    const m = /^:watch(?:\s+(\d+))?$/.exec(trimmed);
    if (!m) return false;
    const secs = Math.max(1, Math.min(3600, m[1] ? Number(m[1]) : 1));
    const latestId = this.cellOrder[this.cellOrder.length - 1];
    const latest = latestId !== undefined ? this.cells.get(latestId) : null;
    if (!latest || !latest.el.isConnected) {
      if (this.timingEl) this.timingEl.textContent = 'Nothing to watch yet — run an expression first';
      return true;
    }
    this._setExplicitWatch(latest, secs);
    if (this.timingEl) this.timingEl.textContent = `Watching %${latest.cellId || '?'} every ${secs}s`;
    return true;
  }

  _buildGrid(expr, parsed, viewState) {
    const wrap = document.createElement('div');
    wrap.className = 'ccl-grid-wrap';
    const first = parsed.rows[0];
    const cols = first.fields.map((f, idx) => ({
      idx,
      name: f.name,
      meta: f.meta || {},
      numeric: Boolean(f.meta?.numeric) || numericValue(f.raw) !== null,
    }));

    const table = document.createElement('table');
    table.className = 'ccl-table';
    const thead = table.createTHead();
    const tbody = table.createTBody();
    const footer = document.createElement('div');
    footer.className = 'ccl-grid-foot';

    const renderRows = () => {
      thead.innerHTML = '';
      const htr = thead.insertRow();
      for (const col of cols) {
        const th = document.createElement('th');
        th.className = col.numeric ? 'num' : '';
        const arrow = viewState.sortCol === col.idx ? (viewState.sortAsc ? ' ▲' : ' ▼') : '';
        th.textContent = col.name + arrow;
        th.title = `Click to sort by ${col.name}  |  Shift+Click to write CCL sort-by query`;
        th.addEventListener('click', e => {
          if (e.shiftKey) {
            const base = expr.trim().startsWith('(') ? expr.trim() : `(${expr.trim()})`;
            this.setInput(`(sort-by (fn ((row ${parsed.elemType})) (field row ${col.name})) ${base})`);
            return;
          }
          if (viewState.sortCol === col.idx) viewState.sortAsc = !viewState.sortAsc;
          else { viewState.sortCol = col.idx; viewState.sortAsc = true; }
          renderRows();
        });
        htr.appendChild(th);
      }

      const ordered = [...parsed.rows];
      if (viewState.sortCol >= 0) {
        ordered.sort((a, b) => {
          const ra = a.fields[viewState.sortCol]?.raw ?? '';
          const rb = b.fields[viewState.sortCol]?.raw ?? '';
          const na = numericValue(ra);
          const nb = numericValue(rb);
          const cmp = (na !== null && nb !== null)
            ? na - nb
            : unquote(ra).localeCompare(unquote(rb));
          return viewState.sortAsc ? cmp : -cmp;
        });
      }

      tbody.innerHTML = '';
      for (const row of ordered.slice(0, viewState.limit)) {
        const tr = tbody.insertRow();
        cols.forEach(col => {
          const td = tr.insertCell();
          const f = row.fields[col.idx] || { raw: '' };
          td.className = col.numeric ? 'num' : '';
          td.innerHTML = formatCellHTML(f.raw, col.meta);
          td.title = `${col.name} = ${f.raw}  |  Click: insert value  |  Ctrl+Click: filter where ${col.name} = value`;
          td.addEventListener('click', e => {
            if (e.ctrlKey) {
              const base = expr.trim().startsWith('(') ? expr.trim() : `(${expr.trim()})`;
              this.setInput(`(where (fn ((row ${parsed.elemType})) (= (field row ${col.name}) ${f.raw})) ${base})`);
            } else {
              this.insertInput(f.raw);
            }
          });
        });
      }

      footer.innerHTML = '';
      if (ordered.length > viewState.limit) {
        const more = document.createElement('button');
        more.className = 'btn btn-xs';
        more.textContent = `Show all ${ordered.length} rows (+${ordered.length - viewState.limit} more)`;
        more.addEventListener('click', () => { viewState.limit = ordered.length; renderRows(); });
        footer.appendChild(more);
      }
    };

    renderRows();
    wrap.appendChild(table);
    if (parsed.rows.length > viewState.limit) wrap.appendChild(footer);
    return wrap;
  }

  _buildObjectCard(parsed) {
    const rec = parsed.record;
    const grid = document.createElement('div');
    grid.className = 'ccl-obj-card';
    for (const f of rec.fields) {
      const cell = document.createElement('div');
      cell.className = 'ccl-obj-field';
      const label = f.name.replaceAll('_', ' ');
      cell.innerHTML =
        `<div class="ccl-obj-k">${escapeHtml(label)}</div>` +
        `<div class="ccl-obj-v">${formatCellHTML(f.raw, f.meta)}</div>`;
      cell.title = `Click to insert ${f.raw}`;
      cell.addEventListener('click', () => this.insertInput(f.raw));
      grid.appendChild(cell);
    }
    return grid;
  }

  _buildLogList(parsed) {
    const box = document.createElement('div');
    box.className = 'ccl-log-mini';
    for (const r of parsed.rows) {
      if (r.variant === 'LogItem.Logged') {
        const ms = Number(r.fields[0]?.raw || 0);
        const sev = (r.fields[1]?.raw || 'Severity.Information').replace(/^Severity\./, '');
        const msg = unquote(r.fields[3]?.raw || '');
        const row = document.createElement('div');
        row.className = `log-row sev-${sev.toLowerCase()}`;
        row.innerHTML =
          `<span class="log-ts">+${(ms / 1000).toFixed(3)}s</span>` +
          `<span class="log-sev sev-${sev.toLowerCase()}">${escapeHtml(SEV_SHORT[sev] || sev)}</span>` +
          `<span class="log-msg">${escapeHtml(msg)}</span>`;
        box.appendChild(row);
      } else if (r.variant === 'LogItem.Gap') {
        const gap = document.createElement('div');
        gap.className = 'log-gap';
        gap.textContent = `⋯ ${r.fields[2]?.raw || '?'} records (${(r.fields[3]?.raw || '').replace('GapReason.', '')}) ⋯`;
        box.appendChild(gap);
      }
    }
    return box;
  }

  _buildRichBody(expr, resp, viewState) {
    const text = resp.result || resp.error || '(empty)';
    if (!resp.ok) {
      const err = document.createElement('div');
      err.className = 'ccl-failure';
      err.textContent = `! ${text}`;
      return { node: err, badge: 'Error' };
    }

    const parsed = parseTypedResult(text);
    if (parsed.kind === 'grid') {
      return {
        node: this._buildGrid(expr, parsed, viewState),
        badge: `${parsed.type} · ${parsed.rows.length} rows`,
      };
    }
    if (parsed.kind === 'log-list') {
      const loggedCount = parsed.rows.filter(r => r.variant === 'LogItem.Logged').length;
      return {
        node: this._buildLogList(parsed),
        badge: `${parsed.type} · ${loggedCount} entries`,
      };
    }
    if (parsed.kind === 'card') {
      return {
        node: this._buildObjectCard(parsed),
        badge: parsed.type,
      };
    }
    if (parsed.kind === 'empty-list') {
      const el = document.createElement('div');
      el.className = 'ccl-empty-val';
      el.textContent = `[ ]  (empty ${parsed.type})`;
      return { node: el, badge: `${parsed.type} · 0 rows` };
    }
    if (parsed.kind === 'scalar-list') {
      const strip = document.createElement('div');
      strip.className = 'ccl-pill-list';
      for (const it of parsed.items) {
        const chip = document.createElement('span');
        chip.className = 'ccl-val-chip';
        chip.innerHTML = formatCellHTML(it);
        chip.addEventListener('click', () => this.insertInput(it));
        strip.appendChild(chip);
      }
      return { node: strip, badge: `${parsed.type} · ${parsed.items.length}` };
    }
    if (parsed.kind === 'scalar') {
      const box = document.createElement('div');
      box.className = 'ccl-scalar-box';
      const isTime = expr.trim() === 'time' || expr.includes('clock.monotonic-ms');
      const unitHint = isTime && /^\d+$/.test(parsed.raw)
        ? ` <span class="ccl-unit-hint">(${escapeHtml(humanize(UNITS.Milliseconds, parsed.raw))})</span>`
        : '';
      box.innerHTML = `<span class="ccl-eq">=</span> ${formatCellHTML(parsed.raw)}${unitHint}`;
      box.title = 'Click to insert value';
      box.addEventListener('click', () => this.insertInput(parsed.raw));
      return { node: box, badge: parsed.type };
    }

    const pre = document.createElement('pre');
    pre.className = 'deck-res';
    pre.textContent = text;
    return { node: pre, badge: parsed.type || 'Output' };
  }

  async runExpression(expr) {
    this.cmdHistory.push(expr);
    this.histIdx = -1;
    if (this._handleWatchCommand(expr)) return;
    if (this.timingEl) this.timingEl.textContent = 'Evaluating…';

    try {
      const resp = await this.evalFn(expr);
      const elapsed = resp.elapsed_ms ?? 0;
      if (this.timingEl) this.timingEl.textContent = `${elapsed} ms • ${resp.total_bytes ?? 0} B`;

      const viewState = { sortCol: -1, sortAsc: true, limit: 25 };
      const card = document.createElement('article');
      card.className = `ccl-card ${resp.ok ? 'ok' : 'err'}`;

      const top = document.createElement('div');
      top.className = 'ccl-card-top';

      const leftGroup = document.createElement('div');
      leftGroup.className = 'ccl-card-left';

      const cellId = Number(resp.cell_id || 0);
      const watchKind = resp.watch || 'none';
      const deps = Array.isArray(resp.deps) ? resp.deps.map(Number) : [];
      const hasLiveParent = deps.some(d => this.cells.get(d)?.live);
      const isReactive = resp.ok && !resp.effectful && (
        watchKind === 'processes' || watchKind === 'fs' || watchKind === 'stream' || hasLiveParent
      );

      if (cellId > 0) {
        const addrBtn = document.createElement('button');
        addrBtn.className = 'ccl-addr-pill';
        addrBtn.textContent = `%${cellId}`;
        addrBtn.title = `Cell %${cellId} — click to insert %${cellId} into a downstream reactive expression`;
        addrBtn.addEventListener('click', () => this.insertInput(`%${cellId}`));
        leftGroup.appendChild(addrBtn);
      }

      const cmd = document.createElement('button');
      cmd.className = 'ccl-cmd-btn';
      cmd.innerHTML = `<span class="ccl-prompt-mini">ccl&gt;</span> ${highlightCCL(expr)}`;
      cmd.title = 'Click to edit this expression';
      cmd.addEventListener('click', () => this.setInput(expr));
      leftGroup.appendChild(cmd);

      const right = document.createElement('div');
      right.className = 'ccl-card-meta';

      const liveBtn = document.createElement('button');
      liveBtn.className = 'ccl-live-pill';

      const badgeEl = document.createElement('span');
      badgeEl.className = `ccl-type-badge ${resp.ok ? '' : 'err'}`;
      const msEl = document.createElement('span');
      msEl.className = 'ccl-ms';
      const rawBtn = document.createElement('button');
      rawBtn.className = 'btn btn-xs';
      rawBtn.textContent = 'Raw';
      const closeBtn = document.createElement('button');
      closeBtn.className = 'btn btn-xs';
      closeBtn.textContent = '×';
      closeBtn.title = 'Close this card';

      right.append(liveBtn, badgeEl, msEl, rawBtn, closeBtn);
      top.append(leftGroup, right);

      const bodyWrap = document.createElement('div');
      bodyWrap.className = 'ccl-card-body';

      const rawPre = document.createElement('pre');
      rawPre.className = 'deck-res hidden';

      let showingRaw = false;
      rawBtn.addEventListener('click', () => {
        showingRaw = !showingRaw;
        bodyWrap.classList.toggle('hidden', showingRaw);
        rawPre.classList.toggle('hidden', !showingRaw);
        rawBtn.classList.toggle('btn-accent', showingRaw);
      });

      const localId = cellId > 0 ? cellId : -(Date.now() + Math.random());
      const cell = {
        localId,
        cellId,
        expr,
        el: card,
        watch: watchKind,
        deps,
        hasLiveParent,
        live: isReactive,
        explicitIntervalSec: 0,
        runs: 0,
        lastResult: '',
        updateLivePill() {
          if (cell.explicitIntervalSec > 0) {
            liveBtn.className = 'ccl-live-pill active';
            liveBtn.textContent = `⏱ ${cell.explicitIntervalSec}s ×${cell.runs}`;
            liveBtn.title = 'Explicit :watch timer (click to stop)';
          } else if (cell.live) {
            const src = cell.watch === 'processes' ? 'procmgr'
              : cell.watch === 'fs' ? 'fs.watch'
              : cell.deps.length > 0 ? `DAG ← ${cell.deps.map(d => `%${d}`).join(',')}`
              : 'event';
            liveBtn.className = 'ccl-live-pill reactive';
            liveBtn.textContent = `⚡ LIVE · ${src}`;
            liveBtn.title = `Event-driven reactive cell (zero idle polling; click to freeze)`;
          } else {
            liveBtn.className = 'ccl-live-pill paused';
            liveBtn.textContent = 'Static';
            liveBtn.title = 'Static cell — click to re-enable reactive updates (or run :watch 2)';
          }
        },
        applyResponse: (nextResp, isRefresh = false) => {
          const nextRaw = nextResp.result || nextResp.error || '';
          cell.runs += 1;
          msEl.textContent = `${nextResp.elapsed_ms ?? 0} ms`;
          card.className = `ccl-card ${nextResp.ok ? 'ok' : 'err'}`;
          badgeEl.className = `ccl-type-badge ${nextResp.ok ? '' : 'err'}`;
          cell.updateLivePill();

          if (isRefresh && nextRaw === cell.lastResult) {
            return;
          }
          const changed = isRefresh && cell.lastResult !== '' && nextRaw !== cell.lastResult;
          cell.lastResult = nextRaw;

          const prevGrid = bodyWrap.querySelector('.ccl-grid-wrap, .ccl-log-mini');
          const prevScrollTop = prevGrid ? prevGrid.scrollTop : 0;
          const prevScrollLeft = prevGrid ? prevGrid.scrollLeft : 0;

          const { node, badge } = this._buildRichBody(expr, nextResp, viewState);
          badgeEl.textContent = badge;
          bodyWrap.innerHTML = '';
          bodyWrap.appendChild(node);
          rawPre.innerHTML = highlightCCL(nextRaw);

          const nextGrid = bodyWrap.querySelector('.ccl-grid-wrap, .ccl-log-mini');
          if (nextGrid && isRefresh) {
            nextGrid.scrollTop = prevScrollTop;
            nextGrid.scrollLeft = prevScrollLeft;
          }
          if (changed) {
            card.classList.remove('pulse-update');
            void card.offsetWidth;
            card.classList.add('pulse-update');
          }
        },
      };

      liveBtn.addEventListener('click', () => {
        if (cell.explicitIntervalSec > 0) {
          this._clearExplicitWatch(cell);
          cell.live = false;
        } else if (cell.live) {
          cell.live = false;
        } else if (cell.watch !== 'none' || cell.deps.length > 0) {
          cell.live = true;
        } else {
          // For pure static cells like `time`, clicking enables :watch 2
          this._setExplicitWatch(cell, 2);
          return;
        }
        cell.updateLivePill();
      });

      closeBtn.addEventListener('click', () => {
        cell.live = false;
        this._clearExplicitWatch(cell);
        this.cells.delete(localId);
        this.cellOrder = this.cellOrder.filter(k => k !== localId);
        card.remove();
      });

      this.cells.set(localId, cell);
      this.cellOrder.push(localId);

      cell.applyResponse(resp, false);
      card.append(top, bodyWrap, rawPre);
      this.historyEl.appendChild(card);
      this.historyEl.scrollTop = this.historyEl.scrollHeight;
    } catch (err) {
      this.timingEl.textContent = 'Error';
      const card = document.createElement('article');
      card.className = 'ccl-card err';
      card.innerHTML =
        `<div class="ccl-card-top"><span class="ccl-cmd-btn">ccl&gt; ${highlightCCL(expr)}</span></div>` +
        `<div class="ccl-failure">! ${escapeHtml(String(err))}</div>`;
      this.historyEl.appendChild(card);
      this.historyEl.scrollTop = this.historyEl.scrollHeight;
    }
  }
}
