// CCL lexical classes for the browser: the same rules as the native
// CCL.Highlighting (userspace/ccl/src/ccl-highlighting.adb). The two are kept
// in step by golden vectors that the native classifier writes
// (tests/ccl-console, highlight-vectors.json) and highlight.test.mjs checks.
export const CLASSES = ['whitespace', 'comment', 'delimiter', 'mismatch', 'special-form',
  'operator', 'host-operation', 'type-name', 'call-name', 'name', 'number',
  'boolean', 'text', 'unterminated'];
export const MAXIMUM_DEPTH = 255;

// CCL.Highlighting.Special_Form_Name and Core_Operator_Name, and the
// built-ins of CCL.Language.Builtin_Name.
const SPECIAL_FORMS = new Set(['define', 'type', 'alias', 'as', 'to', 'let', 'if', 'match', 'fn',
  'handler', 'field', 'with', 'list', 'list-of', 'stream', 'task', '->>', 'and', 'or', 'not',
  'conversion', 'requires', 'convertible']);
const OPERATORS = new Set(['+', '-', '*', '/', '%', '=', '/=', '<', '<=', '>', '>=', 'add',
  'subtract', 'multiply', 'divide', 'mod', 'modulo', 'equal', 'not-equal', 'less', 'less-equal',
  'greater', 'greater-equal', 'at', 'concat', 'length', 'uint64', 'to-integer', 'to-string',
  'each', 'map', 'where', 'fold', 'any', 'all', 'first', 'sum', 'range', 'last', 'skip', 'reverse',
  'sort', 'sort-by', 'count', 'min', 'max', 'contains',
  'words', 'lines', 'distinct', 'append', 'push', 'flat-map', 'zip-with', 'take-while', 'drop-while',
  'upper', 'lower', 'trim', 'trim-start', 'trim-end', 'starts-with',
  'ends-with', 'index-of', 'replace', 'substr', 'pad-left', 'pad-right', 'split', 'join', 'parse-int',
  'integer-status', 'byte-length', 'scalar-length', 'grapheme-length', 'scalar-slice',
  'abs', 'bit-and', 'bit-or', 'bit-xor', 'shift-left', 'shift-right', 'mul-div-ceil',
  'sqrt', 'floor', 'ceil', 'trunc', 'round', 'pow',
  'latest', 'window', 'arrived', 'lost', 'wait',
  'simd-sum', 'simd-mean', 'simd-rms', 'simd-variance', 'simd-stddev', 'simd-dot',
  'from-json', 'from-csv', 'try-json', 'try-csv', 'to-json', 'to-csv',
  'from-xml', 'try-xml', 'to-xml']);
export const COMPLETION_WORDS = [...SPECIAL_FORMS, ...OPERATORS];

const space = c => c === ' ' || c === '\t' || c === '\r' || c === '\n';
const lineEnd = c => c === '\r' || c === '\n';
const wordCharacter = c => !space(c) && c !== '(' && c !== ')' && c !== '"' && c !== '#';

function isNumber(w) {
  if (w.length === 0) return false;
  let hasSuffix = false;
  if (w.length > 3 && (w.endsWith('u64') || w.endsWith('i64'))) {
    if (w[0] === '-' && w[w.length - 3] === 'u') return false;
    w = w.slice(0, -3);
    hasSuffix = true;
  }
  if (w[0] === '-') {
    if (w.length === 1) return false;
    w = w.slice(1);
  }
  if (w.length >= 3 && (w.startsWith('0x') || w.startsWith('0X'))) {
    return /^[0-9a-fA-F]+$/.test(w.slice(2));
  }
  if (!hasSuffix) {
    return /^([0-9]+|[0-9]+\.[0-9]+)$/.test(w);
  }
  return /^[0-9]+$/.test(w);
}

function isSpecialForm(word) {
  if (word === 'List' || word === 'Stream' || word === 'Task') return false;
  return SPECIAL_FORMS.has(word.toLowerCase());
}

function wordClass(word, head) {
  if (isNumber(word)) return 'number';
  if (word === 'true' || word === 'false') return 'boolean';
  if (isSpecialForm(word)) return 'special-form';
  if (OPERATORS.has(word)) return 'operator';
  if (head && word.includes('.')) return 'host-operation';
  if (/^[A-Z]/.test(word)) return 'type-name';
  return head ? 'call-name' : 'name';
}

// One mark per character: { cls, depth }.
export function classify(source) {
  const marks = Array.from(source, () => ({ cls: 'whitespace', depth: 0 }));
  let depth = 0, head = false, i = 0;
  while (i < source.length) {
    const c = source[i];
    let last = i;
    if (space(c)) {
      // whitespace
    } else if (c === '#') {
      while (last + 1 < source.length && !lineEnd(source[last + 1])) last++;
      for (let k = i; k <= last; k++) marks[k] = { cls: 'comment', depth: 0 };
    } else if (c === '(') {
      marks[i] = { cls: 'delimiter', depth: Math.min(depth, MAXIMUM_DEPTH) };
      depth++;
      head = true;
    } else if (c === ')') {
      if (depth === 0) marks[i] = { cls: 'mismatch', depth: 0 };
      else { depth--; marks[i] = { cls: 'delimiter', depth: Math.min(depth, MAXIMUM_DEPTH) }; }
      head = false;
    } else if (c === '"') {
      let closed = false, escaped = false;
      while (last + 1 < source.length && !closed && !lineEnd(source[last + 1])) {
        last++;
        if (escaped) escaped = false;
        else if (source[last] === '\\') escaped = true;
        else if (source[last] === '"') closed = true;
      }
      for (let k = i; k <= last; k++) marks[k] = { cls: closed ? 'text' : 'unterminated', depth: 0 };
      head = false;
    } else {
      while (last + 1 < source.length && wordCharacter(source[last + 1])) last++;
      const cls = wordClass(source.slice(i, last + 1), head);
      for (let k = i; k <= last; k++) marks[k] = { cls, depth: 0 };
      head = false;
    }
    i = last + 1;
  }
  return marks;
}

// The source as DOM-ready runs: [{ text, cls, depth }].
export function runs(source) {
  const marks = classify(source), out = [];
  for (let i = 0; i < source.length; i++) {
    const m = marks[i], prev = out[out.length - 1];
    if (prev && prev.cls === m.cls && prev.depth === m.depth && m.cls !== 'delimiter') prev.text += source[i];
    else out.push({ text: source[i], cls: m.cls, depth: m.depth });
  }
  return out;
}

// CCL.Highlighting.Balance: whether Enter should run the entry.
export function balance(source) {
  let depth = 0, stray = false, content = false, quoted = false, escaped = false, comment = false;
  for (const c of source) {
    if (comment) { if (lineEnd(c)) comment = false; }
    else if (quoted) {
      if (escaped) escaped = false;
      else if (c === '\\') escaped = true;
      else if (c === '"') quoted = false;
      else if (lineEnd(c)) { stray = true; quoted = false; }
    } else if (c === '#') comment = true;
    else if (c === '"') { quoted = true; content = true; }
    else if (c === '(') { depth++; content = true; }
    else if (c === ')') { if (depth === 0) stray = true; else depth--; content = true; }
    else if (!space(c)) content = true;
  }
  return !content ? 'empty' : stray || quoted ? 'malformed' : depth > 0 ? 'open' : 'complete';
}
