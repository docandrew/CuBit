import fs from 'node:fs';
import path from 'node:path';
import crypto from 'node:crypto';
import {fileURLToPath} from 'node:url';

const productionRoots = ['userspace/', 'shared/', 'kernel/'];
const productionFiles = new Set(['build-catalog.ccl', 'build-params.ccl', 'default.gpr']);
const production = name => productionRoots.some(prefix => name.startsWith(prefix)) || productionFiles.has(name);
const digest = filename => crypto.createHash('sha256').update(fs.readFileSync(filename)).digest('hex');

// Hydrate only unpinned production entries. Existing runner assertions still
// validate fixture/tool hashes and retain the per-run source census.
export function readFixtureCatalog(filename) {
  const file = filename instanceof URL ? fileURLToPath(filename) : String(filename);
  const catalog = JSON.parse(fs.readFileSync(file));
  if (path.basename(file) !== 'sources.json') return catalog;
  const root = path.resolve(path.dirname(file), '../..');
  function source(relative) {
    if (path.isAbsolute(relative) || relative.split('/').includes('..')) throw Error('Relative source path required');
    const file = path.join(root, relative);
    if (fs.realpathSync(file) !== file || !fs.statSync(file).isFile()) throw Error('Missing or linked source: ' + relative);
    return file;
  }
  for (const [relative, expected] of Object.entries(catalog.validation_helpers ?? {})) {
    if (digest(source(relative)) !== expected) throw Error('Validation helper drift: ' + relative);
  }
  function hydrate(value) {
    if (Array.isArray(value)) { for (const child of value) hydrate(child); return; }
    if (value === null || typeof value !== 'object') return;
    if (typeof value.path === 'string' && production(value.path)) {
      if ('sha256' in value) throw Error('Persistent production pin: ' + value.path);
      value.sha256 = digest(source(value.path));
    }
    for (const [key, child] of Object.entries(value)) {
      if (key === 'accepted_prior_proof') continue;
      if (production(key) && child === null) value[key] = digest(source(key));
      else hydrate(child);
    }
  }
  hydrate(catalog);
  return catalog;
}
