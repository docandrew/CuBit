#!/usr/bin/env python3
"""Fixture-only validation and invocation-local production fingerprints.

Persistent production build digests are absent during the interpreter
redesign. Source paths remain in the catalog, and normal runners capture their
current digests before building. Fixture and proof-input digests stay immutable.
"""
from pathlib import Path, PurePosixPath
import argparse
import hashlib
import json

PRODUCTION_ROOTS = ('userspace/', 'shared/', 'kernel/')
PRODUCTION_FILES = frozenset(('build-catalog.ccl', 'build-params.ccl', 'default.gpr'))


def production(path):
    return path.startswith(PRODUCTION_ROOTS) or path in PRODUCTION_FILES


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def source(root, relative):
    path = PurePosixPath(relative)
    if path.is_absolute() or '..' in path.parts:
        raise ValueError('Relative source path required: ' + relative)
    result = root / relative
    if result.resolve() != result or not result.is_file():
        raise ValueError('Missing or linked source: ' + relative)
    return result


def read_catalog(filename):
    filename = Path(filename).resolve()
    catalog = json.loads(filename.read_text())
    if filename.name != 'sources.json':
        return catalog
    # The runner owns the choice to reuse an old proof or request a new one.
    # Preserve proof receipts verbatim; do not block an explicit new-proof run.
    report = validate_fixtures(filename, check_proof_inputs=False)
    if not report['validated']:
        raise ValueError('Fixture/catalog drift; use --validate-only for details')
    root = filename.parent.parent.parent

    def hydrate(value):
        if isinstance(value, dict):
            relative = value.get('path')
            if isinstance(relative, str) and production(relative) and 'sha256' not in value:
                value['sha256'] = digest(source(root, relative))
            for key, child in list(value.items()):
                if key == 'accepted_prior_proof':
                    continue  # Proof reuse requires its original source fingerprints.
                if production(key) and child is None:
                    value[key] = digest(source(root, key))
                else:
                    hydrate(child)
        elif isinstance(value, list):
            for child in value:
                hydrate(child)
    hydrate(catalog)
    return catalog


def validate_fixtures(filename, check_proof_inputs=True):
    filename = Path(filename).resolve()
    root, suite = filename.parent.parent.parent, filename.parent
    catalog = json.loads(filename.read_text())
    checked, errors, optional_captured = [], [], []

    def check(relative, expected, pointer, named=False, proof=False):
        if production(relative) and not proof:
            return
        if pointer.startswith('/captured/'):
            optional_captured.append(relative)
            return
        if Path(relative).is_absolute():
            path = Path(relative)
        elif relative.startswith('tests/') or proof:
            path = root / relative
        elif named and pointer.startswith('/fixtures/'):
            path = suite / 'fixtures' / relative
        else:
            path = suite / relative
        if not path.is_file() and (root / relative).is_file():
            path = root / relative
        actual = digest(path) if path.is_file() else None
        row = dict(path=relative, pointer=pointer, expected=expected, actual=actual)
        checked.append(row)
        if actual != expected:
            errors.append(row)

    def walk(value, pointer=''):
        if isinstance(value, dict):
            relative = value.get('path')
            if isinstance(relative, str) and pointer.startswith(('/inputs/', '/helpers/', '/fixtures/')):
                if production(relative) and 'sha256' in value:
                    errors.append(dict(path=relative, pointer=pointer, error='persistent production pin'))
                elif not production(relative) and not isinstance(value.get('sha256'), str):
                    errors.append(dict(path=relative, pointer=pointer, error='fixture hash required'))
            if isinstance(value.get('sha256'), str):
                if isinstance(value.get('path'), str):
                    check(value['path'], value['sha256'], pointer)
                elif isinstance(value.get('name'), str):
                    check(value['name'], value['sha256'], pointer, named=True)
            for key, child in value.items():
                if pointer.startswith('/accepted_prior_proof/') and production(key):
                    if not check_proof_inputs:
                        continue
                    if isinstance(child, str) and len(child) == 64:
                        check(key, child, pointer + '/' + key, proof=True)
                    else:
                        errors.append(dict(path=key, pointer=pointer, error='proof fingerprint required'))
                elif production(key) and isinstance(child, str) and len(child) == 64:
                    errors.append(dict(path=key, pointer=pointer, error='persistent production pin'))
                elif pointer == '/inputs' and '/' in key and not production(key) and child is None:
                    errors.append(dict(path=key, pointer=pointer, error='fixture hash required'))
                elif '/' in key and isinstance(child, str) and len(child) == 64:
                    check(key, child, pointer + '/' + key)
                else:
                    walk(child, pointer + '/' + key)
        elif isinstance(value, list):
            for index, child in enumerate(value):
                walk(child, pointer + '/' + str(index))
    walk(catalog)
    return dict(validated=not errors, scope='fixture/tool hashes and proof-input provenance only',
                executed=False, production_executed=False, new_proof=False,
                fixture_pins_checked=len(checked), errors=errors,
                optional_private_captured_not_checked=len(optional_captured))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    modes = parser.add_mutually_exclusive_group(required=True)
    modes.add_argument('--runtime-catalog', action='store_true')
    modes.add_argument('--validate-only', action='store_true')
    modes.add_argument('--snapshot-sha256', action='store_true')
    parser.add_argument('manifest', type=Path)
    parser.add_argument('--source-list', type=Path)
    args = parser.parse_args()
    if args.runtime_catalog:
        print(json.dumps(read_catalog(args.manifest)))
        return 0
    report = validate_fixtures(args.manifest)
    if args.validate_only:
        print(json.dumps(report, sort_keys=True))
        return 0 if report['validated'] else 1
    if not report['validated']:
        raise ValueError('Fixture drift; use --validate-only for details')
    if args.source_list is None:
        parser.error('--snapshot-sha256 requires --source-list')
    root = args.manifest.absolute().parent.parent.parent
    for relative in args.source_list.read_text().splitlines():
        print(digest(source(root, relative)) + '  ' + relative)
    return 0


if __name__ == '__main__':
    raise SystemExit(main())
