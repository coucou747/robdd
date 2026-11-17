#!/usr/bin/env python3
"""Resumable structural admission, separate from benchmark measurements."""
import argparse
import collections
import hashlib
import json
import math
import os
import tempfile
import pathlib
import resource
import subprocess
import time
from mcc_data import ROOT, atomic


def identity(executable):
    digest = hashlib.sha256()
    for path in [pathlib.Path(executable), ROOT / 'catalogue.json']:
        digest.update(path.read_bytes())
    return digest.hexdigest()


def limit_memory():
    resource.setrlimit(resource.RLIMIT_AS, (2 * 1024**3, 2 * 1024**3))


def main():
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument('--edition', type=int, default=2026)
    ap.add_argument('--bound', default='auto')
    ap.add_argument('--report', type=pathlib.Path, required=True)
    ap.add_argument('--timeout', type=float, default=30)
    ap.add_argument('--retry-incomplete', action='store_true', help='Retry timeouts, memory failures and incomplete layout analyses')
    ap.add_argument('--limit', type=int, help='Only analyze the first N instances, smallest XML first')
    ap.add_argument('--executable', required=True)
    args = ap.parse_args()
    if (args.bound != 'auto' and (not args.bound.isdigit())) or not math.isfinite(args.timeout) or args.timeout <= 0 or (args.limit is not None and args.limit < 1):
        ap.error('invalid preparation limits')
    fingerprint = identity(args.executable)
    report = json.loads(args.report.read_text()) if args.report.exists() else dict(
        format_version=1, edition=args.edition, bound=str(args.bound), solver_sha256=fingerprint, instances={})
    if (report['edition'], report['bound'], report['solver_sha256']) != (args.edition, str(args.bound), fingerprint):
        raise ValueError('preparation code, corpus or bound changed; use a new report')
    # Analyze one immutable executable throughout the preparation, even if a
    # concurrent build replaces _build/default/bin/mcc.exe.
    args.report.parent.mkdir(parents=True, exist_ok=True)
    snapshot = args.report.parent / (args.report.name + '.solver')
    binary = pathlib.Path(args.executable).read_bytes()
    probe = hashlib.sha256(binary + (ROOT / 'catalogue.json').read_bytes()).hexdigest()
    if probe != fingerprint:
        raise ValueError('executable or catalogue changed during preparation startup')
    if snapshot.exists():
        if snapshot.read_bytes() != binary:
            raise ValueError('preparation executable snapshot mismatch')
    else:
        fd, temporary = tempfile.mkstemp(dir=args.report.parent)
        try:
            with os.fdopen(fd, 'wb') as stream:
                stream.write(binary)
            os.chmod(temporary, 0o755)
            os.replace(temporary, snapshot)
        finally:
            if os.path.exists(temporary):
                os.unlink(temporary)
    report['executable_sha256'] = hashlib.sha256(binary).hexdigest()
    report['executable_snapshot'] = str(snapshot)
    entries = [e for e in json.loads((ROOT / 'catalogue.json').read_text())['instances'] if e['edition'] == args.edition]
    entries.sort(key=lambda e: (e.get('bytes', 0), e['id']))
    if args.limit:
        entries = entries[:args.limit]
    for entry in entries:
        previous = report['instances'].get(entry['id'])
        incomplete = previous and (previous.get('status') in ('TIMEOUT', 'OUT_OF_MEMORY', 'INTERNAL_ERROR') or
                                  any(layout.get('status') in ('TIMEOUT', 'OUT_OF_MEMORY', 'INTERNAL_ERROR') for layout in previous.get('layouts', {}).values()))
        if previous and not (args.retry_incomplete and incomplete):
            continue
        if entry['kind'] != 'pt':
            result = dict(status='UNSUPPORTED', message='colored model: preparation requires a verified unfolding')
        elif entry.get('error'):
            result = dict(status='INVALID_INPUT', message=str(entry['error']))
        else:
            command = [str(snapshot.resolve()), '--analyze', str(ROOT / entry['model']), '--bound', str(args.bound), '--timeout', str(args.timeout)]
            started = time.monotonic()
            try:
                process = subprocess.run(command, capture_output=True, text=True, timeout=args.timeout, preexec_fn=limit_memory)
                result = json.loads(process.stdout)
                if result.get('model_sha256') not in (None, entry['sha256']):
                    result = dict(status='INVALID_INPUT', message='model digest differs from catalogue')
            except subprocess.TimeoutExpired:
                result = dict(status='TIMEOUT', message='preparation timeout')
            except (ValueError, OSError) as error:
                result = dict(status='INTERNAL_ERROR', message=str(error))
            result.update(command=command, elapsed_seconds=time.monotonic() - started)
        result['model_sha256'] = entry['sha256']
        # Keep the resumable index compact: full per-place certificates can be large.
        if result.get('layouts'):
            detail = args.report.parent / (args.report.name + '.details') / (hashlib.sha256(entry['id'].encode()).hexdigest() + '.json')
            atomic(detail, result)
            result = dict(result, detail_path=str(detail), detail_sha256=hashlib.sha256(detail.read_bytes()).hexdigest(),
                          layouts={name: {key: value for key, value in layout.items() if key not in ('bounds', 'groups')}
                                   for name, layout in result['layouts'].items()})
        report['instances'][entry['id']] = result
        atomic(args.report, report)
    counts = collections.Counter(row['status'] for row in report['instances'].values())
    admitted = sum(any(layout.get('admissible', False) for layout in row.get('layouts', {}).values())
                   for row in report['instances'].values())
    print(json.dumps(dict(report=str(args.report), analyzed=len(report['instances']), admitted=admitted, statuses=dict(counts)), indent=2))
    return 0


if __name__ == '__main__':
    raise SystemExit(main())
