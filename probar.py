#!/usr/bin/env python3
"""Run the full regression suite in a disposable copy, keeping logs and diagnostics."""
from pathlib import Path
import argparse
import datetime
import hashlib
import json
import os
import shutil
import subprocess
import sys

# Runtime data directories. The repository ships them empty; the suite runs
# without them and data-dependent tests skip inside testthat.
OPTIONAL_DATA_DIRS = ['input', 'input_archive']
DATABASE_FILES = ['paraguay_macro_pilot.duckdb', 'paraguay_macro_pilot.duckdb.sha256']


def sha(path):
    h = hashlib.sha256()
    with path.open('rb') as f:
        for b in iter(lambda: f.read(1024 * 1024), b''):
            h.update(b)
    return h.hexdigest()


def protected_hashes(base):
    """SHA-256 of the live files a test must never change; None when absent."""
    protected = [base / 'database' / DATABASE_FILES[0], base / 'input_archive' / 'archive_manifest.csv']
    return {str(p.relative_to(base)): (sha(p) if p.is_file() else None) for p in protected}


def prepare(base, destination):
    """Copy working files from the repository root `base` into destination/workspace."""
    target = destination / 'workspace'
    target.mkdir(parents=True)
    notices = []
    # Working files only: no candidates, backups, caches or operational logs.
    for name in ['config', 'scripts', 'tests', 'docs', 'checks']:
        shutil.copytree(base / name, target / name, symlinks=False)
    for name in OPTIONAL_DATA_DIRS:
        if (base / name).is_dir():
            shutil.copytree(base / name, target / name, symlinks=False)
        else:
            (target / name).mkdir()
            notices.append(f'{name}/ is absent; copied as an empty directory. '
                           'Tests that need source files will skip.')
    for p in base.iterdir():
        if p.is_file() and (p.suffix in ['.R', '.md', '.py', '.sh', '.bat'] or p.name in ('renv.lock', 'LICENSE')):
            shutil.copy2(p, target / p.name)
    (target / 'database').mkdir()
    for name in DATABASE_FILES:
        if (base / 'database' / name).is_file():
            shutil.copy2(base / 'database' / name, target / 'database' / name)
    if not (target / 'database' / DATABASE_FILES[0]).is_file():
        notices.append('No published database found; tests that need it will skip.')
    (target / 'outputs').mkdir()
    if (base / 'outputs').is_dir():
        for p in (base / 'outputs').iterdir():
            if p.is_file():
                shutil.copy2(p, target / 'outputs' / p.name)
    for name in ['logs', 'database/backups', 'database/candidates']:
        (target / name).mkdir(parents=True, exist_ok=True)
    (target / '.isolated-test-root').write_text('Local fixture created by probar.py; not part of the repository.\n')
    for notice in notices:
        print(f'probar.py: {notice}', file=sys.stderr)
    return target


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path, help='New directory for the copy and the results')
    args = parser.parse_args()
    base = Path(__file__).resolve().parent
    stamp = datetime.datetime.now(datetime.timezone.utc).strftime('%Y%m%dT%H%M%S%fZ')
    out = (args.output or base / 'outputs' / 'isolated_tests' / stamp).resolve()
    if out.exists():
        parser.error('The output must be a new directory')
    has_database = (base / 'database' / DATABASE_FILES[0]).is_file()
    required_gib = 12 if has_database else 2
    if shutil.disk_usage(base).free < required_gib * 1024**3:
        parser.error(f'At least {required_gib} GiB free are required for the copy and the tests')
    out.mkdir(parents=True)
    before = protected_hashes(base)
    state = {'status': 'preparing', 'started_utc': stamp, 'protected_before': before}
    status = out / 'RESULT.json'
    status.write_text(json.dumps(state, indent=2) + '\n')
    target = prepare(base, out)
    temp = out / 'temp'; temp.mkdir()
    env = dict(os.environ, PARAGUAY_MACRO_TEST_ISOLATED='1', TMPDIR=str(temp),
               R_MAX_VSIZE=os.environ.get('R_MAX_VSIZE', '2G'), OPENBLAS_NUM_THREADS='1',
               OMP_NUM_THREADS='1', VECLIB_MAXIMUM_THREADS='1')
    # External overrides cannot redirect a test to the real database.
    env.pop('PARAGUAY_MACRO_TEST_DATABASE', None)
    state.update(status='running', fixture=str(target), log=str(out / 'regression.log'))
    status.write_text(json.dumps(state, indent=2) + '\n')
    with (out / 'regression.log').open('w') as log:
        result = subprocess.run(['Rscript', '--vanilla', 'run_tests.R'], cwd=target, env=env,
                                stdout=log, stderr=subprocess.STDOUT)
    after = protected_hashes(base)
    ok = result.returncode == 0 and before == after
    state.update(status='PASS' if ok else 'FAIL', exit_code=result.returncode,
                 protected_after=after, protected_unchanged=before == after,
                 finished_utc=datetime.datetime.now(datetime.timezone.utc).isoformat())
    status.write_text(json.dumps(state, ensure_ascii=False, indent=2) + '\n')
    print(json.dumps(state, ensure_ascii=False))
    return 0 if ok else 1


if __name__ == '__main__':
    raise SystemExit(main())
