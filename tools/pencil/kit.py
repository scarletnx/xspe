#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""kit.py - pick a machine and mode, have tools/pencil/kit.lisp draw its kit, save the SVG and the JSON beside it.

    tools/pencil/kit.py --ctil CTIL MACHINE MODE OUT.svg

The file list is check-machines.py's (cmake -P of src/files.cmake, no build tree). CTIL is an existing ctil binary.
MODE is one of the machine's XSPE_MACHINE_MODES. Run under lock.sh build.
"""

import argparse
import importlib.util
import json
import os
import subprocess
import sys
import tempfile
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CAP = 64 * 1024  # a page of the site (its tools/check-site.py)
VARS = ('GUESTS', 'MACHINE_AREAS', 'MACHINE_BASE', 'MACHINE_OS', 'MACHINE_NAME', 'MACHINE_MAKER')


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument('--ctil', required=True, type=Path)
    ap.add_argument('machine')
    ap.add_argument('mode')
    ap.add_argument('out', type=Path)
    ap.add_argument('--timeout', type=int, default=900)
    args = ap.parse_args()
    t0 = time.monotonic()
    spec = importlib.util.spec_from_file_location('check_machines', ROOT / 'tools/ci/check-machines.py')
    cm = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(cm)
    git = lambda *a: subprocess.run(['git', '-C', str(ROOT), *a], capture_output=True, text=True, check=True).stdout.strip()
    commit = git('rev-parse', '--short=10', git('merge-base', 'HEAD', 'origin/main'))  # the tree that is read
    with tempfile.TemporaryDirectory(prefix='pencil-') as tmp:
        work = Path(tmp)
        script = work / 'resolve.cmake'
        dump = '\nfile(WRITE "${OUT}.vars" "' + ''.join(f'{v}=${{XSPE_{v}}}\\n' for v in VARS) + '")\n'
        script.write_text(cm.RESOLVE_CMAKE + dump, encoding='utf-8')
        mdir, files, why = cm.resolve(ROOT, 'cmake', work, script, args.machine, f'auto+{args.mode}+default', 240)
        if why:
            raise SystemExit(f'pencil: {args.machine} {args.mode}: {why}')
        v = dict(line.split('=', 1) for line in (mdir / 'files.txt.vars').read_text(encoding='utf-8').splitlines())
        words = lambda key: [w for w in v[key].split(';') if w]
        rel = [os.path.relpath(os.path.realpath(f), ROOT) for f in files]
        rel = [f for f in rel if f.startswith('src/')]
        areas = [f'sys/{args.machine}'] + words('MACHINE_AREAS') + words('MACHINE_BASE') + [f'os/{a}' for a in words('MACHINE_OS')]
        name = v['MACHINE_NAME'].replace(v['MACHINE_MAKER'] + ' ', '') or args.machine
        q = lambda s: '"' + s.replace('\\', '\\\\').replace('"', '\\"') + '"'
        ql = lambda xs: "'(" + ' '.join(map(q, xs)) + ')'
        facts = work / 'facts.lisp'
        facts.write_text('(in-package :core)\n' + ''.join(f'(defparameter {k} {val})\n' for k, val in (
            ('*w-root*', q(str(ROOT) + '/')), ('*w-files*', ql(rel)), ('*w-own*', ql([f'src/{a}/' for a in areas])),
            ('*w-own-first*', q(f'src/sys/{args.machine}/')), ('*w-guests*', ql(words('GUESTS'))), ('*w-title*', q(name)),
            ('*w-mode*', q(args.mode)),
            ('*w-kit*', q(args.machine)), ('*w-commit*', q(commit)),
            ('*w-date*', q(git('log', '-1', '--format=%ci', commit))))) , encoding='utf-8')
        run = work / 'run.lisp'
        run.write_text('(in-package :core)\n(w-run)\n', encoding='utf-8')
        # the walk of --names, its UN-NAME set aside: kit.lisp's notes each call, and a name has one definition
        walk = work / 'walk.lisp'
        text = (ROOT / cm.NAMES_LISP).read_text(encoding='utf-8')
        if '(defun un-name (' not in text:
            raise SystemExit(f'pencil: {cm.NAMES_LISP} has no UN-NAME to set aside')
        walk.write_text(text.replace('(defun un-name (', '(defun un-name-unused ('), encoding='utf-8')
        rsp = work / 'kit.rsp'
        rsp.write_text('\n'.join([*files, str(walk), str(facts), str(ROOT / 'tools/pencil/kit.lisp'), str(run)]) + '\n',
                       encoding='utf-8')
        c = subprocess.run([str(args.ctil), '--workers', '2', '--eval', f'@{rsp}'], capture_output=True, text=True, timeout=args.timeout)
    a, b = c.stdout.find('<?xml'), c.stdout.rfind('</svg>')
    if c.returncode or a < 0 or b < 0:
        raise SystemExit(f'pencil: ctil exited {c.returncode}: {(c.stderr or c.stdout).strip()[-2000:]}')
    args.out.parent.mkdir(parents=True, exist_ok=True)
    args.out.write_text(c.stdout[a:b + 6] + '\n', encoding='utf-8')
    if args.out.stat().st_size > CAP:
        raise SystemExit(f'pencil: {args.out.name} is {args.out.stat().st_size} bytes, over the {CAP} a page of the site takes')
    data = c.stdout.partition('JSON-BEGIN\n')[2].partition('JSON-END')[0]
    json.loads(data)  # a page reads it: a broken one is an error here
    args.out.with_suffix('.json').write_text(data, encoding='utf-8')
    print(f'pencil: {args.out.name}: {len(rel)} files, {args.out.stat().st_size} bytes, {time.monotonic() - t0:.0f}s')
    return 0


if __name__ == '__main__':
    sys.exit(main())
