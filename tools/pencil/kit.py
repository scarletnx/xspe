#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""kit.py - pick a machine and mode, have tools/pencil/kit.lisp draw its kit, save the SVG and the JSON beside it.

    tools/pencil/kit.py --ctil CTIL MACHINE MODE OUT.svg
    tools/pencil/kit.py --list                  every machine of the tree with its first mode, as JSON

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
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CAP = 64 * 1024  # a page of the site (its tools/check-site.py)
VARS = ('GUESTS', 'MACHINE_AREAS', 'MACHINE_BASE', 'MACHINE_OS', 'MACHINE_NAME', 'MACHINE_MAKER')


def q(s):
    return '"' + s.replace('\\', '\\\\').replace('"', '\\"') + '"'


def ql(xs):
    return "'(" + ' '.join(map(q, xs)) + ')'


def draw(ctil, files, facts, work, names_lisp, timeout):
    """run kit.lisp after FILES with FACTS (name -> Lisp text) -> the SVG and the JSON, as text"""
    (work / 'facts.lisp').write_text('(in-package :core)\n' + ''.join(f'(defparameter {k} {v})\n' for k, v in facts.items()),
                                     encoding='utf-8')
    (work / 'run.lisp').write_text('(in-package :core)\n(w-run)\n', encoding='utf-8')
    # the walk of --names, its UN-NAME set aside: kit.lisp's notes each call, and a name has one definition
    text = (ROOT / names_lisp).read_text(encoding='utf-8')
    if '(defun un-name (' not in text:
        raise SystemExit(f'pencil: {names_lisp} has no UN-NAME to set aside')
    (work / 'walk.lisp').write_text(text.replace('(defun un-name (', '(defun un-name-unused ('), encoding='utf-8')
    parts = [*files, work / 'walk.lisp', work / 'facts.lisp', ROOT / 'tools/pencil/kit.lisp', work / 'run.lisp']
    (work / 'kit.rsp').write_text('\n'.join(map(str, parts)) + '\n', encoding='utf-8')
    c = subprocess.run([str(ctil), '--workers', '2', '--eval', f'@{work / "kit.rsp"}'], capture_output=True, text=True,
                       timeout=timeout)
    a, b = c.stdout.find('<?xml'), c.stdout.rfind('</svg>')
    if c.returncode or a < 0 or b < 0:
        raise SystemExit(f'pencil: ctil exited {c.returncode}: {(c.stderr or c.stdout).strip()[-2000:]}')
    data = c.stdout.partition('JSON-BEGIN\n')[2].partition('JSON-END')[0]
    json.loads(data)  # a page reads it: a broken one is an error here
    return c.stdout[a:b + 6] + '\n', data


def base_commit():
    """the tree that is read: where HEAD left origin/main, or HEAD itself where git cannot say that (a shallow clone)"""
    git = lambda *a: subprocess.run(['git', '-C', str(ROOT), *a], capture_output=True, text=True)
    base = git('merge-base', 'HEAD', 'origin/main')
    at = base.stdout.strip() if base.returncode == 0 else 'HEAD'
    short = git('rev-parse', '--short=10', at).stdout.strip()
    if base.returncode:
        print(f'pencil: no merge base of HEAD with origin/main: the commit written is HEAD, {short}', file=sys.stderr)
    return short


def list_machines(cm):
    """print [{"machine", "mode"}] from each src/sys/**/machine.cmake's XSPE_MACHINE_MODES"""
    machines = sorted(p.parent.relative_to(ROOT / 'src/sys').as_posix() for p in (ROOT / 'src/sys').rglob('machine.cmake'))
    with tempfile.TemporaryDirectory(prefix='pencil-') as tmp:
        script = Path(tmp) / 'resolve.cmake'
        script.write_text(cm.RESOLVE_CMAKE, encoding='utf-8')

        def first(m):
            _, lines, why = cm.resolve(ROOT, 'cmake', Path(tmp), script, m, 'auto', 240, modes=True)
            count, *modes = lines[0].split() if lines else ['0']
            if why or not modes:
                raise SystemExit(f'pencil: {m}: {why or "no XSPE_MACHINE_MODES"}')
            return {'machine': m, 'mode': modes[0].split(':')[0]}

        # one cmake a machine, each writing under its own name: they run beside each other
        with ThreadPoolExecutor(os.cpu_count()) as pool:
            out = list(pool.map(first, machines))
    print(json.dumps(out))
    return 0


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument('--list', action='store_true')
    ap.add_argument('--ctil', type=Path)
    ap.add_argument('machine', nargs='?')
    ap.add_argument('mode', nargs='?')
    ap.add_argument('out', nargs='?', type=Path)
    ap.add_argument('--timeout', type=int, default=900)
    args = ap.parse_args()
    if not args.list and None in (args.ctil, args.machine, args.mode, args.out):
        ap.error('give --ctil CTIL MACHINE MODE OUT.svg, or --list')
    t0 = time.monotonic()
    spec = importlib.util.spec_from_file_location('check_machines', ROOT / 'tools/ci/check-machines.py')
    cm = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(cm)
    if args.list:
        return list_machines(cm)
    commit = base_commit()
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
        maker = v['MACHINE_MAKER']  # not every machine declares one
        name = (v['MACHINE_NAME'].replace(maker + ' ', '') if maker else v['MACHINE_NAME']) or args.machine
        facts = {'*w-root*': q(str(ROOT) + '/'), '*w-files*': ql(rel), '*w-own*': ql([f'src/{a}/' for a in areas]),
                 '*w-own-first*': q(f'src/sys/{args.machine}/'), '*w-guests*': ql(words('GUESTS')), '*w-title*': q(name), '*w-maker*': q(maker),
                 '*w-mode*': q(args.mode), '*w-kit*': q(args.machine), '*w-commit*': q(commit)}
        svg, data = draw(args.ctil, files, facts, work, cm.NAMES_LISP, args.timeout)
    args.out.parent.mkdir(parents=True, exist_ok=True)
    # the JSON is the product and is written first: a picture over the cap fails the run and keeps the facts
    args.out.with_suffix('.json').write_text(data, encoding='utf-8')
    args.out.write_text(svg, encoding='utf-8')
    if args.out.stat().st_size > CAP:
        raise SystemExit(f'pencil: {args.out.name} is {args.out.stat().st_size} bytes, over the {CAP} a page of the site takes')
    print(f'pencil: {args.out.name}: {len(rel)} files, {args.out.stat().st_size} bytes, {time.monotonic() - t0:.0f}s')
    return 0


if __name__ == '__main__':
    sys.exit(main())
