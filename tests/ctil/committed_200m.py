#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""committed_200m.py - zero-overcommit <= 200 MiB committed-memory gate for ctil on kit gba (sw+lv2).

1. Verifies that --max-committed-mib 1 fails with exit 2 and names the exceeded budget.
2. Resolves the full kit gba (sw+lv2) Lisp input list via tools/ci/check-machines.py and lowers all 16 parts
   under --max-committed-mib 200 --memory --workers 1, verifying exit 0 and <= 200 MiB committed memory.
"""

import argparse
import importlib.util
import re
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def load_check_machines():
    spec = importlib.util.spec_from_file_location('check_machines', ROOT / 'tools/ci/check-machines.py')
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument('--ctil', required=True)
    ap.add_argument('--cmake', default='cmake')
    ap.add_argument('--out', required=True, type=Path)
    args = ap.parse_args()

    out = args.out.resolve()
    out.mkdir(parents=True, exist_ok=True)
    probe = out / 'probe.lisp'
    probe.write_text(
        "(in-package :cl-user)\n"
        "(defvar *x* (make-array 4194304 :element-type '(unsigned-byte 8) :initial-element 0))\n"
        "(dotimes (i 4194304) (when (= (logand i 4095) 0) (setf (aref *x* i) 1)))\n",
        encoding='utf-8',
    )

    # 1. Negative test: 1 MiB ceiling must fail with exit 2.
    bad = subprocess.run(
        [args.ctil, '--max-committed-mib', '1', '--eval', str(probe)],
        capture_output=True,
        text=True,
    )
    if bad.returncode != 2 or 'exceeded --max-committed-mib 1' not in bad.stderr:
        print(
            f'ctil_committed_200m: expected exit 2 on --max-committed-mib 1, got {bad.returncode}:\n'
            f'{bad.stdout}{bad.stderr}',
            file=sys.stderr,
        )
        return 1

    # 2. Full kit gba (sw+lv2) 16-part lowering must fit strictly inside <= 200 MiB committed memory.
    cm = load_check_machines()
    script = out / 'resolve.cmake'
    script.write_text(cm.RESOLVE_CMAKE, encoding='utf-8')
    mdir, files, why = cm.resolve(ROOT, args.cmake, out, script, 'gba', 'sw+lv2', 240)
    if why:
        print(f'ctil_committed_200m: resolve gba sw+lv2 failed: {why}', file=sys.stderr)
        return 1

    kit_dir = out / 'kit'
    kit_dir.mkdir(parents=True, exist_ok=True)
    kit_c = kit_dir / 'kit.c'
    cmd = [
        args.ctil,
        '--max-committed-mib', '200',
        '--memory',
        '--workers', '1',
        '--emit-parts', '16',
        '--emit', str(kit_c),
        '-R', 'lv2',
        '--prefix', 'kit',
        *files,
    ]
    res = subprocess.run(cmd, cwd=mdir, capture_output=True, text=True)
    if res.returncode != 0:
        print(
            f'ctil_committed_200m: kit gba (sw+lv2) failed with exit {res.returncode}:\n'
            f'{res.stdout}{res.stderr}',
            file=sys.stderr,
        )
        return 1

    if not kit_c.is_file() or not (kit_dir / 'kit_shared.h').is_file():
        print('ctil_committed_200m: expected kit.c and kit_shared.h to be emitted', file=sys.stderr)
        return 1

    for step in ('the program is read and evaluated', 'it is lowered', 'it is written'):
        m = re.search(rf'ctil-memory: {re.escape(step)}: ([^\n]+)', res.stderr)
        if not m:
            print(f'ctil_committed_200m: missing --memory line for "{step}":\n{res.stderr}', file=sys.stderr)
            return 1
        line = m.group(1)
        m_most = re.search(r'([0-9.]+) MiB at the most', line)
        if m_most and float(m_most.group(1)) > 200.0:
            print(f'ctil_committed_200m: peak RSS {m_most.group(1)} MiB > 200 MiB:\n{res.stderr}', file=sys.stderr)
            return 1
        m_64k = re.search(r'\(([0-9.]+) MiB peak\)', line)
        if m_64k and float(m_64k.group(1)) > 200.0:
            print(f'ctil_committed_200m: 64K-committed peak {m_64k.group(1)} MiB > 200 MiB:\n{res.stderr}',
                  file=sys.stderr)
            return 1

    print(res.stderr, end='')
    return 0


if __name__ == '__main__':
    sys.exit(main())
