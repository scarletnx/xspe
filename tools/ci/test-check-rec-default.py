#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Unit tests for tools/ci/check-rec-default.py (test ci_check_rec_default)."""

import importlib.util
import sys
import tempfile
from pathlib import Path

sys.dont_write_bytecode = True
HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]

spec = importlib.util.spec_from_file_location('check_rec_default', HERE / 'check-rec-default.py')
checker = importlib.util.module_from_spec(spec)
spec.loader.exec_module(checker)


BASE_FILES = {
    'src/isa/x86/cpuhost.cmake': (
        'set(XSPE_CPU_HOST_NAMES x86 i386)\n'
        'set(XSPE_CPU_HOST_REC_FAMILY_x86 x86)\n'
        'set(XSPE_CPU_HOST_REC_FAMILY_i386 x86)\n'
    ),
    'src/isa/ppc/cpuhost.cmake': (
        'set(XSPE_CPU_HOST_REC_FAMILY_ppc ppc)\n'
    ),
    'src/isa/a32/package.lisp': '(defpackage :isa.a32 (:use :cl))\n',
    'src/isa/a32/state.lisp': '(in-package :isa.a32)\n(defisa a32 :width 32 :endian :little :state a32)\n',
    'src/isel/x86.lisp': '(in-package :isel)\n(define-isel-host :x86)\n',
    'src/isel/i386.lisp': '(in-package :isel)\n(define-isel-host :i386)\n',
    'src/isel/ppc.lisp': '(in-package :isel)\n(define-isel-host :ppc)\n',
    'src/rec/guest.lisp': '(in-package :rec)\n',
    'src/rec/emitx86.lisp': '(in-package :rec)\n',
    'src/rec/emitppc.lisp': '(in-package :rec)\n',
    'cmake/pairplans.cmake': 'set(XSPE_AUTO_PAIR_ISAS_a32 a32)\n',
    'cmake/recpairs.cmake': 'set(XSPE_REC_NO_HOST_a32 i386)\n',
}


def with_tree(files: dict[str, str], fn):
    with tempfile.TemporaryDirectory(prefix='xspe-test-rec-default-') as td:
        root = Path(td)
        for rel, text in {**BASE_FILES, **files}.items():
            p = root / rel
            p.parent.mkdir(parents=True, exist_ok=True)
            p.write_text(text, encoding='utf-8')
        return fn(root)


def main() -> int:
    cases: list[tuple[str, bool]] = []

    def add(name: str, ok: bool):
        cases.append((name, bool(ok)))

    # 1. Preceding comment issue ref passes
    _, errs = with_tree({
        'src/sys/toy/machine.cmake': (
            'set(XSPE_MACHINE_MODES hle lle)\n'
            'set(XSPE_MACHINE_REC a32)\n'
            '# onto PowerPC interpreted by default (#6170)\n'
            'set(XSPE_MACHINE_REC_ON_REQUEST_ppc "not run on ppc yet")\n'
            'if(XSPE_MODE STREQUAL "lle")\n'
            '    set(XSPE_MACHINE_REC)\n'
            '    set(XSPE_MACHINE_NO_REC_WHY "lle interprets")\n'
            'endif()\n'
        ),
    }, checker.check_repo)
    add('preceding comment issue ref passes', errs == [])

    # 2. Inline issue ref inside value string passes
    _, errs = with_tree({
        'src/sys/toy/machine.cmake': (
            'set(XSPE_MACHINE_REC a32)\n'
            'set(XSPE_MACHINE_REC_ON_REQUEST_ppc "11% slower on ppc (#3927)")\n'
        ),
    }, checker.check_repo)
    add('value string issue ref passes', errs == [])

    # 3. Trailing inline comment issue ref passes
    _, errs = with_tree({
        'src/sys/toy/machine.cmake': (
            'set(XSPE_MACHINE_REC a32)\n'
            'set(XSPE_MACHINE_REC_ON_REQUEST_ppc "not measured yet") # tracked in #6170\n'
        ),
    }, checker.check_repo)
    add('trailing inline comment issue ref passes', errs == [])

    # 4. Missing issue ref is rejected
    _, errs = with_tree({
        'src/sys/toy/machine.cmake': (
            'set(XSPE_MACHINE_REC a32)\n'
            '# onto PowerPC the interpreter is the default\n'
            'set(XSPE_MACHINE_REC_ON_REQUEST_ppc "it has not run on a PowerPC machine yet")\n'
        ),
    }, checker.check_repo)
    add('missing issue ref rejected',
        len(errs) == 1 and 'src/sys/toy/machine.cmake:3' in errs[0] and 'XSPE_MACHINE_REC_ON_REQUEST_ppc' in errs[0])

    # 5. Issue ref separated by blank line is rejected (not immediately preceding comment block)
    _, errs = with_tree({
        'src/sys/toy/machine.cmake': (
            '# unrelated comment (#6170)\n\n'
            'set(XSPE_MACHINE_REC_ON_REQUEST_ppc "unreferenced")\n'
        ),
    }, checker.check_repo)
    add('distant comment separated by blank line rejected',
        len(errs) == 1 and 'has no issue reference' in errs[0])

    # 6. Commented-out REC_ON_REQUEST is ignored
    _, errs = with_tree({
        'src/sys/toy/machine.cmake': (
            '# set(XSPE_MACHINE_REC_ON_REQUEST_ppc "old note")\n'
            'set(XSPE_MACHINE_REC a32)\n'
        ),
    }, checker.check_repo)
    add('commented-out REC_ON_REQUEST ignored', errs == [])

    # 7. Empty reason string is rejected
    _, errs = with_tree({
        'src/sys/toy/machine.cmake': (
            '# (#6170)\n'
            'set(XSPE_MACHINE_REC_ON_REQUEST_ppc "")\n'
        ),
    }, checker.check_repo)
    add('empty reason rejected',
        len(errs) == 1 and 'empty reason string' in errs[0])

    # 8. Unknown host is rejected
    _, errs = with_tree({
        'src/sys/toy/machine.cmake': (
            '# (#6170)\n'
            'set(XSPE_MACHINE_REC_ON_REQUEST_bogus "not a host")\n'
        ),
    }, checker.check_repo)
    add('unknown host rejected',
        len(errs) == 1 and 'unknown CPU host' in errs[0])

    # 9. Matrix derivation matches recpairs + modes + REC_ON_REQUEST
    hosts, rows = with_tree({
        'src/sys/toy/machine.cmake': (
            'set(XSPE_MACHINE_MODES hle lle)\n'
            'set(XSPE_MACHINE_REC a32)\n'
            '# (#6170)\n'
            'set(XSPE_MACHINE_REC_ON_REQUEST_ppc "not run on ppc yet")\n'
            'if(XSPE_MODE STREQUAL "lle")\n'
            '    set(XSPE_MACHINE_REC)\n'
            '    set(XSPE_MACHINE_NO_REC_WHY "lle interprets")\n'
            'endif()\n'
        ),
        'src/sys/plain/machine.cmake': 'set(XSPE_GUESTS none)\n',
    }, checker.build_matrix)
    by_key = {(r['machine'], r['mode']): r for r in rows}
    hle = by_key[('toy', 'hle')]
    lle = by_key[('toy', 'lle')]
    plain = by_key[('plain', 'hle')]
    add('synthetic matrix statuses match',
        hosts == ['x86', 'i386', 'ppc']
        and hle['cells']['x86']['status'] == 'recompiled'
        and hle['cells']['x86']['pairs'] == ['a32x86']
        and hle['cells']['i386']['status'] == 'no_pair'
        and hle['cells']['ppc']['status'] == 'on_request'
        and hle['cells']['ppc']['pairs'] == ['a32ppc']
        and lle['cells']['x86']['status'] == 'no_rec'
        and plain['cells']['x86']['status'] == 'no_rec')

    # 10. Real repository passes (without pinning today's machine list so fixing one stays green)
    live_entries, live_errs = checker.check_repo(ROOT)
    add('live repo passes with issue refs on all REC_ON_REQUEST entries',
        live_errs == []
        and all(e['issues'] for e in live_entries))

    # 11. Undefined variables in bare if(VAR) evaluate False (matching CMake)
    _, rows_undef = with_tree({
        'src/sys/undef/machine.cmake': (
            'if(UNDEF_FEATURE_FLAG)\n'
            '    set(XSPE_MACHINE_REC wrong)\n'
            'endif()\n'
            'if(NOT UNDEF_FEATURE_FLAG)\n'
            '    set(XSPE_MACHINE_REC a32)\n'
            'endif()\n'
        ),
    }, checker.build_matrix)
    add('undefined if(VAR) is False and if(NOT VAR) is True',
        len(rows_undef) == 1
        and rows_undef[0]['rec'] == ['a32']
        and rows_undef[0]['cells']['x86']['status'] == 'recompiled')

    fails = 0
    for name, ok in cases:
        if not ok:
            print(f'FAIL: {name}', file=sys.stderr)
            fails += 1
    print(f'test-check-rec-default: {len(cases) - fails}/{len(cases)} passed')
    return 1 if fails else 0


if __name__ == '__main__':
    sys.exit(main())
