#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""check-machines.py's host functions: what a kit's C calls and its resolute does not have (hosts_missing), on a small
tree where unix.h declares four functions and a console defines some of them."""

import importlib.util
import sys
import tempfile
from pathlib import Path

sys.dont_write_bytecode = True
ROOT = Path(__file__).resolve().parents[2]
spec = importlib.util.spec_from_file_location('check_machines', ROOT / 'tools/ci/check-machines.py')
cm = importlib.util.module_from_spec(spec)
spec.loader.exec_module(cm)

DECLARED = ''.join(f'int CTIL_N(host_{n})(int);\n' for n in ('own', 'shared', 'body', 'lost'))
TREE = {
    'unix/unix.h': DECLARED,
    'common/ctilrt.h': '',
    'console/conhost.h': '#include "unix.h"\nint CTIL_N(host_shared)(int a) { return a; }\n'
    '#ifndef CTIL_HOST_BODY_HOST_BODY\nint CTIL_N(host_body)(int a) { return a; }\n#endif\n',
    'lv2/lv2.c': '#include "conhost.h"\n/* int CTIL_N(host_lost)(int a) { } */\nint CTIL_N(host_own)(int (*f)(int))\n{\n\treturn f(1);\n}\n',
    'horizon/horizon.c': '#include "conhost.h"\n',
    'dos/dos.c': 'int CTIL_N(host_lost)(int a) { return a; }\n',
}
KIT = '''static int f_a_1(int a);
static int f_dead_2(int a);
static int f_dead_3(int a);
static int f_a_1(int a)
{
	return kit_host_own(a) + kit_host_shared(a) + kit_host_body(a)%s;
}

static int f_dead_2(int a)
{
	return kit_host_unheard(a);
}

static int f_dead_3(int a)
{
	return f_dead_2(a);
}

int kit_run(void)
{
	return f_a_1(1);
}
'''


def main() -> int:
    bad = []
    with tempfile.TemporaryDirectory(prefix='xspe-test-cm-hosts-') as td:
        root = Path(td)
        for rel, text in TREE.items():
            path = root / 'tools/ctil/resolute' / rel
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(text, encoding='utf-8')
        for what, more, resolute, want in (
            ('all there, and a call that nothing reaches', '', 'lv2', []),
            ('declared, and no file of the kit defines it', ' + kit_host_lost(a)', 'lv2', ['host_lost']),
            ('the other console has less', '', 'horizon', ['host_own']),
            ('declared is enough for unix', ' + kit_host_lost(a)', 'unix', []),
            ('not declared for unix', ' + kit_host_new(a)', 'unix', ['host_new']),
        ):
            kit = root / 'kit.c'
            kit.write_text(KIT % more, encoding='utf-8')
            got = cm.hosts_missing(root, kit, resolute)
            if got != want:
                bad.append(f'FAIL: {what}: {got}, not {want}')
    for gpu, want in (('sw+lv2', 'lv2'), ('rsx+lv2+lisp', 'lv2'), ('sw+horizon', 'horizon'), ('vk+none', 'unix'), ('sw', None)):
        if cm.resolute_of(gpu) != want:
            bad.append(f'FAIL: the resolute of {gpu} is {cm.resolute_of(gpu)}, not {want}')
    for resolute in cm.CONSOLES:
        if not any(resolute in gpu.split('+') and not cm.may_recompile(gpu) for _, gpu, _ in cm.DEFAULT_CASES):
            bad.append(f'FAIL: no default case asks for the host functions of {resolute}')
    print('\n'.join(bad) or 'PASS')
    return 1 if bad else 0


if __name__ == '__main__':
    sys.exit(main())
