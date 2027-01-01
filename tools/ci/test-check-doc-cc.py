#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""tools/ci/check-doc-cc.py self-tests (test ci_check_doc_cc): a recipe by the system's compiler is refused, one that
says why with the issue is taken, and the list of what is left may only shrink. Prints OK, or each failing case."""

import importlib.util
import subprocess
import sys
import tempfile
from pathlib import Path

CHECK = Path(__file__).resolve().parent / 'check-doc-cc.py'
spec = importlib.util.spec_from_file_location('check_doc_cc', CHECK)
mod = importlib.util.module_from_spec(spec)
spec.loader.exec_module(mod)

bad = []


def page(name, text, want):
    got = [at for at, _ in mod.refused(text)]
    if got != want:
        bad.append(f'{name}: lines {got}, not {want}')


def sh(*lines):
    return '```sh\n' + '\n'.join(lines) + '\n```\n'


for name, line in (('cc', 'cc -O2 @build/menu.rsp -o xspe'), ('a version', 'clang-23 -c a.c'), ('a cross cc', 'x86_64-w64-mingw32-clang -o a.exe a.c'),
                   ('a path', '/usr/bin/gcc a.c'), ('a variable', '$CC -O2 a.c'), ('a prompt', '$ gcc -o a a.c'),
                   ('the second command', 'ctil --emit a.c a.lisp && cc -std=c99 -c a.c'), ('exec', 'exec clang -o a a.c'),
                   ('cmake', 'cmake -S . -B b -DCMAKE_C_COMPILER=clang'), ('cmake, typed', 'cmake -S . -B b -DCMAKE_C_COMPILER:STRING="gcc"'),
                   ('cmake, a path', 'cmake -B b -D CMAKE_C_COMPILER=/opt/llvm/bin/clang'), ('the kit', 'cmake -B b -DXSPE_KIT_CC=cc'),
                   ('the tools', 'cmake -B b -DXSPE_TOOLS_CC=cc'), ('the environment', 'CC=clang cmake -B b')):
    page(name, sh(line), [2])
    page(name + ', with its reason', 'xcc does not write for it yet (#6851).\n\n' + sh(line), [])
for name, line in (('xcc', 'xcc -O2 @build/menu.rsp -o xspe'), ('the tree\'s xcc', 'build/tools/xcc/xcc -O2 a.c -o a'),
                   ('cmake with xcc', 'cmake -B b -DCMAKE_C_COMPILER=xcc'), ('the kit by xcc', 'cmake -B b -DXSPE_KIT_CC=xcc'),
                   ('a comment', '# cc -O2 a.c'), ('a question', 'cc --version'), ('a file\'s name', 'ls src/cc -o'),
                   ('ccache', 'cmake -B b -DCMAKE_C_COMPILER_LAUNCHER=ccache')):
    page(name, sh(line), [])
page('the next line', sh('cmake -S . -B b \\', '  -DCMAKE_C_COMPILER=clang', 'cc -c a.c'), [2, 4])
page('indented', 'Text:\n\n    cc -o a a.c\n', [3])
page('the reason after it', sh('cc -c a.c') + '\nFor the Switch, which xcc does not write for (#6851).\n', [])
page('a reason in the block', sh('# not by xcc yet, #6851', 'cc -c a.c'), [])
page('a reason too far away', 'See #6851.\n\nAnother paragraph.\n\n' + sh('cc -c a.c'), [6])
page('a sentence, a table, a span', 'It took `cc -O2 a.c` 3 s.\n\n| `cc` | `-DXSPE_KIT_CC=cc` |\n', [])

with tempfile.TemporaryDirectory() as tmp:
    root = Path(tmp)
    (root / 'tools/ci').mkdir(parents=True)
    git = ['git', '-C', tmp]
    subprocess.run(git + ['init', '-q'], check=True)
    (root / 'a.md').write_text(sh('cc -c a.c', 'cc -c b.c'))
    subprocess.run(git + ['add', '.'], check=True)

    def tree(name, want_status, want=''):
        r = subprocess.run([sys.executable, str(CHECK), tmp], capture_output=True, text=True)
        if r.returncode != want_status or want not in r.stdout:
            bad.append(f'{name}: {r.returncode}, {r.stdout!r} {r.stderr!r}')

    tree('two commands', 1, 'a.md:3: ')
    subprocess.run([sys.executable, str(CHECK), '--update', tmp], check=True, capture_output=True)
    tree('both in the list', 0)
    (root / 'a.md').write_text(sh('cc -c a.c'))
    tree('the list is longer than what is left', 1, 'a.md has 1 such commands, not 2')
    (root / 'a.md').write_text(sh('cc -c a.c', 'cc -c b.c', 'cc -c c.c'))
    tree('one more than the list has', 1, 'a.md:4: ')

print('\n'.join(bad) if bad else 'OK')
sys.exit(1 if bad else 0)
