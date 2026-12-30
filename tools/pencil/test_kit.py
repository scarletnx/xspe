#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""test_kit.py CTIL - kit.lisp on a made-up tree: a file that is called, one that registers its function through a
hook as it loads, one that nothing uses. The JSON says which is which."""

import json
import sys
import tempfile
from pathlib import Path

sys.dont_write_bytecode = True
import follow
import kit

TREE = {
    'src/core/package.lisp': '(defpackage :core (:use :cl))\n',
    'src/core/called.lisp': '(in-package :core)\n(defun toy-helper () 1)\n',
    'src/core/table.lisp': '''(in-package :core)\n(defvar *toy-hooks* nil)
(defun toy-register (name fn) (push (cons name fn) *toy-hooks*))
(defun toy-run () (+ (toy-helper) (length *toy-hooks*)))
''',
    # the shape that was missed: the file's own function, handed on inside EVAL-WHEN
    'src/core/hooked.lisp': '''(in-package :core)\n(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; "(" in a comment, and #\\( in the code
  (defun toy-fuse (x) (if (eql x #\\() x nil))
  (toy-register :fuse #'toy-fuse))
''',
    'src/core/loose.lisp': '''(in-package :core)\n(let ((syms '(toy-lonely)))
  (export syms))
(defun toy-lonely () "called by (toy-lonely) nowhere" 2)
''',
}


def main():
    ctil = Path(sys.argv[1]).resolve()
    with tempfile.TemporaryDirectory(prefix='pencil-test-') as tmp:
        root, work = Path(tmp) / 'tree', Path(tmp) / 'work'
        work.mkdir()
        for name, text in TREE.items():
            (root / name).parent.mkdir(parents=True, exist_ok=True)
            (root / name).write_text(text, encoding='utf-8')
        facts = {'*w-root*': kit.q(str(root) + '/'), '*w-files*': kit.ql(list(TREE)), '*w-own*': "'()",
                 '*w-own-first*': kit.q('src/sys/toy/'), '*w-guests*': "'()", '*w-maker*': kit.q(''), '*w-title*': kit.q('A\tToy\r\x01\x1f'),
                 '*w-mode*': kit.q('hle'), '*w-kit*': kit.q('toy'), '*w-commit*': kit.q('0')}
        svg, data = kit.draw(ctil, [root / n for n in TREE], facts, work, 'tools/ci/undefined-names.lisp', 60)
    got = json.loads(data)
    want = {'loose': ['loose:src/core/loose.lisp'], 'registered': ['registered:src/core/hooked.lisp']}
    bad = [f'{key}: {got.get(key)}, not {ids}' for key, ids in want.items() if got.get(key) != ids]
    hooked = [(n.get('name'), n.get('by')) for n in got['nodes'] if n['group'] == 'registered']
    if hooked != [('toy-fuse', 'toy-register')]:
        bad.append(f'the registered node says {hooked}')
    if 'registered by toy-register' not in svg:
        bad.append('the SVG does not name the registrar')
    if got['title'] != 'A\tToy\r\x01\x1f':  # json.loads above refuses a control character written as it is
        bad.append(f'the title reads back as {got["title"]!r}')
    links = [(x['from'], x['to'], x['how']) for x in got['links']]
    if links != sorted(links):
        bad.append(f'the links are not in order: {links}')
    form = '(definsn x ; a ( in a comment\n  #| and ) |# (when (eql c #\\() ")" \\)))'
    if follow.form_end(form + ' (next)', 0) != len(form):
        bad.append(f'follow.form_end stops at {follow.form_end(form + " (next)", 0)}, not {len(form)}')
    if bad:
        raise SystemExit('test_kit: ' + '; '.join(bad))
    print('test_kit: ok')
    return 0


if __name__ == '__main__':
    sys.exit(main())
