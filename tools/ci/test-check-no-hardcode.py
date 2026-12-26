#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Unit tests for tools/ci/check-no-hardcode.py."""

import os
import subprocess
import sys
import tempfile

SCRIPT = os.path.join(os.path.dirname(os.path.abspath(__file__)), 'check-no-hardcode.py')


def write(root, rel, text):
    p = os.path.join(root, rel)
    os.makedirs(os.path.dirname(p), exist_ok=True)
    with open(p, 'w', encoding='utf-8') as fh:
        fh.write(text)


def run(root, *extra):
    return subprocess.run([sys.executable, SCRIPT, *extra, root], capture_output=True, text=True)


def main():
    with tempfile.TemporaryDirectory() as d:
        # 1. Clean tree passes: comments, block comments, docstrings, symbolic :work-ns,
        #    :wait-ns inside :syncs, and non-toggle *mx-tex-apart* in nvgpu/puller.lisp are ignored.
        write(d, 'tools/ci/hardcoded-choices-left.txt', '# empty\n')
        write(
            d,
            'src/a.lisp',
            '; (defunit ignored :work-ns 12345)\n'
            '#| (defparameter *ignored-apart* 0) #| (defvar *nested-apart* 0) |# |#\n'
            '(defun doc () "mentions (defunit x :work-ns 999) and (defglobal *doc-apart* 0)" 0)\n'
            '(defunit ok :body ok-step :work-ns +measured-ns+ :syncs ((s :wait-ns 15000)))\n',
        )
        write(
            d,
            'src/dev/gpu/nvgpu/puller.lisp',
            '(defparameter *mx-tex-apart* 0 "1: no page of RT touches last texture")\n',
        )
        r = run(d)
        assert r.returncode == 0, f'clean tree failed: {r.stderr}'

        # 2. Unbaselined numeric :work-ns in defunit and UNIT-DECLARE are rejected
        for form in (
            '(defunit gpu :body gpu-step :role :compute :work-ns 150000 :switches 1)\n',
            '(core:defunit gpu :body gpu-step :work-ns #x1000)\n',
            '(funcall (find-symbol "UNIT-DECLARE" :core) \'snd \'(:body snd-step :work-ns 35000))\n',
        ):
            write(d, 'src/a.lisp', form)
            r = run(d)
            assert r.returncode != 0 and 'exceeds baseline 0' in r.stderr, (
                f'expected refusal for {form!r}: stdout={r.stdout!r} stderr={r.stderr!r}'
            )

        # 3. Unbaselined *-apart* global toggles (defglobal, defparameter, defvar, escaped symbol) are rejected
        for form in (
            '(defglobal *foo-apart* 0)\n',
            '(defparameter *bar-apart* 0)\n',
            '(defvar *baz-apart* 0)\n',
            '(defparameter |*QUX-APART*| 0)\n',
        ):
            write(d, 'src/a.lisp', form)
            r = run(d)
            assert r.returncode != 0 and 'exceeds baseline 0' in r.stderr, (
                f'expected *-apart* refusal for {form!r}: stdout={r.stdout!r} stderr={r.stderr!r}'
            )

        # 4. --update refuses rising counts when hardcoded-choices-left.txt already exists
        write(d, 'src/a.lisp', '(defunit gpu :body gpu-step :work-ns 150000)\n')
        r = run(d, '--update')
        assert r.returncode != 0 and 'lowers counts only' in r.stderr, (
            f'expected --update to refuse rise: {r.stderr}'
        )

        # 5. Initializing baseline (when left file absent) or matching an existing baseline passes
        os.remove(os.path.join(d, 'tools/ci/hardcoded-choices-left.txt'))
        write(
            d,
            'src/a.lisp',
            '(defparameter *gpu-apart* 0)\n'
            '(defunit gpu :body gpu-step :apart (= *gpu-apart* 1) :work-ns 150000)\n',
        )
        r = run(d, '--update')
        assert r.returncode == 0, f'initial --update failed: {r.stderr}'
        r = run(d)
        assert r.returncode == 0, f'baseline pass failed: {r.stderr}'

        # 6. Growing from 2 to 3 is refused
        write(
            d,
            'src/a.lisp',
            '(defparameter *gpu-apart* 0)\n'
            '(defparameter *spu-apart* 0)\n'
            '(defunit gpu :body gpu-step :apart (= *gpu-apart* 1) :work-ns 150000)\n',
        )
        r = run(d)
        assert r.returncode != 0 and '3 hardcoded choice(s) exceeds baseline 2' in r.stderr, (
            f'expected grow refusal: {r.stderr}'
        )

        # 7. Shrinking from 2 to 1 without --update is refused (strict downward ratchet)
        write(d, 'src/a.lisp', '(defunit gpu :body gpu-step :work-ns +measured-ns+)\n(defparameter *gpu-apart* 0)\n')
        r = run(d)
        assert r.returncode != 0 and '1 hardcoded choice(s) is below baseline 2' in r.stderr, (
            f'expected shrink-update prompt: {r.stderr}'
        )
        r = run(d, '--update')
        assert r.returncode == 0, f'shrink --update failed: {r.stderr}'
        r = run(d)
        assert r.returncode == 0, f'post-shrink pass failed: {r.stderr}'

        # 8. Removing the last entry drops the file from hardcoded-choices-left.txt on --update
        write(d, 'src/a.lisp', '(defunit gpu :body gpu-step :work-ns +measured-ns+)\n')
        r = run(d)
        assert r.returncode != 0 and '0 hardcoded choice(s) is below baseline 1' in r.stderr, (
            f'expected zero-shrink prompt: {r.stderr}'
        )
        r = run(d, '--update')
        assert r.returncode == 0, f'zero-shrink --update failed: {r.stderr}'
        r = run(d)
        assert r.returncode == 0, f'empty post-shrink pass failed: {r.stderr}'
        left_text = open(os.path.join(d, 'tools/ci/hardcoded-choices-left.txt'), encoding='utf-8').read()
        assert 'src/a.lisp' not in left_text, f'stale entry left in baseline: {left_text!r}'

    print('test-check-no-hardcode: PASS')
    return 0


if __name__ == '__main__':
    sys.exit(main())
