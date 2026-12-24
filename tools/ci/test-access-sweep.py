#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""tools/ci/access-sweep.py CTIL on a toy machine (test ci_access_sweep): the same decode written another way passes, and
each planted fault is found, also behind a state that only a chip's or the CPU's fields bring about. What the sweep cannot
vary is no pass. Prints OK, or each case that differs."""
import concurrent.futures
import subprocess
import sys
import tempfile
from pathlib import Path

sys.dont_write_bytecode = True  # the source tree stays as it is
HERE = Path(__file__).resolve().parent
PRELUDE = HERE.parents[1] / 'tools/ctil/lisp/prelude.lisp'

CORE = """(defpackage :core (:use :cl) (:export #:u8 #:u16 #:u32 #:mem-read #:mem-write #:build-case))
(in-package :core)
(deftype u8 () '(unsigned-byte 8))
(deftype u16 () '(unsigned-byte 16))
(deftype u32 () '(unsigned-byte 32))
(defun host-mem-read8 (a) a)
(defun host-mem-read16 (a) a)
(defun host-mem-write8 (a v) (list a v))
(defun mem-read (n a) (if (= n 8) (host-mem-read8 a) (host-mem-read16 a)))
(defun mem-write (n a v) (when (= n 8) (host-mem-write8 a v)))
(defparameter *features* '(:hle :interp))
(defmacro build-case (&rest clauses)
  (cons 'progn (cdr (find-if (lambda (c) (or (eq (car c) t) (member (car c) *features*))) clauses))))
"""
# the build's words, as cmake writes them, and the watch of code lines that DEFINE-CODE-WATCH makes
BUILD = """(in-package :core)
(setq *features* '(:hle :interp))
"""
WATCH = """(in-package :toy)
(defparameter *code-lines* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *code-dirty* (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *code-ndirty* 0)
(defparameter *code-overflow* 0)
(defun code-line-check (p)
  (let ((ln (logand (ash p -8) 15)))
    (when (/= (aref *code-lines* ln) 0)
      (setf (aref *code-lines* ln) 0)
      (if (< *code-ndirty* 4)
          (setf (aref *code-dirty* *code-ndirty*) ln *code-ndirty* (+ *code-ndirty* 1))
          (setq *code-overflow* 1)))))
(defmacro toy-store (a v) `(progn (build-case (:interp nil) (t (code-line-check ,a))) (mem-write 8 ,a ,v)))
"""
CHIP = """(defpackage :toy (:use :cl :core))
(in-package :toy)
(defstruct (chip (:conc-name chip-))
  (enable 0 :type u8) (flags 0 :type u8) (port 0 :type u8)
  (regs (make-array 4 :element-type 'u8 :initial-element 0) :type (simple-array u8 (4))))
(defstruct (cpu (:conc-name cpu-)) (irq 0 :type u8) (out 0 :type u8) (dir 0 :type u8))
(defparameter *chip* (make-chip))
(defparameter *cpu* (make-cpu))
(defun chip-irq-p (c) (if (/= (logand (chip-enable c) (chip-flags c)) 0) 1 0))
(defun chip-out (c) (chip-port c))
(defun chip-read (c r) (setf (chip-flags c) 0) r)
(defun chip-kick (c) (setf (chip-flags c) 0) nil)
(defun chip-busy-p (r) (chip-kick *chip*) (= r 1))
(defun chip-place (r) (logand r 3))
(declaim (type (simple-array u8 (1)) *pair*))
(defparameter *pair* (make-array 1 :element-type 'u8 :initial-element 5))
(defun toy-low-p (a) (< a #xD00))
"""
BUS = """(in-package :toy)
(declaim (type u8 *latch* *column* *ctrl*) (type (simple-array u8 (10)) *keys*) (type (simple-array u8 (16384)) *video*))
(defparameter *latch* 0)
(defparameter *column* 0)
(defparameter *ctrl* 0)
(defparameter *loose* 0)
(defparameter *keys* (make-array 10 :element-type 'u8 :initial-element 0))
(defparameter *video* (make-array 16384 :element-type 'u8 :initial-element 0))
(defun toy-bank () (let* ((cpu *cpu*) (out (cpu-out cpu))) (logand out (cpu-dir cpu) 3)))
;;; BY HAND (#1): the decode
(defun io-write8 (a v)
  (declare (type u16 a) (type u8 v))
  (setf (aref *keys* (mod a 10)) v)
  nil)
(defun toy-read8 (a)
  (declare (type u16 a))
  (cond ((< a #x400) (mem-read 8 a))
        ((< a #x600) (if (= (chip-irq-p *chip*) 1) #x11 #x22))
        ((< a #x800) (chip-read *chip* (logand a 3)))
        ((< a #xA00) (if (= (chip-out *chip*) #x5A) (mem-read 8 (+ a #x20000)) #xFF))
        ((< a #xC00) (if (= (toy-bank) 3) (mem-read 8 (+ a #x10000)) #xFF))
        ((< a #xD00) (aref *keys* *column*))
        (t *latch*)))
(defun toy-read16 (a)
  (declare (type u16 a))
  (if (< a #x3FF) (logior (ash (toy-read8 a) 8) (toy-read8 (+ a 1))) #xFFFF))
(defun toy-write8 (a v)
  (declare (type u16 a) (type u8 v))
  (cond ((= a #x003) (when (= v 2) (chip-kick *chip*)))
        ((= a #x007) (when (logbitp 6 v) (chip-kick *chip*)))
        ((< a #x400) (setf (aref *video* (* a 8)) v))
        ((>= a #xE00) (toy-store a v))
        ((= a #x500) (when (= v #x39) (chip-kick *chip*)))
        ((= a #x501) (setq *ctrl* (logand v #x19)))
        ((= a #x502) (setf (aref *keys* 3) v)))
  nil)
"""
GONE = BUS[BUS.index('(defun io-write8'):BUS.index('(defun toy-read8')]

TO_LOAD = """(defun toy-load (width a)
  (declare (type u8 width) (type u16 a))
  (case width (8 (toy-read8 a)) (16 (logand *latch* 3)) (t (logand (* a 257) #xFFFF))))
"""
TO_PORT = "(defun toy-port-write (v) (declare (type u8 v)) (setf (aref *keys* 3) (if (= v #x40) 1 0)) nil)\n"

# name, what is replaced in the old text, in the new text, options, exit code, a piece of the output
CASES = [
    ('the same text', [], [], [], 0, 'no difference'),
    ('a wide access in one piece', [], [('(logior (ash (toy-read8 a) 8) (toy-read8 (+ a 1)))', '(mem-read 16 a)')], [], 0, 'no difference'),
    ('a wide access the wrong way round', [],
     [('(logior (ash (toy-read8 a) 8) (toy-read8 (+ a 1)))', '(logior (toy-read8 a) (ash (toy-read8 (+ a 1)) 8))')], [], 1, 'in toy-read16'),
    ('a reader asked twice', [], [('(if (= (chip-out *chip*) #x5A)', '(if (and (= (chip-out *chip*) #x5A) (= (chip-out *chip*) #x5A))')],
     [], 0, 'no difference'),
    ('a chip read twice', [], [('(chip-read *chip* (logand a 3))', '(progn (chip-read *chip* 0) (chip-read *chip* (logand a 3)))')],
     [], 1, 'in toy-read8'),
    ('a line that two fields of a chip raise', [], [('(if (= (chip-irq-p *chip*) 1) #x11 #x22)', '#x22')], [], 1, 'in toy-read8'),
    ('a slot register behind a reader', [], [('(chip-out *chip*) #x5A', '(chip-out *chip*) #x5B')], [], 1, 'in toy-read8'),
    ('a bank in fields of the CPU under a local name', [], [('(= (toy-bank) 3)', '(= (toy-bank) 9)')], [], 1, 'in toy-read8'),
    ('an index over its whole range', [], [('(aref *keys* *column*)', '(aref *keys* (min *column* 8))')], [], 1, '*column* is below 10'),
    ('a value written that the text names', [], [('(= v #x39)', '(= v #x3A)')], [], 1, 'in toy-write8'),
    ('a small value written', [], [('(= v 2)', '(= v 4)')], [], 1, 'in toy-write8'),
    ('a small value written, that no text names', [], [('(when (= v 2) (chip-kick *chip*))', '(when (= (logand v 63) 34) (chip-kick *chip*))')],
     [], 1, 'in toy-write8'),
    ('a single bit written', [], [('(logbitp 6 v)', '(logbitp 5 v)')], [], 1, 'in toy-write8'),
    ('an address after the size', [('(defun toy-read16 (a)', '(defun toy-read16 (bytes a)')],
     [('(defun toy-read16 (a)', '(defun toy-read16 (bytes a)'), ('(ash (toy-read8 a) 8)', '(ash (toy-read8 a) 7)')], [], 1, 'in toy-read16'),
    ('a function with one answer', [('(defun toy-write8', '(defun toy-peek8 (a) (declare (type u16 a)) (logand a 0))\n(defun toy-write8')],
     [('(defun toy-write8', '(defun toy-peek8 (a) (declare (type u16 a)) (logand a 0))\n(defun toy-write8')], [], 1,
     'NO PASS: the same answer for every address'),
    ('a function that is gone stored something', [], [(GONE, '')], [], 0, 'gone: io-write8'),
    ('a byte stored elsewhere', [], [('(aref *keys* 3)', '(aref *keys* 4)')], [], 1, 'in toy-write8'),
    ('a byte stored elsewhere in a large array', [], [('(* a 8)', '(* a 9)')], [], 1, 'a large array differs'),
    ('an array in a chip', [('(t *latch*)', '(t (aref (chip-regs *chip*) 0))')], [('(t *latch*)', '(t (aref (chip-regs *chip*) 0))')],
     [], 1, 'NO PASS: asked for and not varied (--fixed NAME takes one as given): chip-regs'),
    ('an array in a chip, taken as given', [('(t *latch*)', '(t (aref (chip-regs *chip*) 0))')],
     [('(t *latch*)', '(t (aref (chip-regs *chip*) 0))')], ['--fixed', 'chip-regs'], 0, 'chip-regs keeps its first value'),
    ('a variable of no declared type', [('(t *latch*)', '(t *loose*)')], [('(t *latch*)', '(t *loose*)')], [], 1,
     'given): *loose*'),
    ('bits that are ever stored', [('(t *latch*)', '(t (logand *ctrl* #x19))')], [('(t *latch*)', '(t *ctrl*)')],
     ['--stored', '*ctrl*=19'], 0, 'no difference'),
    ('bits that are not stored as said', [], [], ['--stored', '*ctrl*=11'], 1, 'not so: toy-write8'),
    ('one of a few values', [('(t *latch*)', '(t (if (= *column* 7) 1 2))')], [('(t *latch*)', '(t (if (> *column* 3) 1 2))')],
     ['--among', '*column*=0,3,7'], 0, '*column* is ever one of 0 3 7'),
    ('one of a few values, and not the same for them', [('(t *latch*)', '(t (if (= *column* 7) 1 2))')],
     [('(t *latch*)', '(t (if (> *column* 2) 1 2))')], ['--among', '*column*=0,3,7'], 1, 'in toy-read8'),
    ('a line of code that only a build with the recompiler watches', [], [('(toy-store a v)', '(mem-write 8 a v)')], [], 1,
     'queued by toy-write8 (old), nothing (new)'),
    ('a line of code watched as before', [], [('((>= a #xE00) (toy-store a v))', '((> a #xDFF) (toy-store a v))')], [], 0,
     'queued by toy-write8'),
    ('a formula of the address is no event', [('(chip-read *chip* (logand a 3))', '(chip-read *chip* (chip-place a))')], [], [], 0,
     'no difference'),
    ("a mask on a device's answer", [('(chip-read *chip* (logand a 3))', '(logand (chip-read *chip* 0) #x7E)')],
     [('(chip-read *chip* (logand a 3))', '(logand (chip-read *chip* 0) #x7F)')], [], 1, 'in toy-read8'),
    ('a predicate of a device both ways', [('(t *latch*)', '(t (if (chip-busy-p 0) 1 2))')], [('(t *latch*)', '(t (chip-busy-p 0) 1)')],
     [], 1, 'in toy-read8'),
    ('a size in bits', [('(defun toy-write8', TO_LOAD + '(defun toy-write8')],
     [('(defun toy-write8', TO_LOAD.replace('*latch* 3', '*latch* 7') + '(defun toy-write8')], [], 1, 'in toy-load'),
    ('a register that takes a byte alone', [('(defun toy-write8', TO_PORT + '(defun toy-write8')],
     [('(defun toy-write8', TO_PORT.replace('#x40', '#x41') + '(defun toy-write8')], ['--fn', 'toy-port-write'], 1, 'in toy-port-write'),
    ('an old side that runs for aligned addresses alone', [('(defun toy-write8', TO_LOAD.replace('#xFFFF)', '(aref *pair* (logand a 1)))')
                                                           + '(defun toy-write8')],
     [('(defun toy-write8', TO_LOAD.replace('#xFFFF)', '(aref *pair* 0))') + '(defun toy-write8')], ['--fn', 'toy-load'], 0,
     'of that size; the old side does not run else'),
    ("the top bit of two calls", [('(when (= v 2) (chip-kick *chip*))', '(progn (chip-read *chip* v) (chip-read *chip* (+ v 1)))')],
     [('(when (= v 2) (chip-kick *chip*))', '(progn (chip-read *chip* (logxor v #x80000000)) (chip-read *chip* (logxor (+ v 1) #x80000000)))')], [], 1, 'in toy-write8'),
    ("the high half of a call's 64 bits", [('(when (= v 2) (chip-kick *chip*))', '(chip-read *chip* (ash v 40))')], [('(when (= v 2) (chip-kick *chip*))', '(chip-read *chip* (ash v 41))')], [], 1, 'in toy-write8'),
    ("a call's bits above 64", [('(when (= v 2) (chip-kick *chip*))', '(chip-read *chip* (ash v 80))')], [('(when (= v 2) (chip-kick *chip*))', '(chip-read *chip* (ash v 81))')], [], 1, 'in toy-write8'),
    ('a function called in one place alone', [], [('(t *latch*)', '(t 0)')], ['--only', 'toy-read8=toy::toy-low-p'], 0, 'no difference'),
]


def changed(text, changes, name):
    for a, b in changes:
        assert text.count(a) == 1, (name, a)
        text = text.replace(a, b)
    return text


def sweep(ctil, case):
    """the case on a toy machine of its own: what is wrong with its result, or None"""
    name, before, after, options, code, piece = case
    with tempfile.TemporaryDirectory(prefix='test-access-sweep-') as tmp:
        root = Path(tmp).resolve()
        files = {'src/core/core.lisp': CORE, 'gen/build.lisp': BUILD, 'src/toy/chip.lisp': CHIP, 'src/toy/watch.lisp': WATCH,
                 'src/toy/bus.lisp': changed(BUS, after, name)}
        for f, text in {**files, 'was.lisp': changed(BUS, before, name), 'tools/ctil/lisp/prelude.lisp': PRELUDE.read_text(encoding='utf-8')}.items():
            (root / f).parent.mkdir(parents=True, exist_ok=True)
            (root / f).write_text(text, encoding='utf-8')
        r = subprocess.run([sys.executable, str(HERE / 'access-sweep.py'), 'toy', '--ctil', ctil, '--root', str(root), '--bits', '12',
                            '--file', 'src/toy/bus.lisp', '--was', str(root / 'was.lisp'), *options, '--lisp', *(str(root / f) for f in files)],
                           capture_output=True, text=True)
    if r.returncode != code or piece not in r.stdout:
        return f'{name}: exit {r.returncode}, wanted {code} and "{piece}":\n{r.stdout[:1500]}{r.stderr[-1500:]}'
    return None


def main():
    """CTIL [WORDS]: every case, or those that have WORDS in their name"""
    words = ' '.join(sys.argv[2:])
    with concurrent.futures.ThreadPoolExecutor(4) as pool:
        wrong = [w for w in pool.map(lambda case: sweep(sys.argv[1], case), [c for c in CASES if words in c[0]]) if w]
    print('\n'.join(wrong) or 'OK')
    return 1 if wrong else 0


if __name__ == '__main__':
    sys.exit(main())
