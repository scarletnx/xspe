#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""tools/ci/access-sweep.py CTIL on a toy machine (test ci_access_sweep): the same decode written another way passes, and
each planted fault is found, also behind a state that only a chip's or the CPU's fields bring about. What the sweep cannot
vary is no pass. Prints OK, or each case that differs."""
import subprocess
import sys
import tempfile
from pathlib import Path

sys.dont_write_bytecode = True  # the source tree stays as it is
HERE = Path(__file__).resolve().parent
PRELUDE = HERE.parents[1] / 'tools/ctil/lisp/prelude.lisp'

CORE = """(defpackage :core (:use :cl) (:export #:u8 #:u16 #:u32 #:mem-read #:mem-write))
(in-package :core)
(deftype u8 () '(unsigned-byte 8))
(deftype u16 () '(unsigned-byte 16))
(deftype u32 () '(unsigned-byte 32))
(defun host-mem-read8 (a) a)
(defun host-mem-read16 (a) a)
(defun host-mem-write8 (a v) (list a v))
(defun mem-read (n a) (if (= n 8) (host-mem-read8 a) (host-mem-read16 a)))
(defun mem-write (n a v) (when (= n 8) (host-mem-write8 a v)))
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
        ((= a #x500) (when (= v #x39) (chip-kick *chip*)))
        ((= a #x501) (setq *ctrl* (logand v #x19)))
        ((= a #x502) (setf (aref *keys* 3) v)))
  nil)
"""
GONE = BUS[BUS.index('(defun io-write8'):BUS.index('(defun toy-read8')]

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
    ('a function called in one place alone', [], [('(t *latch*)', '(t 0)')], ['--only', 'toy-read8=toy::toy-low-p'], 0, 'no difference'),
]


def main():
    ctil = sys.argv[1]
    failed = 0
    with tempfile.TemporaryDirectory(prefix='test-access-sweep-') as tmp:
        root = Path(tmp).resolve()
        (root / 'src/core').mkdir(parents=True)
        (root / 'src/toy').mkdir()
        (root / 'tools/ctil/lisp').mkdir(parents=True)
        (root / 'tools/ctil/lisp/prelude.lisp').write_text(PRELUDE.read_text(encoding='utf-8'), encoding='utf-8')
        core, chip, bus, was = root / 'src/core/core.lisp', root / 'src/toy/chip.lisp', root / 'src/toy/bus.lisp', root / 'was.lisp'
        core.write_text(CORE, encoding='utf-8')
        chip.write_text(CHIP + '(defun toy-low-p (a) (< a #xD00))\n', encoding='utf-8')
        for name, before, after, options, code, piece in CASES:
            texts = []
            for changes in (before, after):
                text = BUS
                for a, b in changes:
                    assert text.count(a) == 1, (name, a)
                    text = text.replace(a, b)
                texts.append(text)
            was.write_text(texts[0], encoding='utf-8')
            bus.write_text(texts[1], encoding='utf-8')
            r = subprocess.run([sys.executable, str(HERE / 'access-sweep.py'), 'toy', '--ctil', ctil, '--root', str(root), '--bits', '12',
                                '--file', 'src/toy/bus.lisp', '--was', str(was), *options, '--lisp', str(core), str(chip), str(bus)],
                               capture_output=True, text=True)
            if r.returncode != code or piece not in r.stdout:
                failed += 1
                print(f'{name}: exit {r.returncode}, wanted {code} and "{piece}":\n{r.stdout[:1500]}{r.stderr[-1500:]}')
    if not failed:
        print('OK')
    return 1 if failed else 0


if __name__ == '__main__':
    sys.exit(main())
