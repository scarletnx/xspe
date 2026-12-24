#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""access-sweep.py MACHINE - are a machine's bus or a device's registers decoded as before?

For somebody who turns a hand-written decode (a tag BY HAND) into a table (DEFBUSMAP, DEFDEVICE). Every read, write and
peek function of the files as they were at --base (default origin/main) is called, and the function of the same name in
the working tree, over the addresses, under many settings of the machine's variables. No kit, no C, no configured build:
ctil's evaluator, one run a side, seconds.

    tools/ci/access-sweep.py odyssey2 --ctil PATH
    tools/ci/access-sweep.py st --ctil PATH --file src/sys/st/mem.lisp --bits 24

What is compared is the decode, not what stands behind it. Guest memory is a pattern, another byte at each address, and
a write to it is an event (address, byte), a wide one a byte at a time. A function that the old file calls and another
file defines (a device, a cycle counter, a code watch) is an event with its arguments, and answers with a number made of
them. One that only reads (the state
of a chip's interrupt line, a port's latch), or that only reaches the memory, runs as it is, and what it reads is varied
with the rest. For each access: the result, the events, their order, and what became of the variables and the *cpu*'s
fields that the old file names. So the same decode with the devices called in the same way passes, whatever they do.

A machine is swept as a build that interprets its CPU has it. Where a file of it asks for that ((build-case (:interp nil) ...)),
all of it is done once more as a build with the recompiler has it. The lines of code that such a build watches
(DEFINE-CODE-WATCH) are all marked before each access, and each line that the access queued is an event.

Which addresses: under the first settings all of them up to 16 bits; above, and under the other settings, every number in
the old and the new text with its neighbours, places between them, and steps over the whole space. Some lie past the
address's width, for the mask. Which settings: each scalar variable that the old or new text names takes its first value,
random numbers of its declared type, 0, 1, all ones and powers of two, from a fixed seed, then each number that a
condition compares something with. The arrays hold a pattern, so that a wrong index is seen.

What a reader of the result has to believe is an option, and the output repeats it:

    --stored '*ctrl*=19'      only the bits 19h of *ctrl* are ever set: a register that a write masks. The random settings
                              keep to them, and an access that sets another bit is a difference. See who else sets it
    --among '*size*=0,40000'  *size* is ever one of these: what the loader or the board can make. See who sets it
    --only 'fetch16=code-p'   fetch16 is compared where (code-p address) holds: nobody calls it elsewhere. See its callers

    --aligned                 a wide access comes with an address that is aligned to it, and a function that has a size gets
                              a value of that size. See the callers
    --fixed 'mapper-regs'     this variable or slot keeps its first value (an array in a structure): what is behind it is not
                              seen

Exit code 0: no difference, and everything that the decode asks for was varied or is named by --fixed. 1: a difference, the
first ones shown, each with the address, the settings and both sides; or something was not varied (NO PASS). 2: could not
run. A function that the new files no longer have is named and not compared: see that nobody calls it (check-machines.py
--names). An array of up to 64 elements that the old text names is compared after each access, a larger one after each
251, and one of more than 8192 elements once after each function.
"""

import argparse
import concurrent.futures
import importlib.util
import random
import re
import subprocess
import sys
import tempfile
import zlib
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import sweep_hash

ROOT = Path(__file__).resolve().parents[2]
# what the sweep of a machine takes as given, as its options (see --stored and --only above)
GIVEN = {
    'vb': ['--stored', '*tmr-ctrl*=19', '--stored', '*wcr*=3', '--stored', '*pad-scr*=B1'],  # src/sys/vb/hw.lisp's writes
}
# the same for a shared chip's variables: the bits that its own file ever stores
GIVEN_CHIPS = {
    '*ay-addr*': 0x0F,  # src/dev/audio/ay8910/ay8910.lisp, AY-WRITE-ADDR
}
# the recompiler's two questions, compared by what it makes of them (REC-FETCH, src/rec/z80.lisp): the byte where code may
# lie, else FF, an RST and so never the start of a block. Where one side says "no code" and the other reads FF it is the same
REC_FETCH = {'z80-rec-code-p': '(if (isa.z80::z80-rec-code-p a) (isa.z80::z80-rec-peek8 a) #xFF)'}
REC_FETCH['z80-rec-peek8'] = REC_FETCH['z80-rec-code-p']
# the variables of a watch of code lines (DEFINE-CODE-WATCH, src/core/mem.lisp, and machines with their own): the marks, the
# queue, its length, its overflow, and how many marks an entry of the queue takes away. The PS3's queue is of pages of 16
WATCH = {'*code-lines*': ('*code-lines*', '*code-dirty*', '*code-ndirty*', '*code-overflow*', 1),
         '*hw-code-lines*': ('*hw-code-lines*', '*hw-dirty-pgs*', '*hw-dirty-pgn*', '*hw-dirty-pg-ovf*', 16)}
FULL = 3  # so many settings see every address: the first values and two random ones
ACCESS = re.compile(r'read|write|peek|poke|fetch|code-p|rom-p|load|store', re.I)
DEFUN = re.compile(r'^\s*\(defun\s+([^\s()]+)\s+\(([^()]*(?:\([^()]*\)[^()]*)*)\)', re.M)
VALUE_NAMES = {'v', 'val', 'value', 'data', 'x', 'w', 'b', 'byte', 'lines'}
ADDRESS_NAMES = {'a', 'addr', 'address', 'ea', 'pa', 'va', 'off', 'offset', 'o', 'port', 'p', 'reg', 'r'}
SIZE_NAMES = {'bytes', 'size', 'n', 'len', 'width', 'bits'}  # in bytes, or in bits (IN_BITS)


def git(*args, cwd):
    r = subprocess.run(['git', *args], cwd=cwd, capture_output=True, text=True)
    return r.stdout if r.returncode == 0 else None


def machine_files(root: Path, machine: str, work: Path):
    spec = importlib.util.spec_from_file_location('check_machines', root / 'tools/ci/check-machines.py')
    cm = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(cm)
    script = work / 'resolve.cmake'
    script.write_text(cm.RESOLVE_CMAKE, encoding='utf-8')
    _, files, why = cm.resolve(root, 'cmake', work, script, machine, 'sw', 120)
    if why:
        sys.exit(f'access-sweep: {why}')
    return [f for f in files if Path(f).name not in ('main.lisp', 'show.lisp')]


def recompiled(sides, work: Path):
    """the lists of files SIDES as a build with the recompiler has them, or None where no file asks whether there is one: the
    build's words (gen/build.lisp) without :INTERP, which is all that differs"""
    texts = {f: Path(f).read_text(encoding='utf-8') for files in sides for f in files}
    build = next((f for f, t in texts.items() if Path(f).name == 'build.lisp' and ':interp' in t), None)
    if not build or not any(re.search(r'\(:interp\b|\(build-has\s+:interp\b', without_comments(t)) for t in texts.values()):
        return None
    out = work / 'recompiled' / 'build.lisp'
    out.parent.mkdir(parents=True, exist_ok=True)
    out.write_text(re.sub(r'\s*:interp\b', '', texts[build]), encoding='utf-8')
    return [[str(out) if f == build else f for f in files] for files in sides]


def watches(texts):
    """(package, the names of WATCH) of each watch of code lines that TEXTS define, a package once"""
    out = {}
    for text in texts:
        package = 'cl-user'
        for m in re.finditer(r'\(in-package\s+[:#]*([^\s()]+)\)|\((define-code-watch)\b|'
                             r'\(def(?:parameter|var|global)\s+(\*[\w-]*code-lines\*)', text, re.I):
            if m.group(1):
                package = m.group(1).lower()
            elif (m.group(3) or '*code-lines*').lower() in WATCH:
                out[package] = WATCH[(m.group(3) or '*code-lines*').lower()]
    return list(out.items())


def other_state(old, new):
    """the lines of an access on both sides, of the state only what differs"""
    (a, state_a), (b, state_b) = (line.split(' state ', 1) for line in (old, new))
    # name and value: a slot's name is (accessor *global*)
    pairs = [re.findall(r'(\(.*?\)|\S+) (\S+)', s) for s in (state_a, state_b)]
    if len(pairs[0]) != len(pairs[1]):
        return old, new
    apart = [k for k, (x, y) in enumerate(zip(*pairs)) if x != y]
    return tuple(line + (' state ' + ' '.join(f'{n} {v}' for n, v in (p[k] for k in apart)) if apart else '') for line, p in zip((a, b), pairs))


def without_comments(text: str) -> str:
    text = re.sub(r'#\|.*?\|#', ' ', text, flags=re.S)
    text = re.sub(r'"(?:[^"\\]|\\.)*"', '""', text)
    return re.sub(r';[^\n]*', '', text)


def bare(name: str) -> str:
    return name.rsplit(':', 1)[-1].lower()


def type_bits(t: str):
    """the bits of a declared scalar type, None for anything else"""
    t = t.lower()
    m = re.fullmatch(r'(?:[\w.-]+::?)?u(\d+)', t) or re.fullmatch(r'\(unsigned-byte (\d+)\)', t)
    return 1 if t == 'bit' else int(m.group(1)) if m else None


def declared_types(texts, elements):
    """variable -> bits, from every (declaim (type T *a* *b*)) of the machine's files; an array's go into ELEMENTS"""
    out = {}
    for text in texts:
        for m in re.finditer(r'\(type\s+(\((?:[^()]|\([^()]*\))*\)|[^\s()]+)((?:\s+\*[^\s()]+\*)+)\s*\)', text):
            bits = type_bits(m.group(1))
            array = re.match(r'\((?:simple-)?(?:array|vector)\s+(\([^()]*\)|[^\s()]+)', m.group(1), re.I)
            for v in m.group(2).split():
                out[v.lower()] = bits
                if array and type_bits(array.group(1)):
                    elements[v.lower()] = type_bits(array.group(1))
    return out


# ---- a function that only reads -----------------------------------------------------------------------------------------

TOKEN = re.compile(r'\s*(#\\\S+|#\'|#\(|,@|[\'`,()]|""|[^\s()\'`,"]+)')
PURE = set('''and or not null if when unless = /= < > <= >= + - * 1+ 1- min max abs logand logior logxor lognot logandc1 logandc2
    logbitp logtest ash ldb byte dpb mod rem floor truncate wrap sext aref svref zerop plusp minusp eq eql values progn block
    return-from return'''.split())
MEMORY = {'mem-read', 'mem-write'}


def read_form(text: str, at: int):
    """(form, end): the form of TEXT at AT, lists as lists, atoms as strings"""
    m = TOKEN.match(text, at)
    if not m:
        return None, len(text)
    token, at = m.group(1), m.end()
    if token in ('(', '#('):
        out = []
        while (m := TOKEN.match(text, at)) and m.group(1) != ')':
            form, at = read_form(text, at)
            out.append(form)
        return out, m.end() if m else len(text)
    if token in ("'", '`', ',', ',@', "#'"):
        form, at = read_form(text, at)
        return ['quote' if token in ("'", "#'") else 'macro', form], at
    return token, at


class Readers:
    """which functions of the machine's files only read: they run as they are, and what they read is varied"""

    def __init__(self, texts):
        self.functions, self.slots = {}, {}
        for text in texts:
            package = re.search(r'\(in-package\s+[:#]*([^\s()]+)\)', text)
            package = package.group(1).lower() if package else 'cl-user'
            for m in DEFUN.finditer(text):
                form, _ = read_form(text, text.index('(defun', m.start()))
                self.functions[bare(m.group(1))] = (package, form[3:])
            for m in re.finditer(r'\(defstruct\b', text):
                form, _ = read_form(text, m.start())
                name, prefix = form[1], None
                if isinstance(name, list):
                    prefix = next((str(o[1]) for o in name[1:] if isinstance(o, list) and o[0].lower() == ':conc-name'), None)
                    name = name[0]
                prefix = f'{name}-' if prefix is None else '' if prefix.lower() == 'nil' else prefix
                for slot in form[2:]:
                    if isinstance(slot, list):
                        kind = [str(x) for x in slot[2:]]
                        t = slot[2:][kind.index(':type') + 1] if ':type' in kind else ''
                        self.slots[bare(prefix + slot[0])] = (package, type_bits(t if isinstance(t, str) else f"({' '.join(map(str, t))})"))

    def reads(self, name, seen=()):
        """what NAME reads: ({(package, *v*)}, {accessor}, does it reach the guest's memory); None when it does more than that.
        A write to the memory is no more: the sweep sees it"""
        name = bare(name)
        if name in seen or name not in self.functions:
            return None
        package, body = self.functions[name]
        variables, slots, memory = set(), set(), []

        def pure(form):
            if isinstance(form, str):
                if re.fullmatch(r'\*[^\s]+\*', bare(form)) and len(form) > 2:
                    variables.add((package, form.lower()))
                return True
            if not form:
                return True
            head = form[0].lower() if isinstance(form[0], str) else None
            if head in ('declare', 'quote'):
                return True
            if head in ('let', 'let*'):
                return all(pure(b[1]) for b in form[1] if isinstance(b, list) and len(b) > 1) and all(map(pure, form[2:]))
            if head == 'cond':
                return all(pure(f) for clause in form[1:] for f in clause)
            if head in ('case', 'ecase'):
                return pure(form[1]) and all(pure(f) for clause in form[2:] for f in clause[1:])
            if head == 'the':
                return pure(form[2])
            if head is None or not all(map(pure, form[1:])):
                return False
            if head in PURE or bare(head) in MEMORY:
                memory.extend([head] if bare(head) in MEMORY else [])
                return True
            if bare(head) in self.slots:
                slots.add(bare(head))
                return True
            inner = self.reads(head, (*seen, name))
            if inner is None:
                return False
            variables.update(inner[0])
            slots.update(inner[1])
            memory.extend([head] if inner[2] else [])
            return True
        return (variables, slots, bool(memory)) if all(map(pure, body)) else None


def asked_by(text, names, slots):
    """what the functions NAMES of TEXT, its tables and the functions of TEXT that they call ask for: the struct slots
    {(accessor as written, *global* or None)}, the variables, and the numbers that anything but an address is compared with. A local name is followed: (let ((cpu *cpu*)) (m6502-por
    cpu)) asks *cpu*. None: the structure comes from somewhere else"""
    asked, variables, against, todo, seen = set(), set(), set(), [], set(map(bare, names))
    forms = {}
    for m in re.finditer(r'\((?:defun|defbusmap)\b', text):
        form = read_form(text, m.start())[0]
        if form[0].lower() == 'defbusmap':
            todo.append(form)
        elif isinstance(form[1], str):  # not (defun (setf NAME))
            forms[bare(form[1])] = form

    def walk(form, known):
        if isinstance(form, str) and re.fullmatch(r'\*.+\*', bare(form)):
            variables.add(bare(form))
        if not isinstance(form, list) or not form:
            return
        head = form[0].lower() if isinstance(form[0], str) else None
        if head in ('declare', 'quote'):
            return
        if head in ('=', '/=', '<', '>', '<=', '>=', 'eql', 'logtest') and not any(
                isinstance(x, str) and x.lower() in ADDRESS_NAMES for x in form[1:]):
            against.update(n for x in form[1:] if isinstance(x, str) for n in numbers(f' {x} '))
        if head in ('case', 'ecase'):
            against.update(n for c in form[2:] if isinstance(c, list) and c for x in (c[0] if isinstance(c[0], list) else [c[0]])
                           if isinstance(x, str) for n in numbers(f' {x} '))
        if head in ('let', 'let*') and len(form) > 1 and isinstance(form[1], list):
            inner = dict(known)
            for b in form[1]:
                if isinstance(b, list) and len(b) == 2:
                    walk(b[1], inner if head == 'let*' else known)
                    v = b[1].lower() if isinstance(b[1], str) else ''
                    inner[str(b[0]).lower()] = v if re.fullmatch(r'\*.+\*', v) else inner.get(v) if v else None
            for f in form[2:]:
                walk(f, inner)
            return
        for word in form:  # its own functions, called or named (a table's :read)
            if isinstance(word, str) and bare(word) in forms and bare(word) not in seen:
                seen.add(bare(word))
                todo.append(forms[bare(word)])
        if head and bare(head) in slots and len(form) == 2:
            of = form[1].lower() if isinstance(form[1], str) else ''
            asked.add((form[0], of if re.fullmatch(r'\*.+\*', of) else known.get(of)))
        for f in form:
            walk(f, known)
    todo += [forms[n] for n in seen if n in forms]
    while todo:
        walk(todo.pop()[2:], {})
    return asked, variables, against


def array_length(name: str, texts):
    for text in texts:
        for pattern in (r'\(type\s+\((?:simple-)?array\s+(?:\([^()]*\)|[^\s()]+)\s+\((#x[0-9a-f]+|\d+)\)\)[^()]*' + re.escape(name),
                        r'\(def(?:parameter|var|global)\s+' + re.escape(name) + r'\s+\(make-array\s+\(?(#x[0-9a-f]+|\d+)'):
            m = re.search(pattern, text, re.I)
            if m:
                return int(m.group(1).replace('#x', '0x').replace('#X', '0x'), 0)
    return None


def numbers(text: str):
    found = {int(h, 16) for h in re.findall(r'#x([0-9a-f]+)\b', text, re.I)}
    return found | {int(d) for d in re.findall(r'(?<![\w#.*+-])(\d+)(?![\w.*-])', text)}


def addresses(bits: int, wide: int, old: str, new: str, rnd: random.Random):
    """(many, few): the addresses of the first settings and of the others, for BITS of address in a parameter of WIDE"""
    space = 1 << bits
    edges = numbers(old) | numbers(new)
    edges |= {int(b, 16) + int(s, 16) for b, s in re.findall(r'#x([0-9a-f]+)\s+#x([0-9a-f]+)', new, re.I)}
    edges = sorted(e for e in edges | {0, space} if e <= space)
    near = {e + d for e in edges for d in range(-9, 10)}
    between = {rnd.randrange(lo, hi) for lo, hi in zip(edges, edges[1:]) for _ in range(6)}
    steps = set(range(0, space, max(1, space >> 11)))
    above = sorted(rnd.randrange(space, 1 << wide) for _ in range(256)) if wide > bits else []
    many = range(space) if bits <= 16 else sorted(a for a in near | between | steps if 0 <= a < space)
    few = {e + d for e in edges for d in (-1, 0, 1)} | between | {rnd.randrange(space) for _ in range(128)}
    return list(many) + above, sorted(a for a in few if 0 <= a < space) + above[::16]


def setting_value(rnd: random.Random, bits: int, k: int):
    ones = (1 << bits) - 1
    kind = {FULL + 1: 0, FULL + 2: 1}.get(k, rnd.randrange(6)) if k >= FULL else rnd.choice((3, 4, 4))
    return [0, ones, 1, rnd.getrandbits(bits), min(ones, (1 << rnd.randrange(bits)) * rnd.choice((1, 1, 3))) & ones,
            rnd.randrange(min(ones, 15) + 1)][kind]


LISP = sweep_hash.LISP + r"""
(defparameter *sweep-sum* 0)
(defparameter *sweep-order* 0)
(defparameter *sweep-events* nil)
(defparameter *sweep-show* nil)
(defun sweep-num (x) (cond ((integerp x) (if (< x 0) (logand x #xFFFFFFFFFFFFFFFF) x)) ((null x) 1) ((eq x t) 2) (t 3)))
(defun sweep-event (x)
  (setq *sweep-sum* (logand (+ *sweep-sum* x) #xFFFFFFFFFFFFFFFF) *sweep-order* (sweep-mix *sweep-order* x)))
(defun sweep-byte (a) (logand (ash (* (+ (logand a #xFFFFFFFF) 1) 2654435769) -13) #xFF))
(defun sweep-load (n a) (let ((v 0)) (dotimes (i (floor n 8)) (setq v (logior (ash v 8) (sweep-byte (+ a i))))) v))
(defun sweep-store (n a v)
  (dotimes (i (floor n 8))
    (let ((b (logand (ash v (- (* 8 (- (floor n 8) 1 i)))) #xFF)) (at (logand (+ a i) #xFFFFFFFF)))
      (when *sweep-show* (push (list "mem" at b) *sweep-events*))
      (sweep-event (sweep-mix (sweep-mix 77 at) b))))
  nil)
(defparameter *sweep-turn* 0) ; the setting: a device answers something else in each, all ones in one of four
(defun sweep-call (index name args answer)
  (let ((h index) (g *sweep-turn*))
    (dolist (a args) (setq h (sweep-mix h (sweep-num a))))
    (when *sweep-show* (push (cons name (mapcar #'sweep-num args)) *sweep-events*))
    (sweep-event h)
    (unless (= g 0) (setq h (sweep-mix h g)))
    (cond ((eq answer :truth) (logbitp 7 h))
          ((= (mod g 4) 1) answer)
          (t (logand (ash h -5) answer)))))
(dolist (n '(8 16 32 64 128))
  (let ((n n) (rd (find-symbol (format nil "HOST-MEM-READ~D" n) :core))
        (wr (find-symbol (format nil "HOST-MEM-WRITE~D" n) :core)))
    (when (and rd (fboundp rd)) (setf (symbol-function rd) (lambda (a) (sweep-load n a))))
    (when (and wr (fboundp wr)) (setf (symbol-function wr) (lambda (a v) (sweep-store n a v))))))
(defun sweep-value (i setting bits)
  ;; one setting in four writes small numbers and one single bits, each address another one of them each time; else a number
  ;; of the texts one time in four, or a random one
  (let ((h (* (+ i 1 (* setting 977)) 11400714819323198485)) (turn (+ i (floor setting 4))))
    (ldb (byte bits 0) (case (if (< setting *sweep-full*) 9 (mod setting 4))
                         (0 (mod turn 8))
                         (1 (ash 1 (mod turn bits)))
                         (t (if (= 0 (ldb (byte 2 40) h))
                                (aref *sweep-numbers* (mod (ldb (byte 16 42) h) (length *sweep-numbers*)))
                                h))))))
(defun sweep-array (x which)
  ;; up to 64 elements (a chip's registers) are looked at after each access, up to 8192 after each block, all after the function
  (let ((h 5) (n (length x)))
    (when (eq which (cond ((<= n 64) :small) ((<= n 8192) nil) (t t)))
      (dotimes (i n) (setq h (sweep-mix h (sweep-num (aref x i))))))
    h))
(defun sweep-fill (x bits)
  (when (and (arrayp x) (<= (length x) 1048576))
    (dotimes (i (length x)) (setf (aref x i) (ldb (byte bits 0) (* (+ i 3) 11400714819323198485))))))
(defparameter *sweep-watches* nil) ; (number of the watch, its marks, queue, length, overflow, marks of an entry)
(defparameter *sweep-queued* nil)
(defun sweep-watch (i package names marks)
  (let ((vars (mapcar (lambda (n) (find-symbol (string-upcase n) package)) names)))
    (when (and (every #'identity vars) (every #'boundp vars))
      (push (append (list i) vars (list marks)) *sweep-watches*)
      (sweep-mark (first *sweep-watches*)))))
(defun sweep-mark (w)
  (fill (symbol-value (second w)) 1)
  (setf (symbol-value (fourth w)) 0 (symbol-value (fifth w)) 0))
(defun sweep-queue (name)
  ;; the lines of code that the access queued, in their own order: which of two bytes was looked at first is no difference
  (dolist (w *sweep-watches*)
    (let ((n (symbol-value (fourth w))) (over (symbol-value (fifth w))) (lines nil))
      (unless (and (= n 0) (= over 0))
        (dotimes (i n) (push (aref (symbol-value (third w)) i) lines))
        (when (/= over 0) (push -1 lines))
        (unless (member name *sweep-queued* :test #'string=)
          (push name *sweep-queued*)
          (format t "queued ~A~%" name))
        (dolist (l (sort lines #'<))
          (when *sweep-show* (push (list "code-line" (first w) (sweep-num l)) *sweep-events*))
          (sweep-event (sweep-mix (sweep-mix 78 (first w)) (sweep-num l)))
          (unless (or (< l 0) (/= over 0))
            (dotimes (k (sixth w)) (setf (aref (symbol-value (second w)) (+ (* l (sixth w)) k)) 1))))
        (if (/= over 0) (sweep-mark w) (setf (symbol-value (fourth w)) 0))))))
(defparameter *sweep-same* t) ; every access gave the same as the first of its setting
(defparameter *sweep-filled* nil)
(defparameter *sweep-broken* nil)
(defun sweep-kept (name)
  (dolist (b (sweep-outside))
    (unless (member b *sweep-broken* :test #'string=)
      (push b *sweep-broken*)
      (format t "broken ~A ~A~%" name b))))
(defun sweep-run (name fn setting set state arrays count at)
  ;; AT gives the arguments of access I. A difference of the state is put back before the next access
  (funcall set)
  (sweep-kept name)
  (let ((start (funcall state)) (h 0) (o 0) (block 0) (first nil))
    (dotimes (i count)
      (setq *sweep-sum* 0 *sweep-order* 0 *sweep-events* nil)
      (let* ((args (funcall at i)) (r (sweep-num (apply fn args))) (s (progn (sweep-queue name) (funcall state))))
        (sweep-kept name)
        (when *sweep-show*
          (when (= block (third *sweep-show*))
            (format t "at ~A ~D ~D~{ ~X~} = ~X events~{ ~A~} state ~{ ~A~}~%" name setting block args r
                    (reverse *sweep-events*) (funcall state t))))
        (let ((all (sweep-mix (sweep-mix r *sweep-sum*) s)))
          (if first (unless (= first all) (setq *sweep-same* nil)) (setq first all)))
        (setq h (sweep-mix (sweep-mix (sweep-mix (sweep-mix h r) *sweep-sum*) s) (funcall arrays :small)) o (sweep-mix o *sweep-order*))
        (unless (= s start) (funcall set)))
      (when (or (= (mod i 251) 250) (= i (1- count)))
        (setq h (sweep-mix h (funcall arrays)))
        (unless *sweep-show* (format t "h ~A ~D ~D ~X ~X~%" name setting block h o))
        (setq block (1+ block) h 0 o 0)))))
"""


class Function:
    def __init__(self, name, params, body):
        self.name = name
        self.params, self.at = [], 0
        types = {}
        for m in re.finditer(r'\(type\s+(\([^()]*\)|[^\s()]+)((?:\s+[^\s()]+)+)\s*\)', body[:600]):
            for v in m.group(2).split():
                types.setdefault(v.lower(), type_bits(m.group(1)))
        for p in re.findall(r'\(([^\s()]+)[^()]*\)|([^\s()]+)', params):
            p = (p[0] or p[1]).lower()
            if p.startswith('&'):
                break
            self.params.append((p, types.get(p)))
        # a size in bits: by its name, or because the body asks whether it is 8, 16 or 32
        self.in_bits = {p for p, _ in self.params if p in ('width', 'bits') or p in SIZE_NAMES and re.search(
            r'\((?:=|eql)\s+' + re.escape(p) + r'\s+(?:8|16|32)\)|\((?:e?case)\s+' + re.escape(p) + r'\s+\(\(?(?:8|16|32)\b', body)}
        # the address: the first parameter, or a later one that has its name where the first is a size
        if self.params and self.params[0][0] in SIZE_NAMES:
            self.at = next((k for k, (p, _) in enumerate(self.params) if p in ADDRESS_NAMES), 0)

    def arguments(self, address_expr, width, aligned):
        """a Lisp list of the arguments of access I at address A, WIDTH the bits in the function's name or None"""
        out, width_hint = [], width or 32
        sized = aligned and any(p in SIZE_NAMES for k, (p, _) in enumerate(self.params) if k != self.at)
        if sized:
            address_expr = f'(logand {address_expr} (- (ash 1 (mod i 3))))'
        elif aligned and width:
            address_expr = f'(logand {address_expr} {-(width // 8)})'
        for k, (p, bits) in enumerate(self.params):
            if k == self.at:
                out.append(f'(logand {address_expr} {(1 << (bits or 32)) - 1})')
            elif p in SIZE_NAMES:
                out.append(f'(ash {8 if p in self.in_bits else 1} (mod i 3))')
            elif 'mask' in p:
                out.append('(aref #(#xFF #xFFFF #xFFFFFFFF #xFF00 #xFF0000 #xFFFF0000 #xFF000000 0) (mod i 8))')
            elif p in VALUE_NAMES or bits is None or bits >= 8:
                value = f'(sweep-value i setting {bits or width_hint})'
                out.append(f'(ldb (byte (ash 8 (mod i 3)) 0) {value})' if sized and p in VALUE_NAMES else value)
            else:
                out.append(f'(mod i {min(1 << bits, 4)})')
        return '(list ' + ' '.join(out) + ')'


def outside(v, given):
    kind, n = given
    if kind == 'among':
        return f"(not (member {v} '({' '.join(map(str, n))})))"
    return f'(>= {v} {n})' if kind == 'below' else f'(/= 0 (logand {v} (lognot {n})))'


def within(value, given):
    if given and given[0] == 'among':
        return given[1][value % len(given[1])]
    return value if given is None else value % given[1] if given[0] == 'below' else value & given[1]


def program(package, functions, lists, settings, variables, places, arrays, stubs, watched, stored, only, constants,
            aligned):
    lines = [f'(in-package {package})', f'(defparameter *sweep-numbers* #({" ".join(map(str, constants))}))',
             f'(defparameter *sweep-full* {FULL})', LISP]
    for i, (token, answer) in enumerate(stubs):
        lines.append(f"(when (fboundp '{token}) (setf (symbol-function '{token}) "
                     f"(lambda (&rest args) (sweep-call {i + 100} '{bare(token)} args {answer}))))")
    for k, (many, few) in enumerate(lists):
        lines.append(f'(defparameter *sweep-many-{k}* #({" ".join(map(str, many))}))')
        lines.append(f'(defparameter *sweep-few-{k}* #({" ".join(map(str, few))}))')
    for i, (where, names) in enumerate(watched):
        lines.append(f"(sweep-watch {i} :{where} '({' '.join(chr(34) + n + chr(34) for n in names[:4])}) {names[4]})")
    # each function begins with the same arrays, whatever the one before it stored: one side may lack that one
    lines.append('(defun sweep-fill-all () ' + ' '.join(f'(sweep-fill {a} {b})' for a, b in arrays if b) + ' nil)')
    # what is no number at the start (a structure, T or NIL) keeps its first value
    names = variables + places
    lines.append('(defparameter *sweep-first* (vector ' + ' '.join(names) + '))')
    lines.append('(defparameter *sweep-set* nil)')
    for lo in range(0, max(1, len(names)), 12):
        part = [f'(setf {n} (if (integerp (aref *sweep-first* {lo + j})) (aref *sweep-set* {lo + j}) (aref *sweep-first* {lo + j})))'
                for j, n in enumerate(names[lo:lo + 12])]
        lines.append(f'(defun sweep-put-{lo // 12} () {" ".join(part)} nil)')
    lines.append('(defun sweep-outside () (append ' + ' '.join(
        f'(when (and (integerp {v}) {outside(v, m)}) (list "{v}"))' for v, m in stored.items()) + '))')
    parts = range((len(names) + 11) // 12)
    lines.append(f'(defun sweep-put () {" ".join(f"(sweep-put-{p})" for p in parts)} nil)')
    digest = '7'
    for n in names:
        digest = f'(sweep-mix {digest} (sweep-num {n}))'
    lines.append('(defun sweep-state (&optional show) (if show (list ' + ' '.join(f'"{n}" (sweep-num {n})' for n in names)
                 + f') {digest}))')
    lines.append('(defun sweep-arrays (&optional large) (let ((h 0)) '
                 + ' '.join(f'(when (arrayp {a}) (setq h (sweep-mix h (sweep-array {a} large))))' for a, _ in arrays) + ' h))')
    lines.append('(defparameter *sweep-settings* (vector ' + ' '.join(
        'nil' if s is None else '(vector ' + ' '.join(map(str, s)) + ')' for s in settings) + '))')
    for f in functions:
        m = re.search(r'(8|16|32|64|128)$', f.name)
        call = f"(symbol-function '{f.name})"
        if bare(f.name) in REC_FETCH:
            call = f'(lambda (a) {REC_FETCH[bare(f.name)]})'
        elif f.name.lower() in only:
            call = f"(lambda (&rest args) (if ({only[f.name.lower()]} (first args)) (apply '{f.name} args) 0))"
        args = f.arguments('(aref at i)', int(m.group(1)) if m else None, aligned)
        lines.append(f"""(when (fboundp '{f.name}) (sweep-fill-all) (setq *sweep-same* t *sweep-filled* (list (sweep-arrays :small) (sweep-arrays) (sweep-arrays t))))
(if (fboundp '{f.name})
  (dotimes (setting {len(settings)})
    (when (or (null *sweep-show*) (and (string= (first *sweep-show*) "{f.name}") (= (second *sweep-show*) setting)))
      (setq *sweep-turn* setting *sweep-set* (or (aref *sweep-settings* setting) *sweep-first*))
      (let ((at (if (< setting {FULL}) *sweep-many-{f.addresses}* *sweep-few-{f.addresses}*)))
        (sweep-run "{f.name}" {call} setting #'sweep-put #'sweep-state #'sweep-arrays
                   (length at) (lambda (i) {args}))))
    (when (and (null *sweep-show*) (= setting {len(settings) - 1}))
      (format t "h {f.name} ~D large ~X 0~%" setting (sweep-arrays t))
      (when (and *sweep-same* (equal *sweep-filled* (list (sweep-arrays :small) (sweep-arrays) (sweep-arrays t)))) (format t "same {f.name}~%"))))
  (format t "gone {f.name}~%"))""")
    return '\n'.join(lines) + '\n'


def run(ctil, root, files, text, path: Path, timeout, cache):
    path.write_text(text, encoding='utf-8')
    r = subprocess.run([str(ctil), '--eval', *cache, '-P', str(root / 'tools/ctil/lisp/prelude.lisp'), *files, str(path)],
                       capture_output=True, text=True, timeout=timeout)
    return r.stdout, r.stderr.strip(), r.returncode


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument('machine')
    ap.add_argument('--ctil', required=True, type=Path)
    ap.add_argument('--root', type=Path, default=ROOT)
    ap.add_argument('--base', default='origin/main', help='the revision with the hand-written decode')
    ap.add_argument('--file', action='append', default=[], help='an old file with a decode (default: the changed ones with BY HAND)')
    ap.add_argument('--fn', action='append', default=[], help='only this function')
    ap.add_argument('--bits', type=int, help='the width of the address (default: the largest :bits of the new text, or 32)')
    ap.add_argument('--settings', type=int, default=48)
    ap.add_argument('--any-order', action='store_true', help='the same events in another order are no difference')
    ap.add_argument('--stored', action='append', default=[], metavar='VAR=HEX', help='the bits of a variable that are ever set')
    ap.add_argument('--among', action='append', default=[], metavar='VAR=HEX,HEX', help='the only values that a variable ever has')
    ap.add_argument('--only', action='append', default=[], metavar='FN=PREDICATE', help='FN only where PREDICATE holds of the address')
    ap.add_argument('--fixed', action='append', default=[], metavar='NAME',
                    help='a variable or slot that the decode asks for and the sweep cannot vary: taken as given')
    ap.add_argument('--aligned', action='store_true', help='an access of 2 or 4 bytes only at an address aligned to it, and with a value of its size: see the callers')
    ap.add_argument('--timeout', type=int, default=300)
    ap.add_argument('--keep', type=Path, help='a folder for the two programs')
    ap.add_argument('--lisp', type=Path, nargs='+', help="these files, in the order they load, in place of MACHINE's")
    ap.add_argument('--was', type=Path, help='the old version of the one --file, in place of the one at --base; '
                    'the other files are as they are now on both sides')
    argv = sys.argv[1:]
    machine = ap.parse_known_args(argv)[0].machine
    args = ap.parse_args([*argv, *GIVEN.get(machine, [])] if '--lisp' not in argv else argv)
    if args.was and len(args.file) != 1:
        ap.error(f'--was is the old version of one --file, and there are {len(args.file)}')
    root = args.root.resolve()
    if not args.ctil.is_file():
        print(f'access-sweep: no ctil at {args.ctil}', file=sys.stderr)
        return 2

    with tempfile.TemporaryDirectory(prefix='access-sweep-') as tmp:
        work = args.keep.resolve() if args.keep else Path(tmp)
        work.mkdir(parents=True, exist_ok=True)
        files = args.lisp or machine_files(root, args.machine, work)
        base = (git('merge-base', args.base, 'HEAD', cwd=root) or args.base).strip()
        changed = (git('diff', '--name-only', base, '--', 'src', cwd=root) or '').split()
        inside = {str(Path(f).relative_to(root)): f for f in files if Path(f).is_relative_to(root)}
        old_text = {}
        for f in args.file if args.was else dict.fromkeys(changed + args.file):
            if f in inside and not f.startswith('src/core/'):
                text = args.was.read_text(encoding='utf-8') if args.was else git('show', f'{base}:{f}', cwd=root)
                if text is not None:
                    old_text[f] = text
        decoded = args.file or [f for f, t in old_text.items() if 'BY HAND (' in t]
        if not decoded or any(f not in old_text for f in decoded):
            print(f'access-sweep: no changed file of {args.machine} with a BY HAND tag at {base[:9]} '
                  f'(changed: {" ".join(old_text) or "none"}; --file {args.file})', file=sys.stderr)
            return 2

        olds = [without_comments(old_text[f]) for f in decoded]
        news = [without_comments(Path(inside[f]).read_text(encoding='utf-8')) for f in decoded]
        old, new = '\n'.join(olds), '\n'.join(news)
        package = re.search(r'\(in-package\s+([^\s()]+)\)', old).group(1)
        machine_texts = {f: without_comments(Path(p).read_text(encoding='utf-8'))
                         for f, p in inside.items() if not f.startswith(('src/core/', 'src/lib/'))}

        functions, left = [], []
        for m in DEFUN.finditer(old):
            f = Function(m.group(1), m.group(2), old[m.end():])
            if args.fn:
                if f.name in args.fn and f.params:
                    functions.append(f)
            elif ACCESS.search(f.name) and f.params:
                (functions if f.params[f.at][0] in ADDRESS_NAMES else left).append(f)
        if not functions:
            print(f'access-sweep: no access function in {" ".join(decoded)}', file=sys.stderr)
            return 2

        # what the old text calls and another file of the machine defines answers from the call itself
        own = {bare(m.group(1)) for m in DEFUN.finditer(old)}
        elsewhere = {}
        for f, t in machine_texts.items():
            if f not in decoded:
                elsewhere.update((bare(m.group(1)), t[m.end():].split('\n(', 1)[0]) for m in DEFUN.finditer(t))
        readers = Readers(machine_texts.values())
        both_texts = old + '\n' + new
        elements = {}
        types = declared_types(list(machine_texts.values()) + olds + news, elements)
        named = {v.lower(): v for v in sorted(set(re.findall(r'(?<![\w:])\*[^\s()\'`,"]+\*', both_texts)))}
        places = {}
        for acc, g in re.findall(r'\(([^\s()]+)\s+(\*[^\s()]+\*)\)', both_texts):
            if bare(acc) in elsewhere or bare(acc) in own or f'*{bare(acc)}*' == g.lower():  # (let ((cpu *cpu*)) is no field
                continue
            if g.lower() == '*cpu*':
                places[f'({acc} {g})'] = None
            elif (readers.slots.get(bare(acc)) or (0, 0))[1]:
                places[f'({acc} {g})'] = readers.slots[bare(acc)][1]
        fixed = set()
        (slots_old, asked_old, against_old), (slots_new, asked_new, against_new) = (asked_by(t, [f.name for f in functions], readers.slots) for t in (old, new))
        for acc, g in sorted(slots_old | slots_new, key=str):
            slot_bits = readers.slots[bare(acc)][1]
            if not g or not slot_bits:
                fixed.add(bare(acc))
                continue
            same = [p for p in places if bare(p[1:].split()[0]) == bare(acc) and p[:-1].split()[1].lower() == g]
            for p in same or [f'({acc} {g})']:
                places[p] = slot_bits
        heads = dict.fromkeys(re.findall(r'\(([^\s()\'`,#"]+)', old))
        stubs, live, seen = [], [], set()
        for h in heads:
            b = bare(h)
            if b not in elsewhere or b in own or b in seen:
                continue
            seen.add(b)
            reads = readers.reads(b)
            calls = [c.split() for c in re.findall(r'\((?:[^\s()]*:)?' + re.escape(b) + r'((?:\s+[^\s()]+)*)\s*\)', both_texts)]
            plain = len(calls) == len(re.findall(r'\((?:[^\s()]*:)?' + re.escape(b) + r'(?=[\s)])', both_texts)) and all(
                re.fullmatch(r'\*.+\*', a) for c in calls for a in c)
            # what reads nothing at all is a formula of its arguments, if it uses any: the number of a register's place
            formula = reads and not any(reads) and re.search(r'\((?:[^\s()]*:)?' + re.escape(b) + r'\s+[^\s)]', both_texts)
            if reads and (reads[2] or formula or (plain and (reads[0] or reads[1]))):
                live.append(b)
                for package_of, v in reads[0]:
                    named.setdefault(bare(v), f'{package_of}::{bare(v)}')
                for slot in reads[1]:
                    package_of, slot_bits = readers.slots[slot]
                    if not slot_bits:
                        fixed.add(slot)
                    for g in {a for c in calls for a in c} if slot_bits and not reads[2] else ():
                        if not any(bare(p[1:].split()[0]) == slot and p[:-1].split()[1] == g for p in places):
                            places[f'({package_of}::{slot} {g})'] = slot_bits
                continue
            m = re.search(r'(16|32|64)$', b)
            if b.endswith('-p'):  # a predicate gives 1 and 0 or T and NIL: its body says which
                answer = '1' if re.search(r'\b1\s+0\)', elsewhere[b]) else ':truth'
            else:
                answer = hex((1 << int(m.group(1))) - 1).replace('0x', '#x') if m else '#xFF'
            stubs.append((h, answer))
        watched = watches([*olds, *machine_texts.values()])
        for k in [k for k in named if any(bare(k) in names[:4] for _, names in watched)]:
            del named[k]
        variables = [v for k, v in named.items() if types.get(k)]
        # a structure is varied slot by slot (PLACES)
        structures = {bare(v) for t in [both_texts, *machine_texts.values()]
                      for v in re.findall(r'\(def(?:parameter|var|global)\s+(\*[^\s()]+\*)\s+\((?:[^\s()]*:)?make-(?!array\b)', t)}
        fixed |= (asked_old | asked_new) - {bare(k) for k in types} - structures - {'*cpu*'} - {n for _, names in watched for n in names[:4]}
        arrays = [(v, elements.get(k)) for k, v in named.items() if k in types and types[k] is None]
        place_bits, places = list(places.values()), list(places)
        bits = args.bits or max([int(b) for b in re.findall(r':bits\s+(\d+)', new)] or [32])
        rnd = random.Random(zlib.crc32(args.machine.encode()))
        # a function's own width: its parameter's type, and its map's :bits where the new text has them
        widths = {}
        for m in re.finditer(r'\(defbusmap\s+([^\s()]+)\s+\((?:[^()]|\((?:[^()]|\([^()]*\))*\))*\)', new):
            own_bits = re.match(r'\(defbusmap\s+\S+\s+\((?:[^()]*\s)?:bits\s+(\d+)', m.group(0))
            widths[m.group(1).lower()] = int(own_bits.group(1)) if own_bits else 32
            for cpu, how in re.findall(r'\(([^\s()]+::?[^\s()]+)([^()]*)\)', m.group(0)):
                narrow = re.search(r':bits\s+(\d+)', how)
                widths[cpu.lower()] = int(narrow.group(1)) if narrow else widths[m.group(1).lower()]
        lists, known = [], {}
        for f in functions:
            wide = f.params[f.at][1] or 32
            stem = re.sub(r'-(read|write|peek|fetch)\d+$', '', f.name.lower())
            key = (min(wide, args.bits or widths.get(stem, bits)), wide)
            if key not in known:
                known[key] = len(lists)
                lists.append(addresses(*key, old, new, rnd))
            f.addresses = known[key]
        stored = {bare(v): ('bits', int(m, 16)) for v, m in (x.split('=', 1) for x in args.stored)}
        stored.update((bare(v), ('among', tuple(int(x, 16) for x in m.split(',')))) for v, m in (x.split('=', 1) for x in args.among))
        for v in variables:
            if bare(v) in GIVEN_CHIPS:
                stored.setdefault(bare(v), ('bits', GIVEN_CHIPS[bare(v)]))
        only = {f.lower(): p for f, p in (x.split('=', 1) for x in args.only)}
        for x in [v for v in stored if v not in [bare(w) for w in variables]] + [f for f in only if f not in [g.name.lower() for g in functions]]:
            print(f'access-sweep: {x} is no variable or function of this sweep', file=sys.stderr)
            return 2
        # a variable that is an array's index as it stands: only where the old side does not run without its limit
        below = {}
        texts = [both_texts, *machine_texts.values()]
        for a, v in dict.fromkeys(x for t in texts for x in re.findall(r'\(aref\s+(\*[^\s()]+\*)\s+(\*[^\s()]+\*)\)', t)):
            length = array_length(a, texts) if v.lower() in named else None
            if length and types.get(v.lower()) and v.lower() not in stored and length < 1 << types[v.lower()]:
                below[v.lower()] = min(length, below.get(v.lower(), length))
        constants = sorted(n for n in numbers(both_texts) if n < 1 << 64) or [0]

        new_files = [str(f) for f in files]
        old_files = []
        for f in files:
            rel = str(Path(f).relative_to(root)) if Path(f).is_relative_to(root) else None
            if rel in old_text:
                p = work / 'old' / rel
                p.parent.mkdir(parents=True, exist_ok=True)
                p.write_text(old_text[rel], encoding='utf-8')
                old_files.append(str(p))
            else:
                old_files.append(str(f))

        # a condition's own numbers: random ones do not meet (= port #x5A)
        against = set(against_old | against_new)
        for text in machine_texts.values():
            against |= asked_by(text, live, readers.slots)[2] if live else set()
        against = sorted(against - {0, 1})

        def make(limits):
            aligned, under = limits
            given = {**stored, **{v: ('below', n) for v, n in under.items()}}
            rnd = random.Random(zlib.crc32(args.machine.encode()) + 1)
            settings = [None]
            for k in range(args.settings - 1):
                settings.append([within(setting_value(rnd, types[bare(v)], k + 1), given.get(bare(v))) for v in variables]
                                + [setting_value(rnd, b, k + 1) if b else 0 if k % 4 else rnd.randrange(2) for b in place_bits])
            for n in against:  # all of them that number, then half of them
                for often in (1, 2):
                    def value(b):
                        return n if b and n < 1 << b and not rnd.randrange(often) else setting_value(rnd, b, FULL + 9) if b else rnd.randrange(2)
                    settings.append([within(value(types[bare(v)]), given.get(bare(v))) for v in variables] + [value(b) for b in place_bits])
            return settings, program(package, functions, lists, settings, variables, places, arrays, stubs, watched,
                                     {v: given[bare(v)] for v in variables if bare(v) in given}, only, constants, aligned)

        def both(files, program_text, tag):
            with concurrent.futures.ThreadPoolExecutor(2) as pool:
                a, b = (pool.submit(run, args.ctil, root, side, program_text, work / f'{tag}-{which}.lisp', args.timeout, [])
                        for side, which in zip(files, ('old', 'new')))
                return a.result(), b.result()

        def compare(files, tag, limits):
            """both sides of FILES run and compared, what differs printed: (exit code, the limits that the old side needed)"""
            settings, text = make(limits)
            (o, oe, oc), (n, ne, nc) = both(files, text, tag)
            # what the old side does not run without: its accesses aligned, then the lengths of its arrays, then both
            for more in dict.fromkeys(((True, False), (False, True), (True, True))) if oc and limits == (args.aligned, {}) else ():
                if (more[0] and args.aligned) or (more[1] and not below):
                    continue
                tried = (more[0] or args.aligned, below if more[1] else {})
                settings, text = make(tried)
                (o, oe, oc), (n, ne, nc) = both(files, text, tag)
                if not oc:
                    limits = tried
                    break
            if oc or nc:
                print(f'access-sweep: the {"old" if oc else "new"} side does not run:\n{(oe if oc else ne)[-2000:]}', file=sys.stderr)
                return 2, limits
            gone = [line.split()[1] for line in n.splitlines() if line.startswith('gone ')]
            lines_o = [x.split() for x in o.splitlines() if x.startswith('h ') and x.split()[1] not in gone]
            lines_n = [x.split() for x in n.splitlines() if x.startswith('h ')]
            compared = [f for f in functions if f.name not in gone]
            if tag == 'sweep':
                count = sum(min(FULL, len(settings)) * len(lists[f.addresses][0])
                            + max(0, len(settings) - FULL) * len(lists[f.addresses][1]) for f in compared)
                print(f'{args.machine}: {len(compared)} functions of {" ".join(decoded)}, {count} accesses, {len(settings)} settings of '
                      f'{len(variables)} variables, {len(stubs)} device functions as events')
                if limits[0]:
                    print('  taken as given: a function that has a size gets addresses that are aligned to it, and values of that size'
                          + ('' if args.aligned else '; the old side does not run else'))
                for v, m in limits[1].items():
                    print(f'  taken as given: {v} is below {m}, the length of an array that it indexes; the old side does not run else')
                for g in gone:
                    print(f'  gone: {g} (nobody may call it)')
            queued = [sorted({line.split()[1] for line in out.splitlines() if line.startswith('queued ')}) for out in (o, n)]
            if watched:
                print(f'  lines of code watched in {" ".join(w for w, _ in watched)}; queued by '
                      + (' '.join(queued[0]) or 'nothing') + (f' (old), {" ".join(queued[1]) or "nothing"} (new)' if queued[0] != queued[1] else ''))
            broken = sorted({(side, *line.split()[1:]) for side, out in (('old', o), ('new', n)) for line in out.splitlines()
                             if line.startswith('broken ')})
            for side, f, v in broken:
                print(f'  not so: {f} ({side}) leaves another value in {v}')
            if len(lines_o) != len(lines_n) or not lines_o:
                print(f'access-sweep: {len(lines_o)} blocks of the old side, {len(lines_n)} of the new', file=sys.stderr)
                return 2, limits
            bad = [(a, b) for a, b in zip(lines_o, lines_n) if a[:5] != b[:5] or (a != b and not args.any_order)]
            # one answer for every address under every setting: the calls do not reach the decode, or there is none
            same = [line.split()[1] for line in n.splitlines() if line.startswith('same ') and line.split()[1].lower() not in
                    {v.lower() for v in args.fixed}]
            if same:
                print(f'  NO PASS: the same answer for every address, so nothing is compared (--fixed NAME takes it so): {" ".join(same)}')
            if not bad:
                print(f'  no difference in {len(lines_o)} blocks')
                return 1 if broken or same else 0, limits
            print(f'  {len(bad)} of {len(lines_o)} blocks differ, in {" ".join(sorted({a[1] for a, _ in bad}))}')
            for name in list(dict.fromkeys(a[1] for a, _ in bad))[:4]:
                a = next(x for x, _ in bad if x[1] == name)
                if a[3] == 'large':
                    print(f'  {name}: a large array differs after it')
                    continue
                show = text.replace('(defparameter *sweep-show* nil)', f"(defparameter *sweep-show* '(\"{a[1]}\" {a[2]} {a[3]}))")
                (o, oe, oc), (n, ne, nc) = both(files, show, f'{tag}-show')
                shown = 0
                for x, y in zip([l for l in o.splitlines() if l.startswith('at ')], [l for l in n.splitlines() if l.startswith('at ')]):
                    if x != y and shown < 3:
                        shown += 1
                        print('  old {}\n  new {}'.format(*other_state(x[3:], y[3:])))
                if not shown:
                    print(f'  {name}, setting {a[2]}, block {a[3]}: the same results; an array differs after the block')
            return 1, limits

        code, limits = compare((old_files, new_files), 'sweep', (args.aligned, {}))
        if code == 2:
            return 2
        if left:
            print(f'  not called by themselves, their first argument is no address (--fn NAME does): {" ".join(f.name for f in left)}')
        if live:
            print(f'  run as they are, what they read varied: {" ".join(live)}')
        if places:
            print(f'  slots varied: {" ".join(places)}')
        for v in args.fixed:
            print(f'  taken as given: {v} keeps its first value, a difference behind it is not seen')
        fixed = sorted(fixed - {v.lower() for v in args.fixed})
        if fixed:
            print(f'  NO PASS: asked for and not varied (--fixed NAME takes one as given): {" ".join(fixed)}')
        if any(bare(f.name) in REC_FETCH for f in functions):
            print("  z80-rec-code-p and z80-rec-peek8 are compared by what the recompiler makes of them (REC-FETCH, src/rec/z80.lisp)")
        for v, m in stored.items():
            print(f'  taken as given: only the bits {m[1]:X} of {v} are ever set' if m[0] == 'bits' else
                  f'  taken as given: {v} is ever one of {" ".join(f"{x:X}" for x in m[1])}')
        for f, p in only.items():
            print(f'  taken as given: {f} is called only where {p} holds')
        with_rec = recompiled((old_files, new_files), work)
        if with_rec:
            print('and once more as a build with the recompiler has it:', flush=True)
            again, _ = compare(with_rec, 'recompiled', limits)
            if again == 2:
                print('  NO PASS: a side does not run so')
            code = max(code, min(again, 1))
        return 1 if fixed else code


if __name__ == '__main__':
    sys.exit(main())
