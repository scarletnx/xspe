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
them. For each access: the result, the events, their order, and what became of the variables and the *cpu*'s fields that
the old file names. So the same decode with the devices called in the same way passes, whatever the devices do.

Which addresses: under the first settings all of them up to 16 bits; above, and under the other settings, every number in
the old and the new text with its neighbours, places between them, and steps over the whole space. Some lie past the
address's width, for the mask. Which settings: each scalar variable that the old or new text names takes its first value,
random numbers of its declared type, 0, 1, all ones and powers of two, from a fixed seed. The arrays hold a pattern, so
that a wrong index is seen.

Two things a reader of the result has to believe, so they are options and the output repeats them:

    --stored '*ctrl*=19'      only the bits 19h of *ctrl* are ever set: a register that a write masks. The random settings
                              keep to them, and an access that sets another bit is a difference. See who else sets it
    --only 'rec-peek8=code-p' rec-peek8 is compared where (code-p address) holds: nobody calls it elsewhere. See its callers

Exit code 0: no difference. 1: a difference, the first ones shown, each with the address, the settings and both sides.
2: could not run. A function that the new files no longer have is named and not compared: see that nobody calls it
(check-machines.py --names). An array that the old text names is compared after each 256 accesses, not after each one.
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

ROOT = Path(__file__).resolve().parents[2]
FULL = 3  # so many settings see every address: the first values and two random ones
ACCESS = re.compile(r'read|write|peek|poke|fetch|code-p|rom-p|load|store', re.I)
DEFUN = re.compile(r'^\s*\(defun\s+([^\s()]+)\s+\(([^()]*(?:\([^()]*\)[^()]*)*)\)', re.M)
VALUE_NAMES = {'v', 'val', 'value', 'data', 'x', 'w', 'b', 'byte', 'lines'}
ADDRESS_NAMES = {'a', 'addr', 'address', 'ea', 'pa', 'va', 'off', 'offset', 'o', 'port', 'p', 'reg', 'r'}
SIZE_NAMES = {'bytes', 'size', 'n', 'len', 'width'}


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


LISP = r"""
(defparameter *sweep-sum* 0)
(defparameter *sweep-order* 0)
(defparameter *sweep-events* nil)
(defparameter *sweep-show* nil)
(defun sweep-mix (h x) (logand (logxor (* (+ h 1) 2654435769) x) #xFFFFFFFF))
(defun sweep-num (x) (cond ((integerp x) (logand x #xFFFFFFFFFFFFFFFF)) ((null x) 1) ((eq x t) 2) (t 3)))
(defun sweep-event (x)
  (setq *sweep-sum* (logand (+ *sweep-sum* x) #xFFFFFFFF) *sweep-order* (sweep-mix *sweep-order* x)))
(defun sweep-byte (a) (logand (ash (* (+ (logand a #xFFFFFFFF) 1) 2654435769) -13) #xFF))
(defun sweep-load (n a) (let ((v 0)) (dotimes (i (floor n 8)) (setq v (logior v (ash (sweep-byte (+ a i)) (* 8 i))))) v))
(defun sweep-store (n a v)
  (dotimes (i (floor n 8))
    (let ((b (logand (ash v (- (* 8 i))) #xFF)) (at (logand (+ a i) #xFFFFFFFF)))
      (when *sweep-show* (push (list "mem" at b) *sweep-events*))
      (sweep-event (sweep-mix (sweep-mix 77 at) b))))
  nil)
(defun sweep-call (index name args answer)
  (let ((h index))
    (dolist (a args) (setq h (sweep-mix h (sweep-num a))))
    (when *sweep-show* (push (cons name (mapcar #'sweep-num args)) *sweep-events*))
    (sweep-event h)
    (if (eq answer :truth) (logbitp 7 h) (logand (ash h -5) answer))))
(dolist (n '(8 16 32 64 128))
  (let ((n n) (rd (find-symbol (format nil "HOST-MEM-READ~D" n) :core))
        (wr (find-symbol (format nil "HOST-MEM-WRITE~D" n) :core)))
    (when (and rd (fboundp rd)) (setf (symbol-function rd) (lambda (a) (sweep-load n a))))
    (when (and wr (fboundp wr)) (setf (symbol-function wr) (lambda (a v) (sweep-store n a v))))))
(defun sweep-array (x)
  (let ((h 5)) (if (> (length x) 8192) 0 (dotimes (i (length x) h) (setq h (sweep-mix h (sweep-num (aref x i))))))))
(defun sweep-fill (x bits)
  (when (and (arrayp x) (<= (length x) 65536))
    (dotimes (i (length x)) (setf (aref x i) (ldb (byte bits 0) (* (+ i 3) 11400714819323198485))))))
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
  (let ((start (funcall state)) (h 0) (o 0) (block 0))
    (dotimes (i count)
      (setq *sweep-sum* 0 *sweep-order* 0 *sweep-events* nil)
      (let* ((args (funcall at i)) (r (sweep-num (apply fn args))) (s (funcall state)))
        (sweep-kept name)
        (when *sweep-show*
          (when (= block (third *sweep-show*))
            (format t "at ~A ~D ~D~{ ~X~} = ~X events~{ ~A~} state ~{ ~A~}~%" name setting block args r
                    (reverse *sweep-events*) (funcall state t))))
        (setq h (sweep-mix (sweep-mix (sweep-mix h r) *sweep-sum*) s) o (sweep-mix o *sweep-order*))
        (unless (= s start) (funcall set)))
      (when (or (= (logand i 255) 255) (= i (1- count)))
        (setq h (sweep-mix h (funcall arrays)))
        (unless *sweep-show* (format t "h ~A ~D ~D ~X ~X~%" name setting block h o))
        (setq block (1+ block) h 0 o 0)))))
"""


class Function:
    def __init__(self, name, params, body):
        self.name = name
        self.params = []
        types = {}
        for m in re.finditer(r'\(type\s+(\([^()]*\)|[^\s()]+)((?:\s+[^\s()]+)+)\s*\)', body[:600]):
            for v in m.group(2).split():
                types.setdefault(v.lower(), type_bits(m.group(1)))
        for p in re.findall(r'\(([^\s()]+)[^()]*\)|([^\s()]+)', params):
            p = (p[0] or p[1]).lower()
            if p.startswith('&'):
                break
            self.params.append((p, types.get(p)))

    def arguments(self, address_expr, width_hint):
        """a Lisp list of the arguments of access I at address A"""
        out = []
        for k, (p, bits) in enumerate(self.params):
            if k == 0:
                out.append(f'(logand {address_expr} {(1 << (bits or 32)) - 1})')
            elif p in SIZE_NAMES:
                out.append('(ash 1 (mod i 3))')
            elif 'mask' in p:
                out.append('(aref #(#xFF #xFFFF #xFFFFFFFF #xFF00 #xFF0000 #xFFFF0000 #xFF000000 0) (mod i 8))')
            elif p in VALUE_NAMES or bits is None or bits >= 8:
                out.append(f'(ldb (byte {bits or width_hint} 0) (* (+ i 1 (* setting 977)) 11400714819323198485))')
            else:
                out.append(f'(mod i {min(1 << bits, 4)})')
        return '(list ' + ' '.join(out) + ')'


def program(package, functions, lists, settings, variables, places, arrays, stubs, stored, only):
    lines = [f'(in-package {package})', LISP]
    for i, (token, answer) in enumerate(stubs):
        lines.append(f"(when (fboundp '{token}) (setf (symbol-function '{token}) "
                     f"(lambda (&rest args) (sweep-call {i + 100} '{bare(token)} args {answer}))))")
    for k, (many, few) in enumerate(lists):
        lines.append(f'(defparameter *sweep-many-{k}* #({" ".join(map(str, many))}))')
        lines.append(f'(defparameter *sweep-few-{k}* #({" ".join(map(str, few))}))')
    lines += [f'(sweep-fill {a} {b})' for a, b in arrays if b]
    # what is no number at the start (a structure, T or NIL) keeps its first value
    names = variables + places
    lines.append('(defparameter *sweep-first* (vector ' + ' '.join(names) + '))')
    lines.append('(defparameter *sweep-set* nil)')
    for lo in range(0, max(1, len(names)), 12):
        part = [f'(setf {n} (if (integerp (aref *sweep-first* {lo + j})) (aref *sweep-set* {lo + j}) (aref *sweep-first* {lo + j})))'
                for j, n in enumerate(names[lo:lo + 12])]
        lines.append(f'(defun sweep-put-{lo // 12} () {" ".join(part)} nil)')
    lines.append('(defun sweep-outside () (append ' + ' '.join(
        f'(when (and (integerp {v}) (/= 0 (logand {v} (lognot {m})))) (list "{v}"))' for v, m in stored.items()) + '))')
    parts = range((len(names) + 11) // 12)
    lines.append(f'(defun sweep-put () {" ".join(f"(sweep-put-{p})" for p in parts)} nil)')
    digest = '7'
    for n in names:
        digest = f'(sweep-mix {digest} (sweep-num {n}))'
    lines.append('(defun sweep-state (&optional show) (if show (list ' + ' '.join(f'"{n}" (sweep-num {n})' for n in names)
                 + f') {digest}))')
    lines.append('(defun sweep-arrays () (let ((h 0)) '
                 + ' '.join(f'(when (arrayp {a}) (setq h (sweep-mix h (sweep-array {a}))))' for a, _ in arrays) + ' h))')
    lines.append('(defparameter *sweep-settings* (vector ' + ' '.join(
        'nil' if s is None else '(vector ' + ' '.join(map(str, s)) + ')' for s in settings) + '))')
    for f in functions:
        m = re.search(r'(8|16|32|64|128)$', f.name)
        call = f"(symbol-function '{f.name})"
        if f.name.lower() in only:
            call = f"(lambda (&rest args) (if ({only[f.name.lower()]} (first args)) (apply '{f.name} args) 0))"
        args = f.arguments('(aref at i)', int(m.group(1)) if m else 32)
        lines.append(f"""(if (fboundp '{f.name})
  (dotimes (setting {len(settings)})
    (when (or (null *sweep-show*) (and (string= (first *sweep-show*) "{f.name}") (= (second *sweep-show*) setting)))
      (setq *sweep-set* (or (aref *sweep-settings* setting) *sweep-first*))
      (let ((at (if (< setting {FULL}) *sweep-many-{f.addresses}* *sweep-few-{f.addresses}*)))
        (sweep-run "{f.name}" {call} setting #'sweep-put #'sweep-state #'sweep-arrays
                   (length at) (lambda (i) {args})))))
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
    ap.add_argument('--only', action='append', default=[], metavar='FN=PREDICATE', help='FN only where PREDICATE holds of the address')
    ap.add_argument('--timeout', type=int, default=300)
    ap.add_argument('--keep', type=Path, help='a folder for the two programs')
    args = ap.parse_args()
    root = args.root.resolve()
    if not args.ctil.is_file():
        print(f'access-sweep: no ctil at {args.ctil}', file=sys.stderr)
        return 2

    with tempfile.TemporaryDirectory(prefix='access-sweep-') as tmp:
        work = args.keep.resolve() if args.keep else Path(tmp)
        work.mkdir(parents=True, exist_ok=True)
        files = machine_files(root, args.machine, work)
        base = (git('merge-base', args.base, 'HEAD', cwd=root) or args.base).strip()
        changed = (git('diff', '--name-only', base, '--', 'src', cwd=root) or '').split()
        inside = {str(Path(f).relative_to(root)): f for f in files if Path(f).is_relative_to(root)}
        old_text = {}
        for f in dict.fromkeys(changed + args.file):
            if f in inside and not f.startswith('src/core/'):
                text = git('show', f'{base}:{f}', cwd=root)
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
                (functions if f.params[0][0] in ADDRESS_NAMES else left).append(f)
        if not functions:
            print(f'access-sweep: no access function in {" ".join(decoded)}', file=sys.stderr)
            return 2

        # what the old text calls and another file of the machine defines answers from the call itself
        own = {bare(m.group(1)) for m in DEFUN.finditer(old)}
        elsewhere = {}
        for f, t in machine_texts.items():
            if f not in decoded:
                elsewhere.update((bare(m.group(1)), t[m.end():].split('\n(', 1)[0]) for m in DEFUN.finditer(t))
        heads = dict.fromkeys(re.findall(r'\(([^\s()\'`,#"]+)', old))
        stubs, seen = [], set()
        for h in heads:
            b = bare(h)
            if b in elsewhere and b not in own and b not in seen:
                seen.add(b)
                m = re.search(r'(16|32|64)$', b)
                if b.endswith('-p'):  # a predicate gives 1 and 0 or T and NIL: its body says which
                    answer = '1' if re.search(r'\b1\s+0\)', elsewhere[b]) else ':truth'
                else:
                    answer = hex((1 << int(m.group(1))) - 1).replace('0x', '#x') if m else '#xFF'
                stubs.append((h, answer))

        elements = {}
        types = declared_types(list(machine_texts.values()) + olds + news, elements)
        named = sorted(set(re.findall(r'(?<![\w:])\*[^\s()\'`,"]+\*', old + '\n' + new)))
        variables = [v for v in named if types.get(v.lower())]
        arrays = [(v, elements.get(v.lower())) for v in named if v.lower() in types and types[v.lower()] is None]
        places = sorted(set(re.findall(r'\([^\s()]+\s+\*cpu\*\)', old)))
        places = [p for p in places if bare(p[1:].split()[0]) not in elsewhere and bare(p[1:].split()[0]) not in own]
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
            wide = f.params[0][1] or 32
            stem = re.sub(r'-(read|write|peek|fetch)\d+$', '', f.name.lower())
            key = (min(wide, args.bits or widths.get(stem, bits)), wide)
            if key not in known:
                known[key] = len(lists)
                lists.append(addresses(*key, old, new, rnd))
            f.addresses = known[key]
        stored = {v.lower(): int(m, 16) for v, m in (x.split('=') for x in args.stored)}
        only = {f.lower(): p for f, p in (x.split('=') for x in args.only)}
        for x in [v for v in stored if v not in [w.lower() for w in variables]] + [f for f in only if f not in [g.name.lower() for g in functions]]:
            print(f'access-sweep: {x} is no variable or function of this sweep', file=sys.stderr)
            return 2
        settings = [None]
        for k in range(args.settings - 1):
            settings.append([setting_value(rnd, types[v.lower()], k + 1) & stored.get(v.lower(), -1) for v in variables]
                            + [0 if k % 4 else rnd.randrange(2) for _ in places])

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
        text = program(package, functions, lists, settings, variables, places, arrays, stubs, stored, only)

        def both(program_text, tag):
            with concurrent.futures.ThreadPoolExecutor(2) as pool:
                a = pool.submit(run, args.ctil, root, old_files, program_text, work / f'{tag}-old.lisp', args.timeout, [])
                b = pool.submit(run, args.ctil, root, new_files, program_text, work / f'{tag}-new.lisp', args.timeout, [])
                return a.result(), b.result()

        (o, oe, oc), (n, ne, nc) = both(text, 'sweep')
        if oc or nc:
            print(f'access-sweep: the {"old" if oc else "new"} side does not run:\n{(oe if oc else ne)[-2000:]}', file=sys.stderr)
            return 2
        gone = [line.split()[1] for line in n.splitlines() if line.startswith('gone ')]
        lines_o = [x.split() for x in o.splitlines() if x.startswith('h ') and x.split()[1] not in gone]
        lines_n = [x.split() for x in n.splitlines() if x.startswith('h ')]
        live = [f for f in functions if f.name not in gone]
        count = sum(min(FULL, len(settings)) * len(lists[f.addresses][0])
                    + max(0, len(settings) - FULL) * len(lists[f.addresses][1]) for f in live)
        print(f'{args.machine}: {len(live)} functions of {" ".join(decoded)}, {count} accesses, {len(settings)} settings of '
              f'{len(variables)} variables, {len(stubs)} device functions as events')
        if left:
            print(f'  not called by themselves, their first argument is no address (--fn NAME does): {" ".join(f.name for f in left)}')
        for v, m in stored.items():
            print(f'  taken as given: only the bits {m:X} of {v} are ever set')
        for f, p in only.items():
            print(f'  taken as given: {f} is called only where {p} holds')
        broken = sorted({(side, *line.split()[1:]) for side, out in (('old', o), ('new', n)) for line in out.splitlines()
                         if line.startswith('broken ')})
        for side, f, v in broken:
            print(f'  not so: {f} ({side}) leaves another bit of {v} set')
        for g in gone:
            print(f'  gone: {g} (nobody may call it)')
        if len(lines_o) != len(lines_n) or not lines_o:
            print(f'access-sweep: {len(lines_o)} blocks of the old side, {len(lines_n)} of the new', file=sys.stderr)
            return 2
        bad = [(a, b) for a, b in zip(lines_o, lines_n) if a[:5] != b[:5] or (a != b and not args.any_order)]
        if not bad:
            print(f'  no difference in {len(lines_o)} blocks')
            return 1 if broken else 0
        print(f'  {len(bad)} of {len(lines_o)} blocks differ, in {" ".join(sorted({a[1] for a, _ in bad}))}')
        for name in list(dict.fromkeys(a[1] for a, _ in bad))[:4]:
            a = next(x for x, _ in bad if x[1] == name)
            show = text.replace('(defparameter *sweep-show* nil)', f"(defparameter *sweep-show* '(\"{a[1]}\" {a[2]} {a[3]}))")
            (o, oe, oc), (n, ne, nc) = both(show, 'show')
            shown = 0
            for x, y in zip([l for l in o.splitlines() if l.startswith('at ')], [l for l in n.splitlines() if l.startswith('at ')]):
                if x != y and shown < 3:
                    shown += 1
                    print(f'  old {x[3:]}\n  new {y[3:]}')
            if not shown:
                print(f'  {name}, setting {a[2]}, block {a[3]}: the same results; an array differs after the block')
        return 1


if __name__ == '__main__':
    sys.exit(main())
