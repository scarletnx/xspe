# SPDX-License-Identifier: GPL-3.0-or-later
"""Fold adjacent console calls in ctil bodies. Review the diff before committing.

From the root: python3 tools/format-text.py --proof /tmp/pairs.lisp src/run/*.lisp
Add --write to apply. Run the proof like tests/core/console.lisp in eval and C.
Check the two captured stdout files with --compare EVAL C. No Lisp is evaluated
by this script. It handles plain ctil forms and a small set of known pure macros.
"""

import argparse
import re
from collections import Counter
from dataclasses import dataclass
from pathlib import Path

TOKEN = re.compile(r';[^\n]*|#\\(?:\w+|.)|"(?:\\.|[^"\\])*"|[()]|,@|[^\s();"\x27`,]+|\S')
HOST = re.compile(r'host-(?:write-(?:string|u?dec|hex)|newline)$')
# First form of an implicit PROGN. XERROR and OPTION-ERROR splice their &rest bodies.
BODY = {name: 2 for name in 'lambda let let* when unless dotimes dolist'.split()}
BODY.update({name: 1 for name in 'progn loop xerror option-error'.split()})
BODY.update({'defun': 3, 'define-entry': 4})
PURE = set('+ - * = < > >= <= if floor mod ash aref logand logior ldb byte build-has build-words '
           'build-modes-words input-host-word'.split())


@dataclass
class Form:
    start: int
    end: int
    text: str
    parts: list

    @property
    def name(self):
        return self.parts[0].text.lower() if self.parts else ''


def forms(source):
    stack = [[]]
    starts = []
    for match in TOKEN.finditer(source):
        token = match[0]
        if token == '(':
            starts.append(match.start())
            stack.append([])
        elif token == ')':
            start, parts = starts.pop(), stack.pop()
            stack[-1].append(Form(start, match.end(), source[start:match.end()], parts))
        elif not token.startswith(';'):
            if (not token.startswith('"') and '#|' in token) or token.startswith('|') or source.startswith(
                '#;', match.start()
            ):
                raise ValueError('unsupported reader syntax at ' + str(match.start()))
            stack[-1].append(Form(match.start(), match.end(), token, []))
    if starts:
        raise ValueError('unclosed form')
    return stack[0]


def pure(arg):
    if not arg.parts:
        return (arg.text.startswith('"') and '\n' not in arg.text) or bool(re.fullmatch(r'[\w:+*.-]+', arg.text))
    if arg.name == 'case':
        return pure(arg.parts[1]) and all(all(map(pure, p.parts[1:])) and p.parts for p in arg.parts[2:])
    if arg.name == 'cond':
        return all(p.parts and all(map(pure, p.parts)) for p in arg.parts[1:])
    return arg.name in PURE and all(map(pure, arg.parts[1:]))


def directive(call):
    args = call.parts[1:]
    if not all(map(pure, args)):
        return None
    # src/core/console.lisp uses TERPRI, ~D for both 64-bit types and ~v,'0X (a minimum width).
    if call.name == 'host-newline' and not args:
        return '~%', ''
    if call.name == 'host-write-string' and len(args) == 1:
        s = args[0].text
        return (s[1:-1].replace('~', '~~'), '') if s.startswith('"') else ('~A', s)
    if call.name == 'host-write-hex' and len(args) == 2 and args[1].text.isdecimal() and int(args[1].text) < 256:
        return "~" + args[1].text + ",'0X", args[0].text
    if call.name in ('host-write-dec', 'host-write-udec') and len(args) == 1:
        return '~D', args[0].text
    return None


def render(control, args, col):
    pad = ' ' * (col + 10)
    lines = []
    while len(control) + len(pad) + 2 > 115:
        cut = control.rfind(' ', 0, 115 - len(pad))
        if cut <= 0 or control[cut + 1:cut + 2] == ' ':
            return None
        lines.append(control[:cut + 1] + '~')
        control = control[cut + 1:]
    out = '(format t "' + ('\n' + pad).join(lines + [control]) + '"'
    for arg in args:
        if '\n' in arg or len((' ' * col + out).splitlines()[-1]) + len(arg) + 2 > 120:
            out += '\n' + ' ' * (col + 10)
        else:
            out += ' '
        out += arg
    return out + ')'


def migrate(source, proof, stats):
    edits = []

    def fold(chain):
        if len(chain) < 2:
            stats['isolated'] += len(chain)
            return
        a, b = chain[0].start, chain[-1].end
        col = a - source.rfind('\n', 0, a) - 1
        control = ''.join(directive(c)[0] for c in chain)
        args = []
        for call in chain:
            arg = directive(call)[1]
            if arg:
                start = call.parts[1].start
                old_col = start - source.rfind('\n', 0, start) - 1
                args.append(arg.replace('\n' + ' ' * old_col, '\n' + ' ' * (col + 10)))
        new = render(control, args, col)
        suffix = source[b:].split('\n', 1)[0]
        if not new or any(len(line) > 120 for line in (' ' * col + new + suffix).splitlines()):
            stats['width'] += len(chain)
            return
        edits.append((a, b, new))
        stats['folded'] += len(chain)
        old, values = [], []
        for c in chain:
            text = c.text
            if directive(c)[1]:
                v = {'host-write-string': 'str', 'host-write-dec': 's'}.get(c.name, 'u')
                p = c.parts[1]
                text = source[c.start:p.start] + v + source[p.end:c.end]
                values.append(v)
            old.append(text)
        proof.extend(old)
        proof.extend(['(host-write-string "|PAIR|")', render(control, values, col), '(host-write-string "|END|")'])

    def visit(parent, clause=False):
        first = 1 if clause else BODY.get(parent.name, len(parent.parts))
        if parent.name == 'loop' and any(not f.parts for f in parent.parts[1:]):
            first = len(parent.parts)  # extended LOOP has its own grammar
        chain = []
        for i, p in enumerate(parent.parts):
            if chain and source[chain[-1].end:p.start].strip():
                fold(chain)
                chain = []
            if (i and parent.parts[i - 1].text in ("'", '#')) or parent.name in ('quote', 'function'):
                fold(chain)
                chain = []
                continue
            if HOST.fullmatch(p.name):
                if i < first:
                    stats['outside body'] += 1
                elif not directive(p):
                    stats['argument or width not proved'] += 1
                else:
                    chain.append(p)
                    if p.name != 'host-newline':
                        continue
            elif p.parts:
                visit(p, parent.name in ('cond', 'case'))
            fold(chain)
            chain = []
        fold(chain)

    roots = forms(source)
    for i, root in enumerate(roots):
        if not i or roots[i - 1].text not in ("'", '#'):
            visit(root)
    for a, b, new in sorted(edits, reverse=True):
        source = source[:a] + new + source[b:]
    return source


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('files', nargs='*', type=Path)
    parser.add_argument('--write', action='store_true')
    parser.add_argument('--proof', type=Path)
    parser.add_argument('--compare', nargs=2, type=Path, metavar=('EVAL', 'C'))
    opts = parser.parse_args()
    if opts.compare:
        ev, lowered = (p.read_bytes() for p in opts.compare)
        if ev != lowered:
            parser.error('the eval and lowered outputs differ')
        pairs = ev.split(b'|END|')
        if len(pairs) < 2 or pairs.pop():
            parser.error('missing final marker')
        for n, pair in enumerate(pairs, 1):
            old, marker, new = pair.partition(b'|PAIR|')
            if not marker or old != new:
                parser.error(f'pair {n}: {old!r} != {new!r}')
        print(len(pairs), 'matching pairs in eval and C')
        return
    if not opts.files or not opts.proof:
        parser.error('give --proof and the files to read')
    proof = []
    total = Counter()
    for path in opts.files:
        stats = Counter()
        out = migrate(path.read_text(), proof, stats)
        print(path, stats)
        total.update(stats)
        if opts.write:
            path.write_text(out)
    print(total, proof.count('(host-write-string "|PAIR|")'), 'chains')
    opts.proof.write_text('''(in-package :core)
(defun pairs (u str)
  (declare (type (unsigned-byte 64) u) (type string str))
  (let ((s (sext 64 u)))
    (declare (type (signed-byte 64) s))
    ''' + '\n    '.join(proof) + '''
    nil))
(define-entry main "main" ()
  (pairs 0 "") (pairs 1 "~") (pairs 255 "text") (pairs 4294967295 "a b")
  (pairs 9223372036854775807 "max") (pairs 9223372036854775808 "min")
  (pairs 18446744073709551606 "-10") (pairs 18446744073709551615 "-1")
  0)
''')


if __name__ == '__main__':
    main()
