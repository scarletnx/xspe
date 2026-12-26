#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""check-no-hardcode.py - shrinks-only ratchet for hardcoded host choices in src/.

Enforces docs/design.md ("No hardcoded choice"):
  "A number or a yes/no that depends on the machine it runs on (threads, a
   price, a batch or ring size, which unit has its own thread, a wait's
   length) is never written by hand where it is used."

Scans all .lisp files under src/ for two classes of hardcoded host choices:
  1. Hand-written numeric `:work-ns <int>` in `defunit` / `unit-declare` forms.
  2. Hand-written `*-apart*` global toggles (`defglobal`, `defparameter`,
     `defvar` of `*...-apart*`), excluding dynamic runtime state flags such as
     `*mx-tex-apart*` in `src/dev/gpu/nvgpu/puller.lisp`.

Per-file counts in `src/` may never exceed `tools/ci/hardcoded-choices-left.txt`
("PATH COUNT" per line); any unlisted file may have 0, and any count that drops
must also be ratcheted down in `hardcoded-choices-left.txt` (`--update`).

Usage:
  check-no-hardcode.py [ROOT]
  check-no-hardcode.py --update [ROOT]
"""

import os
import re
import subprocess
import sys

LEFT = 'tools/ci/hardcoded-choices-left.txt'

UNIT_DECL_RE = re.compile(
    r'\(\s*(?:'
    r'(?:[A-Za-z0-9_.-]+::?)?(?:defunit|unit-declare)(?=\s|$|\))'
    r'|funcall\s+\(\s*(?:[A-Za-z0-9_.-]+::?)?find-symbol\s+"UNIT-DECLARE"'
    r')',
    re.I,
)
WORK_NS_LIT_RE = re.compile(
    r'(?<![A-Za-z0-9_+*/<>=!?-]):work-ns\s+(?:[+-]?\d+|#[xXbBoO][0-9A-Fa-f]+)(?=\s|\)|$)',
    re.I,
)
APART_TOGGLE_RE = re.compile(
    r'\(\s*(?:[A-Za-z0-9_.-]+::?)?(?:defglobal|defparameter|defvar)\s+(\*[^*\s()]+-apart\*)(?=\s|\)|$)',
    re.I,
)

# Runtime state flags named *-apart* that track dynamic memory overlap rather than
# a hardcoded unit-on-its-own-thread toggle.
NON_TOGGLE_APARTS = frozenset({
    ('src/dev/gpu/nvgpu/puller.lisp', '*mx-tex-apart*'),
})

PRESERVED_ESCAPED_SYMS = frozenset({
    'defunit', 'unit-declare', 'defglobal', 'defparameter', 'defvar',
})


def strip_lisp_comments(text):
    out = []
    block_depth = 0
    i = 0
    n = len(text)
    while i < n:
        ch = text[i]
        if block_depth > 0:
            if ch == '#' and i + 1 < n and text[i + 1] == '|':
                block_depth += 1
                out.append('  ')
                i += 2
            elif ch == '|' and i + 1 < n and text[i + 1] == '#':
                block_depth -= 1
                out.append('  ')
                i += 2
            else:
                out.append('\n' if ch == '\n' else ' ')
                i += 1
            continue
        if ch == '#' and i + 1 < n and text[i + 1] == '|':
            block_depth = 1
            out.append('  ')
            i += 2
            continue
        if ch == '#' and i + 1 < n and text[i + 1] == '\\':
            end = min(n, i + 3)
            out.append(text[i:end])
            i = end
            continue
        if ch == ';':
            while i < n and text[i] != '\n':
                i += 1
            continue
        if ch == '"':
            j = i + 1
            esc = False
            raw_chars = []
            has_non_ws = False
            while j < n:
                c = text[j]
                if esc:
                    raw_chars.append(c)
                    if not c.isspace():
                        has_non_ws = True
                    esc = False
                elif c == '\\':
                    esc = True
                elif c == '"':
                    j += 1
                    break
                else:
                    raw_chars.append(c)
                    if not c.isspace():
                        has_non_ws = True
                j += 1
            seg = text[i:j]
            raw = ''.join(raw_chars)
            nls = '\n' * seg.count('\n')
            if raw.upper() == 'UNIT-DECLARE':
                out.append('"UNIT-DECLARE"' + nls)
            elif has_non_ws:
                out.append('"x"' + nls)
            else:
                out.append('""' + nls)
            i = j
            continue
        if ch == '|':
            j = i + 1
            esc = False
            sym_chars = []
            while j < n:
                c = text[j]
                if esc:
                    sym_chars.append(c)
                    esc = False
                elif c == '\\':
                    esc = True
                elif c == '|':
                    j += 1
                    break
                else:
                    sym_chars.append(c)
                j += 1
            sym = ''.join(sym_chars)
            nls = '\n' * text[i:j].count('\n')
            low = sym.lower()
            if low in PRESERVED_ESCAPED_SYMS or (low.startswith('*') and low.endswith('-apart*')):
                out.append(sym + nls)
            else:
                out.append('|' + ('_' * max(1, len(sym))) + '|' + nls)
            i = j
            continue
        out.append(ch)
        i += 1
    return ''.join(out)


def extract_form(text, start):
    depth = 0
    in_str = False
    in_pipe = False
    esc = False
    i = start
    n = len(text)
    while i < n:
        ch = text[i]
        if in_str:
            if esc:
                esc = False
            elif ch == '\\':
                esc = True
            elif ch == '"':
                in_str = False
        elif in_pipe:
            if esc:
                esc = False
            elif ch == '\\':
                esc = True
            elif ch == '|':
                in_pipe = False
        elif ch == '#' and i + 1 < n and text[i + 1] == '\\':
            i += 3
            continue
        elif ch == '"':
            in_str = True
        elif ch == '|':
            in_pipe = True
        elif ch == '(':
            depth += 1
        elif ch == ')':
            depth -= 1
            if depth == 0:
                return text[start:i + 1], i + 1
        i += 1
    return text[start:], n


def list_src_lisp(root):
    try:
        out = subprocess.check_output(['git', '-C', root, 'ls-files', 'src/'], text=True)
        files = [p for p in out.splitlines() if p.endswith('.lisp')]
        if files:
            return sorted(files)
    except Exception:
        pass
    files = []
    src_dir = os.path.join(root, 'src')
    if os.path.isdir(src_dir):
        for dp, _, fns in os.walk(src_dir):
            for fn in fns:
                if fn.endswith('.lisp'):
                    files.append(os.path.relpath(os.path.join(dp, fn), root).replace(os.sep, '/'))
    return sorted(files)


def scan_file(rel, raw):
    clean = strip_lisp_comments(raw)
    findings = []

    pos = 0
    while True:
        m = UNIT_DECL_RE.search(clean, pos)
        if not m:
            break
        form, end = extract_form(clean, m.start())
        base_line = clean[:m.start()].count('\n') + 1
        for wm in WORK_NS_LIT_RE.finditer(form):
            line = base_line + form[:wm.start()].count('\n')
            findings.append((line, 'work-ns', wm.group(0).strip()))
        pos = end

    for am in APART_TOGGLE_RE.finditer(clean):
        sym = am.group(1)
        if (rel, sym.lower()) in NON_TOGGLE_APARTS:
            continue
        line = clean[:am.start()].count('\n') + 1
        findings.append((line, 'apart-toggle', sym))

    findings.sort(key=lambda item: (item[0], item[1], item[2]))
    return findings


def scan_tree(root):
    found = {}
    for rel in list_src_lisp(root):
        full = os.path.join(root, rel)
        if not os.path.isfile(full):
            continue
        with open(full, 'r', encoding='utf-8', errors='replace') as fh:
            raw = fh.read()
        findings = scan_file(rel, raw)
        if findings:
            found[rel] = findings
    return found


def read_left(root):
    path = os.path.join(root, LEFT)
    left = {}
    if not os.path.isfile(path):
        return left
    with open(path, 'r', encoding='utf-8') as fh:
        for lineno, line in enumerate(fh, 1):
            s = line.split('#', 1)[0].strip()
            if not s:
                continue
            parts = s.split()
            if len(parts) != 2 or not parts[1].isdigit():
                raise ValueError(f'{LEFT}:{lineno}: expected "PATH COUNT", got {line!r}')
            rel, count = parts[0], int(parts[1])
            if rel in left:
                raise ValueError(f'{LEFT}:{lineno}: duplicate entry for {rel}')
            left[rel] = count
    return left


def write_left(root, counts):
    path = os.path.join(root, LEFT)
    os.makedirs(os.path.dirname(path), exist_ok=True)
    lines = [
        '# Ratchet for hardcoded host choices in src/ (tools/ci/check-no-hardcode.py; docs/design.md "No hardcoded choice").',
        '# Counts may only shrink; run tools/ci/check-no-hardcode.py --update after removing entries.',
    ]
    for rel in sorted(counts):
        if counts[rel] > 0:
            lines.append(f'{rel} {counts[rel]}')
    with open(path, 'w', encoding='utf-8', newline='\n') as fh:
        fh.write('\n'.join(lines) + '\n')


def main(argv):
    update = False
    args = [a for a in argv[1:] if a != '--update']
    if '--update' in argv[1:]:
        update = True
    if len(args) > 1 or any(a.startswith('-') for a in args):
        print(__doc__, file=sys.stderr)
        return 2
    root = args[0] if args else os.path.abspath(os.path.join(os.path.dirname(__file__), '..', '..'))
    found = scan_tree(root)
    counts = {rel: len(items) for rel, items in found.items()}
    try:
        left = read_left(root)
    except ValueError as exc:
        print(exc, file=sys.stderr)
        return 1

    if update:
        left_path = os.path.join(root, LEFT)
        rise = [rel for rel, got in sorted(counts.items()) if got > left.get(rel, 0)]
        if os.path.exists(left_path) and rise:
            for rel in rise:
                for line, kind, detail in found[rel]:
                    print(f'{rel}:{line}: {kind} {detail}', file=sys.stderr)
                print(
                    f'{rel}: {counts[rel]} hardcoded choices exceeds baseline {left.get(rel, 0)} in {LEFT}',
                    file=sys.stderr,
                )
            print(f'check-no-hardcode: --update lowers counts only', file=sys.stderr)
            return 1
        write_left(root, counts)
        print(f'check-no-hardcode: updated {LEFT} ({sum(counts.values())} entries in {len(counts)} files)')
        return 0

    errs = []
    for rel in sorted(set(counts) | set(left)):
        got = counts.get(rel, 0)
        lim = left.get(rel, 0)
        if got > lim:
            for line, kind, detail in found.get(rel, ()):
                errs.append(f'{rel}:{line}: hardcoded {kind}: {detail}')
            errs.append(
                f'{rel}: {got} hardcoded choice(s) exceeds baseline {lim} in {LEFT} (only shrinks)'
            )
        elif got < lim:
            errs.append(
                f'{rel}: {got} hardcoded choice(s) is below baseline {lim} in {LEFT} (run --update)'
            )
    if errs:
        for e in errs:
            print(e, file=sys.stderr)
        return 1
    print(f'check-no-hardcode: {sum(counts.values())} entries left in {len(counts)} files')
    return 0


if __name__ == '__main__':
    sys.exit(main(sys.argv))
