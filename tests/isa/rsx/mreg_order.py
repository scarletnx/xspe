#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Verify every (mreg NAME ...) in src/isa/rsx/{nv406e,nv4097,texture,xfer}.lisp
references a method already registered earlier in load order (#3542: ECL eager
macroexpansion rejects forward mreg references while ctil defers them)."""

import os
import sys


def tokenize(src):
    out = []
    i, n = 0, len(src)
    while i < n:
        c = src[i]
        if c in ' \t\r\n':
            i += 1
        elif c == ';':
            while i < n and src[i] != '\n':
                i += 1
        elif c == '"':
            j = i + 1
            while j < n and src[j] != '"':
                j += 2 if src[j] == '\\' else 1
            out.append(src[i:j + 1])
            i = j + 1
        elif c in "()'`@,":
            if c == ',' and i + 1 < n and src[i + 1] == '@':
                out.append(',@')
                i += 2
            else:
                out.append(c)
                i += 1
        else:
            j = i
            while j < n and src[j] not in ' \t\r\n();"':
                j += 1
            out.append(src[i:j])
            i = j
    return out


def parse_all(toks):
    pos = [0]

    def parse_one():
        if pos[0] >= len(toks):
            return None
        t = toks[pos[0]]
        pos[0] += 1
        if t in ("'", '`', ',', ',@'):
            return [t, parse_one()]
        if t == '(':
            lst = []
            while pos[0] < len(toks) and toks[pos[0]] != ')':
                lst.append(parse_one())
            if pos[0] < len(toks):
                pos[0] += 1
            return lst
        return t

    forms = []
    while pos[0] < len(toks):
        forms.append(parse_one())
    return forms


def main():
    if len(sys.argv) != 2:
        sys.exit('usage: mreg_order.py <src/isa/rsx dir>')
    rsx_dir = sys.argv[1]
    defined = set()
    frefs = []

    def walk_mreg(f, fname):
        if isinstance(f, list) and f:
            if f[0] == "'":
                return
            if isinstance(f[0], str) and f[0].lower() == 'mreg' and len(f) >= 2 and isinstance(f[1], str):
                name = f[1].upper()
                if name not in defined:
                    frefs.append((fname, name))
                return
            for x in f:
                walk_mreg(x, fname)

    for fname in ('nv406e.lisp', 'nv4097.lisp', 'texture.lisp', 'xfer.lisp'):
        path = os.path.join(rsx_dir, fname)
        with open(path, encoding='utf-8') as fp:
            forms = parse_all(tokenize(fp.read()))
        for form in forms:
            if not isinstance(form, list) or not form:
                continue
            head = form[0].lower() if isinstance(form[0], str) else ''
            if head == 'define-rsx-registers':
                for spec in form[1:]:
                    if isinstance(spec, list) and spec and isinstance(spec[0], str):
                        defined.add(spec[0].upper())
            elif head == 'defmethod-rsx':
                if len(form) >= 2 and isinstance(form[1], str):
                    defined.add(form[1].upper())
                walk_mreg(form[3:], fname)
            elif head == 'defmethods-rsx':
                for spec in form[1]:
                    if isinstance(spec, list) and spec and isinstance(spec[0], str):
                        defined.add(spec[0].upper())
                walk_mreg(form[2:], fname)
            elif head == 'define-stencil-methods':
                for idx in (1, 2):
                    if isinstance(form[idx], list) and form[idx]:
                        defined.add(form[idx][0].upper())
                walk_mreg(form[3:], fname)
            elif head == 'defmacro':
                pass
            else:
                walk_mreg(form, fname)

    if frefs:
        for fn, name in frefs:
            sys.stderr.write('FAIL: %s references (mreg %s) before registration\n' % (fn, name))
        sys.exit(1)
    print('OK: 0 forward mreg references across RSX method files (%d methods registered)' % len(defined))


if __name__ == '__main__':
    main()
