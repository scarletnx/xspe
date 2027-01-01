#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""check-doc-cc.py - a recipe of a Markdown page builds with xcc (#6851), and not with the system's compiler.

xcc is the compiler of the kit, of the menu and of what the tree's pages build. A page that writes `cc -O2 ...` or
-DCMAKE_C_COMPILER=clang as the way to do it teaches the other one. This check reads each code block of each page (the
fenced ones and those indented by 4) and refuses a command that

  takes the system's compiler for a build  -DCMAKE_C_COMPILER=clang, CC=gcc, -DXSPE_KIT_CC=cc, -DXSPE_TOOLS_CC=cc
  compiles with it                         cc -O2 a.c, clang-23 @menu.rsp, x86_64-w64-mingw32-gcc -o a.exe a.c, $CC -c a.c

unless the page says there why: the block itself, or the paragraph before or after it, names the issue, #6851. Where xcc
cannot write for a system yet, that is the one line which the recipe has, and it links to docs/run.md, "The kit's
compiler". A table, a sentence and a span of code are no recipe.

What is left to change (tools/ci/doc-cc-left.txt, "PATH COUNT" a line) is a ratchet: a page has as many such commands as its
line says, a page with no line none, and a count that falls must fall in the file too (--update).

  check-doc-cc.py [ROOT]           check the tree (git ls-files); exit 1 with each command refused
  check-doc-cc.py --update [ROOT]  write doc-cc-left.txt from the tree as it is (after a page was changed)
"""

import re
import subprocess
import sys
from pathlib import Path

LEFT = 'tools/ci/doc-cc-left.txt'
ISSUE = '#6851'
HEAD = f'''# The commands of Markdown pages that build with the system's compiler (tools/ci/check-doc-cc.py): PATH COUNT a line.
# A count may only fall. Change the page to xcc, or say beside the recipe why not ({ISSUE}), then run check-doc-cc.py --update.
'''
CC = r'(?:[\w./~-]*/)?(?:[\w.]+-)*(?:cc|gcc|clang)(?:-[\d.]+)?(?:\.exe)?'
NAMED = re.compile(r'(?<!\w)(?:-D ?)?(?:(?:CMAKE_C_COMPILER|XSPE_BUILD_CC|CC_FOR_BUILD|HOSTCC|CC)(?::\w+)?=["\']?' + CC +
                   r'(?=["\'\s;)]|$)|XSPE_(?:KIT|TOOLS)_CC(?::\w+)?=cc\b)')
# a command's first word, past a prompt, the variables it is given and the programs that run another
COMMAND = re.compile(r'(?:^|&&|\|\||[;|(]|\bexec\b|\btime\b)\s*(?:[$%>]\s+)?(?:\w+=\S*\s+)*(?:' + CC + r'|\$\{?CC\}?)\s+(?P<rest>[^;&|]*)')
COMPILES = re.compile(r'(?:^|\s)(?:-[oc]\b|-O|@|\S+\.c\b)')
FENCE = re.compile(r'^\s*(`{3,}|~{3,})')
INDENTED = re.compile(r'^(?: {4}|\t)')


def blocks(lines):
    """the code blocks of a page: (first, last) for each, the lines of the code alone, from 0"""
    i = 0
    while i < len(lines):
        m = FENCE.match(lines[i])
        if m:
            end = i + 1
            while end < len(lines) and not lines[end].strip().startswith(m.group(1)):
                end += 1
            yield i + 1, end - 1, i, end
            i = end + 1
        elif INDENTED.match(lines[i]) and (i == 0 or not lines[i - 1].strip()):
            end = i
            while end + 1 < len(lines) and INDENTED.match(lines[end + 1]):
                end += 1
            yield i, end, i, end
            i = end + 1
        else:
            i += 1


def paragraph(lines, at, step):
    """the paragraph before (STEP -1) or after (STEP 1) the line AT, past one blank line"""
    at += step
    if 0 <= at < len(lines) and not lines[at].strip():
        at += step
    text = []
    while 0 <= at < len(lines) and lines[at].strip() and not FENCE.match(lines[at]):
        text.append(lines[at])
        at += step
    return '\n'.join(text)


def commands(lines, first, last):
    """the commands of a block: (the line of its first word, its text), a line that ends in a backslash with the next"""
    at, text = first, ''
    for i in range(first, last + 1):
        text += lines[i]
        if text.endswith('\\') and i < last:
            text = text[:-1] + ' '
            continue
        yield at, text
        at, text = i + 1, ''


def refused(text):
    """the commands of a page TEXT that take the system's compiler with no reason: (line from 1, the command)"""
    lines = text.splitlines()
    for first, last, top, bottom in blocks(lines):
        found = []
        for at, command in commands(lines, first, last):
            command = command.strip()
            if command.startswith('#'):
                continue
            by = any(COMPILES.search(m.group('rest')) for m in COMMAND.finditer(command))
            if by or NAMED.search(command):
                found.append((at + 1, re.sub(r'\s+', ' ', command)))
        if found and ISSUE not in '\n'.join(lines[first:last + 1] + [paragraph(lines, top, -1), paragraph(lines, bottom, 1)]):
            yield from found


def main():
    args = sys.argv[1:]
    update = '--update' in args
    args = [a for a in args if a != '--update']
    root = Path(args[0]) if args else Path(__file__).resolve().parents[2]
    pages = subprocess.run(['git', '-C', str(root), 'ls-files', '-z', '*.md'], capture_output=True, text=True, check=True).stdout
    found = {}
    for page in filter(None, pages.split('\0')):
        path = root / page
        if path.is_file() and not path.is_symlink():
            found[page] = list(refused(path.read_text(encoding='utf-8')))
    counts = {page: len(v) for page, v in sorted(found.items()) if v}
    if update:
        (root / LEFT).write_text(HEAD + ''.join(f'{page} {n}\n' for page, n in counts.items()))
        print(f'{LEFT}: {len(counts)} pages, {sum(counts.values())} commands')
        return 0
    left = {}
    for line in (root / LEFT).read_text().splitlines() if (root / LEFT).is_file() else []:
        if line and not line.startswith('#'):
            page, n = line.rsplit(' ', 1)
            left[page] = int(n)
    bad = 0
    for page in sorted(set(counts) | set(left)):
        n, may = counts.get(page, 0), left.get(page, 0)
        if n > may:
            bad = 1
            for at, command in found[page]:
                print(f'{page}:{at}: the system\'s compiler in a recipe: {command[:160]}')
        elif n < may:
            bad = 1
            print(f'{LEFT}: {page} has {n} such commands, not {may}: lower its line (check-doc-cc.py --update)')
    if bad:
        print(f'A recipe builds with xcc. Where xcc cannot do it yet, a line beside the recipe says so and names {ISSUE} '
              '(docs/run.md, "The kit\'s compiler").')
    return bad


if __name__ == '__main__':
    sys.exit(main())
