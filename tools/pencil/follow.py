#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""follow.py - one guest instruction from its word to the computer, as an SVG; onto WebAssembly also a page that runs it.

    tools/pencil/follow.py --ctil CTIL --build DIR OUTDIR wasm ISA INSN TEST
    tools/pencil/follow.py --ctil CTIL --build DIR OUTDIR plan ISA INSN TEST

DIR is a configured build tree: its CTestTestfile gives the file list of TEST (tests/isel). "wasm" asks isel for the
instruction's plan, writes a module, checks it under node against the DEFINSN and writes follow-INSN.html and .js; both write the same facts as follow-*.json. "plan" takes
the published plan of TEST's golden (tests/golden/TEST.out), which names the two machines in its first line.
"""

import argparse
import base64
import html
import json
import re
import subprocess
import sys
import tempfile
import textwrap
from pathlib import Path

sys.dont_write_bytecode = True  # no __pycache__ in the tree for the import below
from kit import base_commit  # noqa: E402

ROOT = Path(__file__).resolve().parents[2]
GLOSS = {'sbfm-64/ext32': 'sign extension: bit 31 copied up through bit 63'}  # BY HAND: a host op's name in words


def test_files(build, test):
    """the files that the test TEST of the build tree loads, of this tree, but its own last one"""
    for listing in (build / 'tests/CTestTestfile.cmake', *build.glob('tests/*/CTestTestfile.cmake')):
        for line in listing.read_text().splitlines():
            if f'/{test}.rsp' in line and '-DINPUT=' in line:
                files = re.search(r'"-DINPUT=([^"]*)"', line)[1].split(';')
                there = re.search(r'"-DSRC=([^"]*)"', line)[1]
                files = [f.replace(there + '/', str(ROOT) + '/') for f in files[:-1]]
                gone = [f for f in files if not Path(f).is_file()]
                if test.startswith('wasm'):  # x86's derived tiles are a generated file that no other host's plan reads
                    files = [f for f in files if Path(f).is_file() or Path(f).name != 'x86tiles.lisp']
                    gone = [f for f in gone if Path(f).name != 'x86tiles.lisp']
                if gone:
                    raise SystemExit(f'follow: {test}: {build} names files that are not there: {gone[:3]}')
                return files
    raise SystemExit(f'follow: {build} has no test {test}')


# what a paren count steps over whole (strings, ; and #| |# comments, escaped letters as in #\(), or a paren
TOKEN = re.compile(r'"(?:\\.|[^"\\])*"|;[^\n]*|#\|.*?\|#|\\.|[()]', re.S)


def form_end(text, start):
    """the index past the form that opens at START"""
    depth = 0
    for t in TOKEN.finditer(text, start):
        depth += (t[0] == '(') - (t[0] == ')')
        if depth == 0:
            return t.end()
    raise SystemExit(f'follow: the form at line {text.count(chr(10), 0, start) + 1} does not close')


def source(name, isa_dir):
    """(path, line, text) of the form that defines the instruction NAME under a folder ISA_DIR of src/isa"""
    isa = ROOT / 'src/isa'
    for d in sorted(d for d in [isa / isa_dir, *isa.glob(f'*/{isa_dir}')] if d.is_dir()):  # isa.a64 is arm/a64
        for f in sorted(d.glob('*.lisp')):
            text = f.read_text()
            m = re.search(rf'(?m)^\(def[a-z0-9]+ {re.escape(name)}(?=[\s(])', text)
            if m:
                return f.relative_to(ROOT).as_posix(), text.count('\n', 0, m.start()) + 1, text[m.start():form_end(text, m.start())]
    raise SystemExit(f'follow: no form under src/isa defines {name} of {isa_dir}')


def ctil_run(ctil, files, isa, name, wasm):
    with tempfile.TemporaryDirectory(prefix='follow-') as tmp:
        t = Path(tmp)
        (t / 'facts.lisp').write_text(f'(in-package :isel)\n(defparameter *f-isa* (quote {isa}))\n'
                                      f'(defparameter *f-name* "{name.upper()}")\n')
        (t / 'go.lisp').write_text(f'(in-package :isel)\n({"f-run-wasm" if wasm else "f-word"})\n')
        mine = [ROOT / 'tools/pencil/follow.lisp'] + ([ROOT / 'tools/pencil/follow-wasm.lisp'] if wasm else [])
        (t / 'rsp').write_text('\n'.join(map(str, [*files, t / 'facts.lisp', *mine, t / 'go.lisp'])) + '\n')
        c = subprocess.run([str(ctil), '--workers', '2', '--eval', f'@{t / "rsp"}'], capture_output=True, text=True, timeout=280)
    if c.returncode:
        raise SystemExit(f'follow: ctil exited {c.returncode}: {c.stderr.strip()[-1500:]}')
    said = {}
    for line in c.stdout.splitlines():
        tag, _, rest = line.partition(' ')
        said.setdefault(tag, []).append(rest)
    return said


def step(title, lines, file=None, line=None):
    return {'title': title, 'text': lines, 'file': file, 'line': line}


def facts(path, guest, name, host, commit, steps, wasm=None):
    """the followed instruction as JSON, the product a page draws from; "wasm" only where the module was made"""
    path.write_text(json.dumps({'instruction': name, 'guest': guest, 'host': host, 'commit': commit, 'steps': steps,
                                **({'wasm': wasm} if wasm else {})}, indent=1) + '\n', encoding='utf-8')


def picture(path, title, columns):
    """COLUMNS [(heading, [(step title, [lines])])] side by side, each a chain of boxes from top to bottom"""
    w, parts, heights = 640, [], []
    for c, (heading, steps) in enumerate(columns):
        x, y = 20 + c * (w + 20), 90
        parts.append(f'<text x="{x}" y="70" font-size="15" font-weight="700">{html.escape(heading)}</text>')
        for k, (head, lines) in enumerate(steps):
            h = 34 + 17 * len(lines)
            parts.append(f'<rect x="{x}" y="{y}" width="{w}" height="{h}" fill="none" stroke="#000"/>'
                         f'<text x="{x + 12}" y="{y + 20}" font-size="14" font-weight="700">{k + 1}. {html.escape(head)}</text>')
            parts += [f'<text x="{x + 24}" y="{y + 40 + 17 * i}" font-family="monospace" font-size="13" xml:space="preserve">{html.escape(s)}</text>'
                      for i, s in enumerate(lines)]
            y += h
            if k + 1 < len(steps):
                parts.append(f'<path d="M{x + w // 2} {y}v18m-6-7l6 7l6-7" fill="none" stroke="#000"/>')
                y += 24
        heights.append(y)
    width, height = 20 + len(columns) * (w + 20), max(heights) + 20
    path.write_text(f'<?xml version="1.0" encoding="UTF-8"?>\n<svg xmlns="http://www.w3.org/2000/svg" width="{width}" '
                    f'height="{height}" viewBox="0 0 {width} {height}" font-family="sans-serif">\n'
                    f'<rect width="{width}" height="{height}" fill="#fff"/>\n<text x="20" y="34" font-size="19" font-weight="700">{html.escape(title)}</text>\n'
                    + '\n'.join(parts) + '\n</svg>\n', encoding='utf-8')


PAGE = '''<!doctype html>
<meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1">
<title>__TITLE__</title>
<h2>__TITLE__</h2>
<table border="1" cellpadding="4" cellspacing="0">
__STEPS__
</table>
<h3>Try it</h3>
<p><input id="a" value="40" aria-label="first number"> + <input id="b" value="2" aria-label="second number"> <button id="go">Run</button></p>
<table id="out"></table>
<noscript><p>The button needs JavaScript; the steps above read without it.</p></noscript>
<p>__CHECK__</p>
<script src="__JS__"></script>
'''

SCRIPT = '''const bytes = Uint8Array.from(atob("__MODULE__"), c => c.charCodeAt(0));
const out = document.getElementById("out");
const show = (name, v) => { const r = out.insertRow(); r.insertCell().textContent = name; r.insertCell().textContent = v; };
WebAssembly.instantiate(bytes).then(({instance}) => {
  document.getElementById("go").onclick = () => {
    out.textContent = "";
    let a, b;
    try {
      a = BigInt(document.getElementById("a").value.trim());
      b = BigInt(document.getElementById("b").value.trim());
    } catch (e) { show("not a whole number", e.message); return; }
    for (const v of [a, b])
      if (v < -(1n << 63n) || v >= (1n << 64n)) { show("does not fit 64 bits", v.toString()); return; }
    const r = BigInt.asUintN(64, instance.exports.f(a, b));
    show("signed", BigInt.asIntN(64, r).toString());
    show("unsigned", r.toString());
    show("hex", "0x" + r.toString(16).padStart(16, "0"));
  };
  document.getElementById("go").click();
}).catch(e => show("this browser did not load the module", e.message));
'''

NODE = '''const fs = require("fs");
const [mod, rows] = [fs.readFileSync(process.argv[2]), JSON.parse(fs.readFileSync(process.argv[3]))];
WebAssembly.instantiate(mod).then(({instance}) => {
  let bad = 0;
  for (const [a, b, want] of rows)
    if (BigInt.asUintN(64, instance.exports.f(BigInt("0x" + a), BigInt("0x" + b))) !== BigInt("0x" + want)) bad++;
  console.log(rows.length + " " + bad);
});
'''


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument('--ctil', required=True, type=Path)
    ap.add_argument('--build', required=True, type=Path)
    ap.add_argument('out', type=Path)
    ap.add_argument('how', choices=('wasm', 'plan'))
    ap.add_argument('pairs', nargs='+', help='ISA INSN TEST, one or more; "plan" puts them side by side')
    args = ap.parse_args()
    if len(args.pairs) % 3:
        raise SystemExit('follow: give ISA INSN TEST')
    args.out.mkdir(parents=True, exist_ok=True)
    cases = [args.pairs[i:i + 3] for i in range(0, len(args.pairs), 3)]
    commit = base_commit()
    columns = []
    for isa, name, test in cases:
        said = ctil_run(args.ctil, test_files(args.build, test), isa, name, args.how == 'wasm')
        guest = isa.split('::')[-1]
        path, line, form = source(name, isa.split('::')[0].removeprefix('isa.'))
        steps = [('The instruction in the console', [f'word  0x{said["WORD"][0]}', f'text  {said["ASM"][0]}']),
                 (f'What it does: {path} line {line}', form.splitlines())]
        if args.how == 'wasm':
            plan = [s.replace('isa.wasm::', '').replace('isa.ppc::', '') for s in said['STEP']]
            module = bytes(int(x) for x in said['MODULE'][0].split())
            rows = [r.split() for r in said['V']]
            with tempfile.TemporaryDirectory(prefix='follow-') as tmp:
                t = Path(tmp)
                (t / 'm.wasm').write_bytes(module)
                (t / 'v.json').write_text(json.dumps(rows))
                (t / 'c.js').write_text(NODE)
                got = subprocess.run(['node', str(t / 'c.js'), str(t / 'm.wasm'), str(t / 'v.json')],
                                     capture_output=True, text=True, check=True).stdout.split()
            if got != [str(len(rows)), '0']:
                raise SystemExit(f'follow: the module and the DEFINSN differ: {got[1]} of {got[0]} pairs')
            check = (f'Numbers of 64 bits, decimal or 0x. Checked at commit {commit}: {len(rows)} pairs, edges included, give '
                     f'what {name}\'s own description gives.')
            hexa = [' '.join(f'{b:02x}' for b in module[i:i + 12]) for i in range(0, len(module), 12)]
            steps += [("xspe's plan for the computer's side (WebAssembly)", plan),
                      (f'The module, {len(module)} bytes, written by xspe (src/isa/wasm/emit.lisp)', hexa)]
            title = f'Pencil: {guest} {name} onto WebAssembly'
            picture(args.out / f'follow-{guest}-{name}-wasm.svg', title, [(f'{guest} {name} -> WebAssembly', steps)])
            where = [(None, None), (path, line), (None, None), ('src/isa/wasm/emit.lisp', None)]
            facts(args.out / f'follow-{guest}-{name}-wasm.json', guest, name, 'WebAssembly', commit,
                  [step(t, ls, *w) for (t, ls), w in zip(steps, where)],
                  {'base64': base64.b64encode(module).decode(), 'export': 'f', 'params': ['i64', 'i64'], 'result': 'i64'})
            names = ['Console', 'What it does', 'Plan', f'Module, {len(module)} bytes']
            # no CSS wraps a <pre>, so the lines are cut here to fit a phone
            wrap = lambda x: textwrap.wrap(x, 40, subsequent_indent=' ' * (len(x) - len(x.lstrip()) + 2),
                                           drop_whitespace=True, replace_whitespace=False) or ['']
            body = ''.join(f'<tr><th align="left">{names[k]}</th></tr>\n<tr><td><pre>'
                           f'{html.escape(chr(10).join(w for x in ls for w in wrap(x)))}</pre></td></tr>\n'
                           for k, (_, ls) in enumerate(steps))
            page = PAGE.replace('__STEPS__', body).replace('__TITLE__', title).replace('__CHECK__', check)
            (args.out / f'follow-{name}.html').write_text(page.replace('__JS__', f'follow-{name}.js'))
            (args.out / f'follow-{name}.js').write_text(SCRIPT.replace('__MODULE__', base64.b64encode(module).decode()))
            print(f'follow: {len(rows)} pairs, {got[1]} differ; module {len(module)} bytes')
        else:
            golden = (ROOT / f'tests/golden/{test}.out').read_text()
            m = re.search(rf'(?m)^{re.escape(name)} \[\d+\].*\n((?:  .*\n)+)', golden)
            if not m:
                raise SystemExit(f'follow: tests/golden/{test}.out has no plan of {name}')
            plan = [x.strip() for x in m[1].splitlines()]
            ops = re.findall(r'\(%\d+ \(?([^\s()]+)', m[1])
            plan += [f'{op}: {GLOSS[op]}' for op in ops if op in GLOSS]
            plan.append(f"= {len(ops)} instruction{'s' if len(ops) != 1 else ''} on the computer's side")
            steps += [(f"xspe's published plan: tests/golden/{test}.out", plan),
                      ("The computer's bytes: not shown", ['the plan has no host registers yet; the recompiler gives',
                                                     'them in a kit build, and none was made for this picture'])]
            heading = golden.splitlines()[0].split(',')[0]
            where = [(None, None), (path, line), (f'tests/golden/{test}.out', golden.count('\n', 0, m.start()) + 1), (None, None)]
            facts(args.out / f'follow-{guest}-{name}-{heading.split()[-1].split("-")[0].lower()}.json', guest, name,
                  heading.split()[-1], commit, [step(t, ls, *w) for (t, ls), w in zip(steps, where)])
            columns.append((heading, steps, guest, name))
    if columns:
        for heading, steps, guest, name in columns:
            host = heading.split()[-1].split('-')[0].lower()
            picture(args.out / f'follow-{guest}-{name}-{host}.svg', f'Pencil: {name}, {heading}', [(heading, steps)])
        if len(columns) > 1:
            picture(args.out / f'follow-{columns[0][3]}-two.svg', f'Pencil: one description of {columns[0][3]}, two machines',
                    [(h, s) for h, s, _, _ in columns])
    return 0


if __name__ == '__main__':
    sys.exit(main())
