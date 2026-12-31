#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""check-ctil-cache.py - every test that runs ctil keeps its runs in ctil's run cache, and compiles the C through the
build's launcher (tests/caches.cmake, tests/CMakeLists.txt's xspe_test_caches).

A test runs ctil when its command is ctil in --eval or --emit (--read keeps nothing), or a CMake script given
-DCTIL=<ctil> (a test program in its place, as lib_hidgame_c's, is no ctil). Each says how it uses the run cache:

  ctil itself  --cache DIR after the mode (xspe_ctil_cache_args)
  a script     -DRUN_CACHE=DIR, or -DRUN_CACHE=OFF: it runs ctil without the cache on purpose (it tests a cache, a
               profile or ctil's command line) and is held to nothing more
A script given a run cache also gives -DCC_LAUNCHER= (empty: no launcher) when it is given -DCC= (it compiles C),
gives -DCTIL_OPTS=@... when the script reads CTIL_OPTS (so it gets search-cache, STOKE pin and xspe_ctil_opts),
and reads them (the script, from the source tree, names ctil_cache_args or RUN_CACHE): an argument it never reads
keeps nothing. Every test whose command (or @rsp) names grvspvpl.lisp or texdecspv.lisp also carries the
corresponding texdec_*_fix fixture when that build target exists.

  check-ctil-cache.py --ctest CTEST --build BUILD  the tests of the build tree BUILD, as CTEST --show-only=json-v1
                                                   lists them
  check-ctil-cache.py --json FILE                  the tests of a saved ctest --show-only=json-v1

Exit 1 with each test refused and why; else a line of the counts and the tests that run ctil without the cache.
"""

import json
import os
import re
import subprocess
import sys

MODES = ('--eval', '--emit', '--check')
# Tracked in PR #6322 (which updates rec_bytes_r5900.out alongside adding -DCTIL_OPTS); drop once #6322 merges.
PENDING_CTIL_OPTS = frozenset({'rec_bytes_r3000a', 'rec_bytes_r5900'})


def is_ctil(path):
    return re.search(r'(^|[/\\])ctil(\.exe)?$', path) is not None


def script_of(cmd):
    """the -P script of a cmake command, or None (unwrapping validate.cmake's -DVALIDATION_SCRIPT=)"""
    for i, a in enumerate(cmd[:-1]):
        if a == '-P':
            p = cmd[i + 1]
            if re.search(r'(^|[/\\])validate\.cmake$', p):
                inner = defines(cmd).get('VALIDATION_SCRIPT')
                if inner:
                    return inner
            return p
    return None


def defines(cmd):
    """{NAME: value} of the command's -DNAME=value arguments (the last one of a name wins, as in cmake)"""
    d = {}
    for a in cmd:
        m = re.match(r'-D([A-Za-z_][A-Za-z0-9_]*)(?::[A-Z]+)?=(.*)$', a, re.S)
        if m:
            d[m.group(1)] = m.group(2)
    return d


def script_text(script, cache):
    """cached text of SCRIPT, or None if it cannot be read here"""
    if script not in cache:
        try:
            with open(script, encoding='utf-8') as f:
                cache[script] = f.read()
        except OSError:
            cache[script] = None
    return cache[script]


def reads_cache(script, seen):
    """whether the script names ctil_cache_args or RUN_CACHE (None: it cannot be read here)"""
    text = script_text(script, seen)
    return None if text is None else (re.search(r'\bctil_cache_args\b|\bRUN_CACHE\b', text) is not None)


def reads_ctil_opts(script, seen):
    """whether the script names CTIL_OPTS (None: it cannot be read here)"""
    text = script_text(script, seen)
    return None if text is None else (re.search(r'\bCTIL_OPTS\b', text) is not None)


def test_props(t):
    return {p.get('name'): p.get('value') for p in (t.get('properties') or []) if 'name' in p}


def command_mentions_generated(cmd, rsp_cache):
    """set of ('grvspvpl.lisp', 'texdecspv.lisp') named directly in CMD or inside any @*.rsp it passes"""
    found = set()
    for a in cmd:
        for gen in ('grvspvpl.lisp', 'texdecspv.lisp'):
            if gen in a:
                found.add(gen)
        for m in re.finditer(r'@([^\s;]+)', a):
            rp = m.group(1)
            if rp not in rsp_cache:
                try:
                    with open(rp, encoding='utf-8') as f:
                        rsp_cache[rp] = f.read()
                except OSError:
                    rsp_cache[rp] = ''
            txt = rsp_cache[rp]
            for gen in ('grvspvpl.lisp', 'texdecspv.lisp'):
                if gen in txt:
                    found.add(gen)
    return found


def check(tests, build_dir=None):
    """(refused, counts, off): refused is [(test, why)], off the tests that give -DRUN_CACHE=OFF"""
    refused = []
    off = []
    counts = {'ctil': 0, 'cached': 0}
    scripts = {}
    rsp_cache = {}
    test_names = {t.get('name') for t in tests}
    texdec_checks = []
    if 'texdec_grvspv_plans_build' in test_names:
        texdec_checks.append(('grvspvpl.lisp', 'texdec_grvspv_plans_fix'))
    if 'texdec_spv_build' in test_names:
        texdec_checks.append(('texdecspv.lisp', 'texdec_spv_fix'))
    ctil_base_rsp = None
    if build_dir:
        optdir = os.path.join(build_dir, 'tests', 'ctilopts')
        base_rsp = os.path.join(build_dir, 'gen', 'ctil.rsp')
        if os.path.isdir(optdir) and os.path.isfile(base_rsp):
            try:
                with open(base_rsp, encoding='utf-8') as f:
                    ctil_base_rsp = f.read() + '--set "isel-stoke-chains=8"\n'
            except OSError:
                ctil_base_rsp = None
    for t in tests:
        name = t.get('name', '?')
        cmd = t.get('command') or []
        if not cmd:
            continue
        if texdec_checks:
            props = test_props(t)
            setup = set(props.get('FIXTURES_SETUP') or [])
            req = set(props.get('FIXTURES_REQUIRED') or [])
            if not (setup & {'texdec_grvspv_plans_fix', 'texdec_spv_fix'}):
                used_gen = command_mentions_generated(cmd, rsp_cache)
                for gen, fix in texdec_checks:
                    if gen in used_gen and fix not in req:
                        refused.append((name, f'reads {gen} without FIXTURES_REQUIRED {fix} (set xspe_input_{name})'))
        if ctil_base_rsp is not None:
            rsp_path = os.path.join(build_dir, 'tests', 'ctilopts', f'{name}.rsp')
            if os.path.isfile(rsp_path):
                try:
                    with open(rsp_path, encoding='utf-8') as f:
                        rsp_txt = f.read()
                except OSError:
                    rsp_txt = ''
                if rsp_txt.strip() != ctil_base_rsp.strip():
                    joined = ' '.join(cmd)
                    if f'{name}.rsp' not in joined:
                        refused.append((name, f'has xspe_ctil_opts in {name}.rsp but does not pass @.../{name}.rsp '
                                              '(add -DCTIL_OPTS=@${xspe_ctil_optdir}/<test>.rsp)'))
        if is_ctil(cmd[0]):
            mode = next((a for a in cmd[1:] if a in MODES or a == '--read'), None)
            if mode not in MODES:
                continue
            counts['ctil'] += 1
            after = cmd[cmd.index(mode) + (2 if mode == '--emit' else 1):]
            if '--cache' in after:
                counts['cached'] += 1
            else:
                refused.append((name, f'ctil {mode} with no --cache after the mode (xspe_ctil_cache_args)'))
            continue
        d = defines(cmd)
        if 'CTIL' not in d or not is_ctil(d['CTIL'].split(';')[0]):
            continue
        counts['ctil'] += 1
        if 'RUN_CACHE' not in d:
            refused.append((name, 'a script given -DCTIL and no -DRUN_CACHE (xspe_test_caches, or -DRUN_CACHE=OFF '
                                  'when it runs ctil without the cache on purpose)'))
            continue
        if d['RUN_CACHE'] == 'OFF':
            off.append(name)
            continue
        counts['cached'] += 1
        if 'CC' in d and 'CC_LAUNCHER' not in d:
            refused.append((name, 'a script given -DCC and the run cache, and no -DCC_LAUNCHER (xspe_test_caches)'))
        script = script_of(cmd)
        if script and reads_cache(script, scripts) is False:
            refused.append((name, f'{script} is given -DRUN_CACHE and reads neither RUN_CACHE nor ctil_cache_args '
                                  '(tests/caches.cmake)'))
        if script and reads_ctil_opts(script, scripts) is True and 'CTIL_OPTS' not in d and name not in PENDING_CTIL_OPTS:
            refused.append((name, f'{script} reads CTIL_OPTS but test omits -DCTIL_OPTS=@${{xspe_ctil_optdir}}/{name}.rsp'))
    return refused, counts, off


def main(argv):
    build_dir = None
    if len(argv) == 3 and argv[1] == '--json':
        with open(argv[2], encoding='utf-8') as f:
            data = json.load(f)
    elif len(argv) == 5 and argv[1] == '--ctest' and argv[3] == '--build':
        build_dir = argv[4]
        p = subprocess.run([argv[2], '--test-dir', argv[4], '--show-only=json-v1'], capture_output=True, text=True)
        if p.returncode != 0:
            print(f'{argv[2]} --test-dir {argv[4]} --show-only=json-v1: exit {p.returncode}\n{p.stderr}')
            return 1
        data = json.loads(p.stdout)
    else:
        print(__doc__.strip().split('\n\n')[-2])
        return 2
    refused, counts, off = check(data.get('tests', []), build_dir=build_dir)
    for name, why in refused:
        print(f'{name}: {why}')
    if refused:
        print(f'{len(refused)} of the {counts["ctil"]} tests that run ctil refused')
        return 1
    print(f'{counts["ctil"]} tests run ctil: {counts["cached"]} with the run cache, {len(off)} without it on purpose '
          f'(-DRUN_CACHE=OFF: {" ".join(sorted(off)) or "none"})')
    return 0


if __name__ == '__main__':
    sys.exit(main(sys.argv))
