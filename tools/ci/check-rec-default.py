#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""check-rec-default.py - audit where a build still interprets by default (#6170).

Derives the complete machine x mode x host recompiler matrix directly from
src/isa/*/cpuhost.cmake, cmake/recpairs.cmake, cmake/pairplans.cmake, and
src/sys/**/machine.cmake (XSPE_MACHINE_REC, XSPE_MACHINE_REC_ON_REQUEST_<host>,
XSPE_MACHINE_NO_REC_WHY), and refuses any XSPE_MACHINE_REC_ON_REQUEST_<host>
declaration without an issue reference (#<digits>) in its text or immediately
preceding comment block.

Usage:
  check-rec-default.py [--root DIR] [--check] [--list | --markdown] [--only-rec]
"""

from __future__ import annotations

import argparse
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

HOST_ORDER = ('x86', 'i386', 'a64', 'ppc', 'rv64')
ISSUE_RE = re.compile(r'(?<![A-Za-z0-9_])#[1-9]\d*\b')
CMD_HEAD_RE = re.compile(r'([A-Za-z_][A-Za-z0-9_]*)\s*\(')
REC_ON_REQUEST_PREFIX = 'XSPE_MACHINE_REC_ON_REQUEST_'
BOOL_FALSE = frozenset({'', '0', 'OFF', 'FALSE', 'NO', 'N', 'IGNORE', 'NOTFOUND'})


def discover_hosts(root: Path) -> tuple[list[str], dict[str, str]]:
    """Return (ordered_hosts, rec_family_by_host) from src/isa/*/cpuhost.cmake."""
    hosts: list[str] = []
    rec_family: dict[str, str] = {}
    for ch in sorted((root / 'src' / 'isa').glob('*/cpuhost.cmake')):
        isa = ch.parent.name
        txt = ch.read_text(encoding='utf-8', errors='replace')
        m = re.search(r'set\(\s*XSPE_CPU_HOST_NAMES\s+([^)]+)\)', txt)
        names = m.group(1).split() if m else [isa]
        for h in names:
            if h not in hosts:
                hosts.append(h)
            fm = re.search(rf'set\(\s*XSPE_CPU_HOST_REC_FAMILY_{re.escape(h)}\s+([^\s)]+)\)', txt)
            rec_family[h] = fm.group(1) if fm else h
    ordered = [h for h in HOST_ORDER if h in hosts] + sorted(h for h in hosts if h not in HOST_ORDER)
    return ordered, rec_family


def iter_cmake_commands(text: str):
    """Yield (cmd_lower, raw_body, start_line, end_line) for top-level CMake commands."""
    i = 0
    n = len(text)
    line = 1
    while i < n:
        ch = text[i]
        if ch in ' \t\r':
            i += 1
            continue
        if ch == '\n':
            line += 1
            i += 1
            continue
        if ch == '#':
            while i < n and text[i] != '\n':
                i += 1
            continue
        m = CMD_HEAD_RE.match(text, i)
        if not m:
            while i < n and text[i] != '\n':
                i += 1
            continue
        cmd = m.group(1).lower()
        start_line = line
        j = m.end()
        line += text[i:j].count('\n')
        depth = 1
        in_str = False
        esc = False
        body_start = j
        while j < n and depth > 0:
            c = text[j]
            if in_str:
                if esc:
                    esc = False
                elif c == '\\':
                    esc = True
                elif c == '"':
                    in_str = False
            else:
                if c == '#':
                    while j < n and text[j] != '\n':
                        j += 1
                    continue
                if c == '"':
                    in_str = True
                elif c == '(':
                    depth += 1
                elif c == ')':
                    depth -= 1
                    if depth == 0:
                        break
            if c == '\n':
                line += 1
            j += 1
        yield cmd, text[body_start:j], start_line, line
        i = j + 1


def tokenize_cmake_args(raw: str) -> list[tuple[str, bool]]:
    """Split CMake command arguments into [(value, is_quoted)]."""
    args: list[tuple[str, bool]] = []
    i = 0
    n = len(raw)
    while i < n:
        while i < n and raw[i] in ' \t\r\n':
            i += 1
        if i >= n or raw[i] == '#':
            if i < n and raw[i] == '#':
                while i < n and raw[i] != '\n':
                    i += 1
                continue
            break
        if raw[i] == '"':
            i += 1
            buf = []
            while i < n and raw[i] != '"':
                if raw[i] == '\\' and i + 1 < n:
                    i += 1
                buf.append(raw[i])
                i += 1
            if i < n:
                i += 1
            args.append((''.join(buf), True))
        else:
            buf = []
            while i < n and raw[i] not in ' \t\r\n#':
                buf.append(raw[i])
                i += 1
            args.append((''.join(buf), False))
    return args


def subst_vars(val: str, env: dict[str, list[str]], cache: dict[str, list[str]]) -> str:
    """Expand $CACHE{VAR} and ${VAR} references in VAL."""
    val = re.sub(r'\$CACHE\{([A-Za-z0-9_]+)\}', lambda m: ';'.join(cache.get(m.group(1), ())), val)
    return re.sub(r'\$\{([A-Za-z0-9_]+)\}', lambda m: ';'.join(env.get(m.group(1), ())), val)


def eval_cond(raw: str, env: dict[str, list[str]], cache: dict[str, list[str]]) -> bool:
    """Evaluate a CMake if()/elseif() condition in ENV/CACHE."""
    toks: list[tuple[str, bool]] = []
    i = 0
    n = len(raw)
    while i < n:
        while i < n and raw[i] in ' \t\r\n':
            i += 1
        if i >= n:
            break
        if raw[i] == '#':
            while i < n and raw[i] != '\n':
                i += 1
            continue
        if raw[i] in '()':
            toks.append((raw[i], False))
            i += 1
        elif raw[i] == '"':
            i += 1
            buf = []
            while i < n and raw[i] != '"':
                if raw[i] == '\\' and i + 1 < n:
                    i += 1
                buf.append(raw[i])
                i += 1
            if i < n:
                i += 1
            toks.append((subst_vars(''.join(buf), env, cache), True))
        else:
            buf = []
            while i < n and raw[i] not in ' \t\r\n()#':
                buf.append(raw[i])
                i += 1
            toks.append((''.join(buf), False))

    pos = 0

    def val_of(tok: str, quoted: bool) -> str:
        if quoted:
            return tok
        s = subst_vars(tok, env, cache)
        if s != tok or '$' in tok:
            return s
        return ';'.join(env[tok]) if tok in env else tok

    def parse_or() -> bool:
        nonlocal pos
        val = parse_and()
        while pos < len(toks) and toks[pos] == ('OR', False):
            pos += 1
            rhs = parse_and()
            val = val or rhs
        return val

    def parse_and() -> bool:
        nonlocal pos
        val = parse_not()
        while pos < len(toks) and toks[pos] == ('AND', False):
            pos += 1
            rhs = parse_not()
            val = val and rhs
        return val

    def parse_not() -> bool:
        nonlocal pos
        if pos < len(toks) and toks[pos] == ('NOT', False):
            pos += 1
            return not parse_not()
        return parse_primary()

    def parse_primary() -> bool:
        nonlocal pos
        if pos >= len(toks):
            return False
        tok, q = toks[pos]
        if tok == '(' and not q:
            pos += 1
            val = parse_or()
            if pos < len(toks) and toks[pos] == (')', False):
                pos += 1
            return val
        if tok == 'DEFINED' and not q:
            pos += 1
            if pos >= len(toks):
                return False
            name, _ = toks[pos]
            pos += 1
            if name.startswith('CACHE{') and name.endswith('}'):
                return name[6:-1] in cache
            return name in env
        if pos + 2 < len(toks) and not toks[pos + 1][1] and toks[pos + 1][0] in ('STREQUAL', 'MATCHES', 'IN_LIST'):
            lhs = val_of(tok, q)
            op = toks[pos + 1][0]
            rhs_tok, rhs_q = toks[pos + 2]
            pos += 3
            if op == 'STREQUAL':
                return lhs == val_of(rhs_tok, rhs_q)
            if op == 'MATCHES':
                return bool(re.search(val_of(rhs_tok, rhs_q), lhs))
            return lhs in env.get(rhs_tok, ())
        pos += 1
        if not q and '$' not in tok:
            if tok in env:
                v = ';'.join(env[tok])
                return bool(v) and v.upper() not in BOOL_FALSE and not v.upper().endswith('-NOTFOUND')
            u = tok.upper()
            if u in ('1', 'ON', 'YES', 'TRUE', 'Y'):
                return True
            try:
                return float(tok) != 0.0
            except ValueError:
                return False
        v = val_of(tok, q)
        return bool(v) and v.upper() not in BOOL_FALSE and not v.upper().endswith('-NOTFOUND')

    return parse_or()


def eval_machine_cmake(text: str, mode: str | None) -> dict[str, list[str]]:
    """Evaluate a machine.cmake file for MODE (None discovers XSPE_MACHINE_MODES)."""
    env: dict[str, list[str]] = {}
    cache: dict[str, list[str]] = {}
    if mode is not None:
        env['XSPE_MODE'] = [mode]
    stack: list[list[bool]] = []

    for cmd, raw, _, _ in iter_cmake_commands(text):
        if cmd == 'if':
            parent = all(s[0] for s in stack)
            cond = eval_cond(raw, env, cache) if parent else False
            stack.append([parent and cond, cond])
            continue
        if cmd == 'elseif':
            if stack:
                parent = all(s[0] for s in stack[:-1])
                taken = stack[-1][1]
                cond = eval_cond(raw, env, cache) if (parent and not taken) else False
                stack[-1] = [parent and cond, taken or cond]
            continue
        if cmd == 'else':
            if stack:
                parent = all(s[0] for s in stack[:-1])
                taken = stack[-1][1]
                stack[-1] = [parent and (not taken), True]
            continue
        if cmd == 'endif':
            if stack:
                stack.pop()
            continue
        if not all(s[0] for s in stack):
            continue

        args = tokenize_cmake_args(raw)
        if cmd == 'set' and args:
            var = args[0][0]
            rest = args[1:]
            vals: list[str] = []
            is_cache = False
            is_force = False
            for r, rq in rest:
                if not rq and r == 'CACHE':
                    is_cache = True
                    is_force = any(not rr[1] and rr[0] == 'FORCE' for rr in rest)
                    break
                sval = subst_vars(r, env, cache)
                if rq:
                    vals.append(sval)
                else:
                    vals.extend([x for x in sval.split(';') if x] if ';' in sval else ([sval] if sval else []))
            if is_cache:
                if var not in cache or is_force:
                    cache[var] = vals
                    env[var] = vals
            else:
                env[var] = vals
        elif cmd == 'unset' and args:
            var = args[0][0]
            if len(args) >= 2 and args[1][0] == 'CACHE':
                cache.pop(var, None)
            else:
                env.pop(var, None)
        elif cmd == 'list' and len(args) >= 2:
            sub, var = args[0][0], args[1][0]
            if sub == 'APPEND':
                cur = list(env.get(var, ()))
                for a, _ in args[2:]:
                    cur.append(subst_vars(a, env, cache))
                env[var] = cur
            elif sub == 'PREPEND':
                cur = list(env.get(var, ()))
                env[var] = [subst_vars(a, env, cache) for a, _ in args[2:]] + cur
            elif sub == 'GET' and len(args) >= 4:
                cur = env.get(var, ())
                idx = int(args[2][0])
                env[args[3][0]] = [cur[idx]] if -len(cur) <= idx < len(cur) else []
            elif sub == 'JOIN' and len(args) >= 4:
                env[args[3][0]] = [args[2][0].join(env.get(var, ()))]
        elif cmd == 'xspe_machine_revisions' and len(args) >= 3:
            fam = args[0][0].upper()
            vals = [subst_vars(a, env, cache) for a, _ in args[2:]]
            var = f'XSPE_{fam}_MODELS'
            if var not in cache:
                cache[var] = vals
                env[var] = vals
    return env


class RecRules:
    """Pair derivation rules parsed from cmake/recpairs.cmake and cmake/pairplans.cmake."""

    def __init__(self, root: Path):
        self.root = root
        self.hosts, self.rec_family = discover_hosts(root)
        rp_path = root / 'cmake' / 'recpairs.cmake'
        pp_path = root / 'cmake' / 'pairplans.cmake'
        rp_txt = rp_path.read_text(encoding='utf-8', errors='replace') if rp_path.is_file() else ''
        pp_txt = pp_path.read_text(encoding='utf-8', errors='replace') if pp_path.is_file() else ''

        self.no_host = {
            m.group(1): set(m.group(2).split())
            for m in re.finditer(r'set\(\s*XSPE_REC_NO_HOST_([A-Za-z0-9_-]+)\s+([^)]*)\)', rp_txt)
        }
        self.auto_isas = {
            m.group(1): m.group(2).split()
            for m in re.finditer(r'set\(\s*XSPE_AUTO_PAIR_ISAS_([A-Za-z0-9_-]+)\s+([^)]*)\)', pp_txt)
        }
        self.host_ok = {h: self._rec_host_ok(h) for h in self.hosts}
        self._guest_info_cache: dict[tuple[str, str], tuple[list[str], bool]] = {}

    def _auto_pair_host_ok(self, host: str) -> bool:
        f = self.root / 'src' / 'isel' / f'{host}.lisp'
        if not f.is_file():
            return False
        txt = f.read_text(encoding='utf-8', errors='replace')
        return bool(re.search(rf'\((?:define-isel-host|merge-host-entries)\s+:{re.escape(host)}(?:[ )]|$)', txt, re.M))

    def _rec_host_ok(self, host: str) -> bool:
        fam = self.rec_family.get(host, host)
        return bool(fam and (self.root / 'src' / 'rec' / f'emit{fam}.lisp').is_file() and self._auto_pair_host_ok(host))

    def _auto_pair_guest_info(self, guest: str, host: str) -> tuple[list[str], bool]:
        key = (guest, host)
        if key in self._guest_info_cache:
            return self._guest_info_cache[key]

        isa_dir = self.root / 'src' / 'isa' / guest
        if not (isa_dir / 'package.lisp').is_file():
            subs = sorted((self.root / 'src' / 'isa').glob(f'*/{guest}/package.lisp'))
            if subs:
                isa_dir = subs[0].parent
            else:
                pat = re.compile(rf'^\(defpackage :isa\.{re.escape(guest)}(?:[ )]|$)', re.M)
                found = None
                for pf in sorted((self.root / 'src' / 'isa').glob('*/*/package.lisp')):
                    if pat.search(pf.read_text(encoding='utf-8', errors='replace')):
                        found = pf.parent
                        break
                if found is None:
                    self._guest_info_cache[key] = ([], False)
                    return [], False
                isa_dir = found

        isas: list[str] = []
        is_model = False
        for f in sorted(isa_dir.glob('*.lisp')):
            txt = f.read_text(encoding='utf-8', errors='replace')
            for m in re.finditer(r'^\s*\(defisa\s+([A-Za-z0-9_-]+)(?:[ )]|$)', txt, re.M):
                isas.append(m.group(1))
        if not isas and (isa_dir / 'model').is_dir():
            mod_lisp = sorted((isa_dir / 'model').glob('*.lisp'))
            for f in mod_lisp:
                txt = f.read_text(encoding='utf-8', errors='replace')
                for m in re.finditer(r'^\s*\(defisa\s+([A-Za-z0-9_-]+)(?:[ )]|$)', txt, re.M):
                    isas.append(m.group(1))
            if isas:
                is_model = True
            elif mod_lisp and (isa_dir / 'model.lisp').is_file():
                if '(defisa ' in (isa_dir / 'model.lisp').read_text(encoding='utf-8', errors='replace'):
                    is_model = True
                    isas = [f.stem for f in mod_lisp]

        isas = list(dict.fromkeys(isas))
        if f'{guest}{host}' in self.auto_isas:
            isas = list(self.auto_isas[f'{guest}{host}'])
        elif guest in self.auto_isas:
            isas = list(self.auto_isas[guest])
        self._guest_info_cache[key] = (isas, is_model)
        return isas, is_model

    def rec_pairs(self, host: str, cpu: str, guests: list[str]) -> list[str]:
        """Return xspe_rec_pairs for (HOST, CPU, GUESTS)."""
        pairs: list[str] = []
        rec_dir = self.root / 'src' / 'rec'
        isel_dir = self.root / 'src' / 'isel'
        host_ok = self.host_ok.get(host, False)
        for guest in guests:
            if host in self.no_host.get(guest, ()):
                continue
            has_pair = False
            model_ok = True
            if (rec_dir / f'{guest}{host}m.lisp').is_file() or (rec_dir / f'{guest}{host}.lisp').is_file():
                has_pair = True
            elif host_ok and (rec_dir / 'guest.lisp').is_file():
                if (isel_dir / f'{guest}{host}.lisp').is_file():
                    has_pair = True
                else:
                    isas, is_model = self._auto_pair_guest_info(guest, host)
                    if isas:
                        has_pair = True
                        if is_model and cpu not in isas:
                            model_ok = False
            if has_pair and model_ok:
                pairs.append(f'{guest}{host}')
        return pairs


def discover_machine_files(root: Path) -> list[tuple[str, Path]]:
    """Return sorted [(machine_path, machine_cmake_path)] matching xspe_discover_machines."""
    sys_dir = root / 'src' / 'sys'
    if not sys_dir.is_dir():
        return []
    found: list[tuple[str, Path]] = []
    for p in list(sys_dir.glob('*/machine.cmake')) + list(sys_dir.glob('*/*/machine.cmake')):
        rel = p.relative_to(sys_dir).parent.as_posix()
        found.append((rel, p))
    found.sort(key=lambda item: item[0])
    return found


def check_rec_on_request(root: Path, declared_hosts: list[str]) -> tuple[list[dict], list[str]]:
    """Validate every XSPE_MACHINE_REC_ON_REQUEST_<host> declaration across src/sys/**/machine.cmake."""
    entries: list[dict] = []
    errors: list[str] = []
    host_set = set(declared_hosts)

    for machine, path in discover_machine_files(root):
        rel = path.relative_to(root).as_posix()
        text = path.read_text(encoding='utf-8', errors='replace')
        lines = text.splitlines()

        for cmd, raw, start_line, end_line in iter_cmake_commands(text):
            if cmd != 'set':
                continue
            args = tokenize_cmake_args(raw)
            if not args:
                continue
            var = args[0][0]
            if not var.startswith(REC_ON_REQUEST_PREFIX):
                continue

            host = var[len(REC_ON_REQUEST_PREFIX):]
            vals: list[str] = []
            for a, q in args[1:]:
                if not q and a == 'CACHE':
                    break
                vals.append(a)
            if not vals:
                continue  # explicit unset via set(VAR)

            if host_set and host not in host_set:
                errors.append(
                    f'{rel}:{start_line}: {var} names unknown CPU host {host!r} '
                    f'(declared: {", ".join(declared_hosts)})'
                )

            reason = ' '.join(v for v in vals if v).strip()
            if not reason:
                errors.append(f'{rel}:{start_line}: {var} has an empty reason string')

            # Collect preceding contiguous comment block + the statement lines themselves.
            ctx_lines: list[str] = []
            k = start_line - 2
            while k >= 0 and lines[k].lstrip().startswith('#'):
                ctx_lines.append(lines[k])
                k -= 1
            ctx_lines.reverse()
            ctx_lines.extend(lines[start_line - 1:end_line])
            ctx_text = '\n'.join(ctx_lines)

            issues = ISSUE_RE.findall(ctx_text)
            if not issues:
                errors.append(
                    f'{rel}:{start_line}: {var} has no issue reference (#<digits>) '
                    'in its text or immediately preceding comment'
                )
            entries.append({
                'machine': machine,
                'file': rel,
                'line': start_line,
                'host': host,
                'reason': reason,
                'issues': issues,
            })

    return entries, errors


def build_matrix(root: Path) -> tuple[list[str], list[dict]]:
    """Build the complete machine x mode x host matrix."""
    rules = RecRules(root)
    rows: list[dict] = []

    for machine, path in discover_machine_files(root):
        text = path.read_text(encoding='utf-8', errors='replace')
        base_env = eval_machine_cmake(text, mode=None)
        modes = base_env.get('XSPE_MACHINE_MODES') or ['hle']

        for mode in modes:
            env = eval_machine_cmake(text, mode=mode)
            rec = env.get('XSPE_MACHINE_REC', [])
            cpu = ';'.join(env.get('XSPE_MACHINE_CPU', ()))
            interp_forced = ';'.join(env.get('XSPE_MACHINE_INTERP', ())).upper() not in BOOL_FALSE
            no_rec_why = ';'.join(env.get('XSPE_MACHINE_NO_REC_WHY', ()))

            cells: dict[str, dict] = {}
            for host in rules.hosts:
                pairs = rules.rec_pairs(host, cpu, rec) if rec else []
                on_req_reason = ' '.join(env.get(f'{REC_ON_REQUEST_PREFIX}{host}', ())).strip()
                on_req_active = bool(on_req_reason) and on_req_reason.upper() not in BOOL_FALSE
                if interp_forced:
                    status = 'forced_interp'
                elif pairs and on_req_active:
                    status = 'on_request'
                elif pairs:
                    status = 'recompiled'
                elif rec:
                    status = 'no_pair'
                else:
                    status = 'no_rec'
                cells[host] = {
                    'status': status,
                    'pairs': pairs,
                    'reason': on_req_reason if status == 'on_request' else '',
                }

            rows.append({
                'machine': machine,
                'mode': mode,
                'cpu': cpu,
                'rec': rec,
                'interp_forced': interp_forced,
                'no_rec_why': no_rec_why,
                'cells': cells,
            })

    return rules.hosts, rows


def format_cell(cell: dict) -> str:
    """Format one (machine, mode, host) cell for Markdown."""
    status = cell['status']
    pairs = ', '.join(f'`{p}`' for p in cell['pairs'])
    if status == 'recompiled':
        return pairs
    if status == 'on_request':
        return f'on-request ({pairs})'
    if status == 'no_pair':
        return 'interp (no pair)'
    if status == 'forced_interp':
        return 'interp (INTERP=ON)'
    return 'interp'


def format_notes(row: dict, hosts: list[str]) -> str:
    """Summarize REC_ON_REQUEST reasons, XSPE_MACHINE_NO_REC_WHY, or partial-guest gaps."""
    notes: list[str] = []
    for host in hosts:
        cell = row['cells'][host]
        if cell['status'] == 'on_request':
            notes.append(f'{host} on-request: {cell["reason"]}')
        elif cell['status'] == 'recompiled' and len(cell['pairs']) < len(row['rec']):
            missing = [g for g in row['rec'] if f'{g}{host}' not in cell['pairs']]
            if missing:
                notes.append(f'{host}: no pair for {", ".join(missing)}')
    if row['no_rec_why']:
        notes.append(f'no REC: {row["no_rec_why"]}')
    elif row['interp_forced']:
        notes.append('XSPE_MACHINE_INTERP=ON in machine.cmake')
    return '; '.join(notes).replace('|', '\\|') if notes else '-'


def render_markdown(hosts: list[str], rows: list[dict], only_rec: bool = False) -> str:
    """Render summary counts and the machine x mode x host Markdown table."""
    filtered = rows
    if only_rec:
        rec_machines = {r['machine'] for r in rows if r['rec'] or r['no_rec_why'] or r['interp_forced']}
        filtered = [r for r in rows if r['machine'] in rec_machines]

    machines = sorted({r['machine'] for r in rows})
    rec_rows = [r for r in rows if r['rec']]
    lines = [
        f'Derived from `XSPE_MACHINE_REC`, `cmake/recpairs.cmake`, `cmake/pairplans.cmake`, '
        f'and `src/isa/*/cpuhost.cmake`: **{len(machines)}** machines, **{len(rows)}** machine-mode pairs '
        f'({len(rec_rows)} with `XSPE_MACHINE_REC`, {len(rows) - len(rec_rows)} without).',
        '',
        '| Host | Recompiled by default | `REC_ON_REQUEST` | `XSPE_MACHINE_REC` with no pair | No `XSPE_MACHINE_REC` |',
        '| --- | ---: | ---: | ---: | ---: |',
    ]
    for host in hosts:
        counts = {s: 0 for s in ('recompiled', 'on_request', 'no_pair', 'no_rec', 'forced_interp')}
        for r in rows:
            counts[r['cells'][host]['status']] += 1
        lines.append(
            f"| `{host}` | {counts['recompiled']} | {counts['on_request']} | "
            f"{counts['no_pair']} | {counts['no_rec'] + counts['forced_interp']} |"
        )

    lines.append('')
    header = '| Machine | Mode | CPU | `XSPE_MACHINE_REC` | ' + ' | '.join(f'`{h}`' for h in hosts) + ' | Notes |'
    sep = '| --- | --- | --- | --- | ' + ' | '.join('---' for _ in hosts) + ' | --- |'
    lines.extend([header, sep])

    for r in filtered:
        cpu = f"`{r['cpu']}`" if r['cpu'] else '-'
        rec = ' '.join(f'`{g}`' for g in r['rec']) if r['rec'] else '-'
        cells = ' | '.join(format_cell(r['cells'][h]) for h in hosts)
        notes = format_notes(r, hosts)
        lines.append(f"| `{r['machine']}` | `{r['mode']}` | {cpu} | {rec} | {cells} | {notes} |")

    return '\n'.join(lines) + '\n'


def check_repo(root: Path) -> tuple[list[dict], list[str]]:
    """Run all rec-default checks on ROOT and return (on_request_entries, errors)."""
    hosts, _ = discover_hosts(root)
    return check_rec_on_request(root, hosts)


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument('--root', type=Path, default=ROOT, help='source tree root (default: this checkout)')
    ap.add_argument('--check', action='store_true', help='verify XSPE_MACHINE_REC_ON_REQUEST_<host> issue refs (default)')
    ap.add_argument('--list', action='store_true', help='print the machine x mode x host matrix as Markdown')
    ap.add_argument('--markdown', action='store_true', help='alias for --list')
    ap.add_argument('--only-rec', action='store_true', help='with --list, show only machines declaring XSPE_MACHINE_REC / INTERP / NO_REC_WHY')
    args = ap.parse_args(argv)
    root = args.root.resolve()

    want_list = args.list or args.markdown
    want_check = args.check or not want_list

    if want_check:
        entries, errors = check_repo(root)
        if errors:
            for e in errors:
                print(e, file=sys.stderr)
            return 1
        hosts, rows = build_matrix(root)
        machines = len({r['machine'] for r in rows})
        if not want_list:
            print(
                f'check-rec-default: {machines} machine(s), {len(rows)} mode(s), '
                f'{len(entries)} REC_ON_REQUEST entry(ies) checked'
            )
    if want_list:
        hosts, rows = build_matrix(root)
        print(render_markdown(hosts, rows, only_rec=args.only_rec), end='')
    return 0


if __name__ == '__main__':
    sys.exit(main())
