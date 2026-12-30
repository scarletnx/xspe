#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""audit.py - static architectural & presenter-parity audit for Pencil (data/audit.json).

Scans an xspe repository without external dependencies or heavy memory use and emits
deterministic JSON matching the exact schema expected by tools/pencil/web/app.js:

  {
    "version": 1,
    "commit": "<short-sha>",
    "summary": {...},
    "presenter_summary": [...],
    "presenter_parity": [...],
    "findings": [
      {
        "id": "...",
        "certainty": "certain" | "to_be_checked",
        "area": "...",
        "code": "...",
        "targetId": "...",
        "targetLabel": "...",
        "kit": "<machine>" | null,
        "file": "<repo-relative-path>",
        "line": <1-based-int>,
        "message": "..."
      }
    ]
  }

Checks performed:
  - CMake wiring anomalies in src/sys/**/machine.cmake (certain): misnamed GPU variables,
    unknown guest ISAs, unknown OS layers, unresolved device areas.
  - Presenter package parity (certain / to_be_checked): guard-aware present:* calls in
    src/sys/ and src/run/ missing from declared GPU backends, SW-raster interface parity,
    and 3D backend coverage matrix.
  - defhost gaps (certain): (defhost ...) declarations lacking both CTIL_N(...) in
    tools/ctil/resolute/ or tools/ctil/src/ and (defhost-body ...), plus unused
    (defhost-body ...) definitions.
  - Orphan & untested modules (to_be_checked): heuristic static scan of src/dev/, src/os/,
    src/isa/, and src/sys/ against machine.cmake, files.cmake, and tests/**/tests.cmake.
"""

from __future__ import annotations

import argparse
import json
import os
import re
import subprocess
import sys
from collections import Counter, defaultdict
from pathlib import Path

# ---------------------------------------------------------------------------
# Compiled patterns
# ---------------------------------------------------------------------------

RE_LISP_STRIP = re.compile(r'("(?:\\.|[^"\\])*")|#\|[\s\S]*?\|#|;[^\n]*')
RE_LISP_CODE_ONLY = re.compile(r'"(?:\\.|[^"\\])*"|#\|[\s\S]*?\|#|;[^\n]*')
RE_DEFHOST_FORM = re.compile(r'^[ \t]*\((defhost|defhost-body)\s+([^\s()]+)', re.I | re.M)
RE_PRESENT_CALL = re.compile(r'(?<![a-zA-Z0-9_:-])present:(?!:)([a-zA-Z0-9*+_<>/?!=.-]+)', re.I)
RE_TEST_DECL = re.compile(
    r'^\s*(?:add_test\s*\(\s*NAME\s+|(?:ctil_golden|xspe_eval_test|xspe_lower_run|'
    r'xspe_lower_test|xspe_picture_tests|xspe_shown_picture_test|xspe_rsx_pixel_test)\s*\(\s*)'
    r'([A-Za-z0-9_.-]+)',
    re.I,
)
RE_CTIL_N = re.compile(r'CTIL_N\s*\(\s*([a-zA-Z0-9_]+)\s*\)')
RE_KIT_HOST = re.compile(r'\bkit_(host_[a-zA-Z0-9_]+)\b')

AREA_ORDER = {
    "CMake wiring": 0,
    "Presenter parity": 1,
    "defhost gap": 2,
    "Orphan module": 3,
    "Untested module": 4,
}

GPU_HOST_ISAS = frozenset({
    "vk", "spirv", "dx12", "dxil", "mtl", "air", "i915", "adreno", "voodoo", "cuda", "rdna", "rocm",
})

PIXEL_EXPORT_FILES = (
    "src/present/pixelpicture.lisp",
    "src/present/pixeldraws.lisp",
    "src/present/pixelbatch.lisp",
    "src/present/nopixelpicture.lisp",
    "src/present/nopixeldraws.lisp",
)


# ---------------------------------------------------------------------------
# Path & text helpers
# ---------------------------------------------------------------------------


def norm_path(p: str) -> str:
    """Normalize a repo-relative POSIX path without filesystem resolution."""
    parts: list[str] = []
    for seg in p.replace("\\", "/").split("/"):
        if seg == "..":
            if parts:
                parts.pop()
        elif seg and seg != ".":
            parts.append(seg)
    return "/".join(parts)


def strip_lisp_comments(src: str) -> str:
    """Strip Lisp comments while preserving string literals."""
    return RE_LISP_STRIP.sub(lambda m: m.group(1) if m.group(1) is not None else "", src)


def strip_lisp_comments_and_strings(src: str) -> str:
    """Blank Lisp comments and string literals while keeping exact line numbers."""
    return RE_LISP_CODE_ONLY.sub(lambda m: "\n" * m.group(0).count("\n"), src)


def balanced_paren(s: str, start: int) -> str:
    """Return balanced S-expression slice starting at index start."""
    depth = 0
    in_str = False
    esc = False
    for i in range(start, len(s)):
        c = s[i]
        if in_str:
            if esc:
                esc = False
            elif c == "\\":
                esc = True
            elif c == '"':
                in_str = False
        elif c == '"':
            in_str = True
        elif c == "(":
            depth += 1
        elif c == ")":
            depth -= 1
            if depth == 0:
                return s[start : i + 1]
    return s[start:]


def parse_cmake_statements(text: str) -> list[tuple[int, str]]:
    """Yield (start_line, joined_statement) with # comments outside quotes stripped."""
    stmts: list[tuple[int, str]] = []
    buf: list[str] = []
    start_ln = 1
    depth = 0
    for ln, raw in enumerate(text.splitlines(), 1):
        in_q = False
        esc = False
        cut = len(raw)
        for idx, ch in enumerate(raw):
            if in_q:
                if esc:
                    esc = False
                elif ch == "\\":
                    esc = True
                elif ch == '"':
                    in_q = False
            else:
                if ch == '"':
                    in_q = True
                elif ch == "#":
                    cut = idx
                    break
        line = raw[:cut].strip()
        if not line:
            continue
        if not buf:
            start_ln = ln
        buf.append(line)
        depth += line.count("(") - line.count(")")
        if depth <= 0:
            stmts.append((start_ln, " ".join(buf)))
            buf = []
            depth = 0
    if buf:
        stmts.append((start_ln, " ".join(buf)))
    return stmts


def lisp_sym_to_c_name(sym: str) -> str:
    """Convert a Lisp defhost symbol name to its CTIL C identifier."""
    s = sym.split(":")[-1].lower()
    out: list[str] = []
    for ch in s:
        if ch.isalnum():
            out.append(ch)
        elif ch in ("-", "_"):
            out.append("_")
        else:
            out.append(f"_{ord(ch)}")
    return "".join(out)


def classify_defhost_lisp_body(form_txt: str) -> str:
    """Classify the Lisp reference body inside (defhost name (params) ret [doc] [body...]).

    Returns 'ref-body' if a non-trivial Lisp implementation body is present,
    'stub-body' if only nil/0/t, or 'none' if no body forms exist.
    """
    clean = strip_lisp_comments(form_txt).strip()
    if not (clean.startswith("(") and clean.endswith(")")):
        return "none"
    inner = clean[1:-1].strip()
    forms: list[str] = []
    i = 0
    n = len(inner)
    while i < n:
        while i < n and inner[i].isspace():
            i += 1
        if i >= n:
            break
        if inner[i] == "(":
            sub = balanced_paren(inner, i)
            forms.append(sub)
            i += len(sub)
        elif inner[i] == '"':
            j = i + 1
            esc = False
            while j < n:
                if esc:
                    esc = False
                elif inner[j] == "\\":
                    esc = True
                elif inner[j] == '"':
                    j += 1
                    break
                j += 1
            forms.append(inner[i:j])
            i = j
        else:
            j = i
            while j < n and not inner[j].isspace() and inner[j] not in "()":
                j += 1
            forms.append(inner[i:j])
            i = j
    body = forms[4:]
    if len(body) >= 2 and body[0].startswith('"'):
        body = body[1:]
    if not body:
        return "none"
    if len(body) == 1 and body[0].lower() in ("nil", "0", "t"):
        return "stub-body"
    return "ref-body"


def extract_package_exports(src: str, pkg_name: str | None = None) -> tuple[list[str], set[str], set[str]]:
    """Return (packages_defined, exported_syms, used_pkgs) from a Lisp file."""
    clean = strip_lisp_comments(src)
    pkgs: list[str] = []
    exports: set[str] = set()
    uses: set[str] = set()
    sym_re = re.compile(r'(?:#:|[:])?([a-zA-Z0-9*+_<>/?!=.-]+)')
    for m in re.finditer(r'\(defpackage\s+(?:#:|[:])?([a-zA-Z0-9_.-]+)', clean, re.I):
        p = m.group(1).lower()
        pkgs.append(p)
        if pkg_name is not None and p != pkg_name:
            continue
        form = balanced_paren(clean, m.start())
        for em in re.finditer(r'\(:export\b', form, re.I):
            ef = balanced_paren(form, em.start())[len("(:export") : -1]
            for tok in sym_re.findall(ef):
                exports.add(tok.lower())
        for um in re.finditer(r'\(:use\b', form, re.I):
            uf = balanced_paren(form, um.start())[len("(:use") : -1]
            for tok in sym_re.findall(uf):
                tl = tok.lower()
                if tl not in ("cl", "common-lisp"):
                    uses.add(tl)
    if pkg_name is None or re.search(
        r'\(in-package\s+(?:#:|[:])?' + re.escape(pkg_name) + r'\)', clean, re.I
    ):
        for em in re.finditer(r'\(export\s+\'?\(', clean, re.I):
            pstart = clean.find("(", em.start() + 7)
            if pstart != -1:
                ef = balanced_paren(clean, pstart)[1:-1]
                for tok in sym_re.findall(ef):
                    exports.add(tok.lower())
        for em in re.finditer(r'\(export\s+\'([a-zA-Z0-9*+_<>/?!=.-]+)', clean, re.I):
            exports.add(em.group(1).lower())
    return pkgs, exports, uses


# ---------------------------------------------------------------------------
# Repository discovery (streaming, repo-relative paths only)
# ---------------------------------------------------------------------------


def detect_git_commit(root: Path) -> str:
    """Return short HEAD SHA when root is a git checkout, else 'worktree'."""
    try:
        res = subprocess.run(
            ["git", "-C", str(root), "rev-parse", "--short", "HEAD"],
            capture_output=True,
            text=True,
            check=True,
        )
        sha = res.stdout.strip()
        return sha or "worktree"
    except Exception:
        return "worktree"


def collect_repo_inventory(root: Path) -> dict:
    """Walk root to collect sorted repo-relative paths and small CMake texts."""
    cmake_files: dict[str, str] = {}
    src_lisp_files: list[str] = []
    resolute_files: list[str] = []
    all_src_rel: list[str] = []

    root_cmake = root / "CMakeLists.txt"
    if root_cmake.is_file():
        cmake_files["CMakeLists.txt"] = root_cmake.read_text(encoding="utf-8", errors="replace")

    for prefix in ("cmake", "src", "tests", "tools/ctil/resolute", "tools/ctil/src"):
        base = root / prefix
        if not base.is_dir():
            continue
        for dirpath, dirnames, filenames in os.walk(base):
            dirnames[:] = sorted(
                d for d in dirnames if not d.startswith(".") and not d.startswith("build") and d != "__pycache__"
            )
            for fn in sorted(filenames):
                p = Path(dirpath) / fn
                rel = p.relative_to(root).as_posix()
                if rel.startswith("tests/golden/"):
                    continue
                if fn.endswith(".cmake") or fn == "CMakeLists.txt":
                    cmake_files[rel] = p.read_text(encoding="utf-8", errors="replace")
                elif rel.startswith("src/") and fn.endswith(".lisp"):
                    src_lisp_files.append(rel)
                elif rel.startswith(("tools/ctil/resolute/", "tools/ctil/src/")) and fn.endswith(
                    (".c", ".h", ".inc")
                ):
                    resolute_files.append(rel)
                if rel.startswith("src/"):
                    all_src_rel.append(rel)

    src_lisp_files.sort()
    resolute_files.sort()
    all_src_rel.sort()
    return {
        "cmake_files": cmake_files,
        "src_lisp_files": src_lisp_files,
        "resolute_files": resolute_files,
        "all_src_rel": all_src_rel,
    }


# ---------------------------------------------------------------------------
# Presenter backend discovery & CMake conditional evaluator
# ---------------------------------------------------------------------------


def parse_present_backends(root: Path, cmake_files: dict[str, str], src_lisp_set: set[str]) -> dict:
    """Dynamically discover all GPU presenter backends from src/present/files.cmake."""
    pfc = cmake_files.get("src/present/files.cmake", "")
    sf = cmake_files.get("src/files.cmake", "")

    pres_vars: dict[str, list[str]] = {}
    for _, st in parse_cmake_statements(pfc):
        m = re.match(r'^set\s*\(\s*(XSPE_PRESENT_[A-Z0-9_]+)\s*(.*)\)$', st, re.I)
        if m:
            pres_vars[m.group(1)] = m.group(2).split()

    def resolve_var(var: str, seen: set[str] | None = None) -> list[str]:
        if seen is None:
            seen = set()
        if var in seen:
            return []
        seen.add(var)
        out: list[str] = []
        for tok in pres_vars.get(var, []):
            vm = re.match(r'^\$\{(XSPE_PRESENT_[A-Z0-9_]+)\}$', tok)
            if vm:
                out.extend(resolve_var(vm.group(1), seen))
            else:
                p2 = norm_path(
                    tok.replace("${CMAKE_CURRENT_LIST_DIR}/", "src/present/").replace("${PROJECT_SOURCE_DIR}/", "")
                )
                if p2 in src_lisp_set:
                    out.append(p2)
        return out

    gpu_files: dict[str, list[str]] = {}
    current_gpu: str | None = None
    in_dispatch = False
    dispatch_depth = 0
    for _, st in parse_cmake_statements(pfc):
        m_if = re.match(r'^if\s*\(\s*XSPE_GPU\s+STREQUAL\s+"([^"]+)"\s*\)$', st, re.I)
        if not in_dispatch and m_if:
            current_gpu = m_if.group(1)
            in_dispatch = True
            dispatch_depth = 1
            gpu_files.setdefault(current_gpu, [])
            continue
        if in_dispatch:
            if re.match(r'^if\s*\(', st, re.I):
                dispatch_depth += 1
                continue
            if dispatch_depth == 1:
                m_elif = re.match(r'^elseif\s*\(\s*XSPE_GPU\s+STREQUAL\s+"([^"]+)"\s*\)$', st, re.I)
                if m_elif:
                    current_gpu = m_elif.group(1)
                    gpu_files.setdefault(current_gpu, [])
                    continue
                if re.match(r'^else\s*\(\s*\)$', st, re.I):
                    current_gpu = "vk"
                    gpu_files.setdefault(current_gpu, [])
                    continue
            if re.match(r'^endif\s*\(\s*\)$', st, re.I):
                dispatch_depth -= 1
                if dispatch_depth <= 0:
                    in_dispatch = False
                    current_gpu = None
                    dispatch_depth = 0
                continue
            if current_gpu:
                m_app = re.match(r'^list\s*\(\s*APPEND\s+XSPE_LISP\s+(.*)\)$', st, re.I)
                if m_app:
                    for tok in m_app.group(1).split():
                        vm = re.match(r'^\$\{(XSPE_PRESENT_[A-Z0-9_]+)\}$', tok)
                        if vm:
                            gpu_files[current_gpu].extend(resolve_var(vm.group(1)))
                        else:
                            p2 = norm_path(
                                tok.replace("${CMAKE_CURRENT_LIST_DIR}/", "src/present/").replace(
                                    "${PROJECT_SOURCE_DIR}/", ""
                                )
                            )
                            if p2 in src_lisp_set:
                                gpu_files[current_gpu].append(p2)

    def parse_gpu_regex(src_text: str, var_name: str) -> set[str]:
        matched: set[str] = set()
        stmts = parse_cmake_statements(src_text)
        for idx, (_, st) in enumerate(stmts):
            if re.match(r'^set\s*\(\s*' + re.escape(var_name) + r'\s+ON\s*\)$', st, re.I) and idx > 0:
                prev = stmts[idx - 1][1]
                for rm in re.finditer(r'XSPE_GPU\s+MATCHES\s+"\^\(([^)]+)\)\$"', prev):
                    matched.update(rm.group(1).split("|"))
                for sm in re.finditer(r'XSPE_GPU\s+STREQUAL\s+"([^"]+)"', prev):
                    matched.add(sm.group(1))
        return matched

    swraster_gpus = parse_gpu_regex(pfc, "XSPE_PRESENT_SWRASTER")
    clears_only_gpus = parse_gpu_regex(pfc, "XSPE_PRESENT_CLEARS_ONLY")
    guest_mem_gpus = parse_gpu_regex(pfc, "XSPE_PRESENT_GUEST_MEMORY")
    raster_gpus = parse_gpu_regex(sf, "XSPE_GPU_HAS_RASTER")
    grv_fp_gpus = parse_gpu_regex(sf, "XSPE_GPU_DRAWS_GRV")
    pixels_gpus = raster_gpus | parse_gpu_regex(sf, "XSPE_GPU_HAS_PIXELS")

    lisp_cache: dict[str, str] = {}

    def read_lisp(rel: str) -> str:
        if rel not in lisp_cache:
            lisp_cache[rel] = (root / rel).read_text(encoding="utf-8", errors="replace")
        return lisp_cache[rel]

    pixel_exports: set[str] = set()
    for pf in PIXEL_EXPORT_FILES:
        if pf in src_lisp_set:
            _, ex, _ = extract_package_exports(read_lisp(pf), "present")
            pixel_exports |= ex

    if "dx12" in gpu_files and "XSPE_PRESENT_DX12_GRV" in pres_vars:
        gpu_files["dx12"].extend(resolve_var("XSPE_PRESENT_DX12_GRV"))

    backends: dict[str, dict] = {}
    for gpu, flist in sorted(gpu_files.items()):
        uniq_files = list(dict.fromkeys(flist))
        exports: set[str] = set()
        uses: set[str] = set()
        pkg_file = ""
        for f in uniq_files:
            if f.startswith("src/present/") and (f.endswith("pkg.lisp") or f.endswith("package.lisp")):
                pkg_file = f
            _, ex, us = extract_package_exports(read_lisp(f), "present")
            exports |= ex
            uses |= us
        backends[gpu] = {
            "gpu": gpu,
            "pkg_file": pkg_file or "src/present/files.cmake",
            "files": uniq_files,
            "exports": exports,
            "uses": uses,
            "caps": {
                "VK": gpu == "vk",
                "DX12": gpu == "dx12",
                "SWRASTER": gpu in swraster_gpus,
                "GRV_FP": gpu in grv_fp_gpus,
                "CLEARS_ONLY": gpu in clears_only_gpus,
                "GUEST_MEMORY": gpu in guest_mem_gpus,
                "RASTER": gpu in raster_gpus,
                "PIXELS": gpu in pixels_gpus,
            },
        }
    return {"backends": backends, "pixel_exports": pixel_exports}


def eval_cmake_gpu_cond(cond: str, gpu: str, caps: dict[str, bool]) -> bool:
    """Evaluate a CMake conditional expression for a given GPU backend."""
    c = cond.strip()
    while c.startswith("(") and c.endswith(")") and balanced_paren(c, 0) == c:
        c = c[1:-1].strip()
    for op in (" OR ", " AND "):
        parts: list[str] = []
        depth = 0
        start = 0
        i = 0
        while i < len(c):
            if c[i] == "(":
                depth += 1
            elif c[i] == ")":
                depth -= 1
            elif depth == 0 and c[i : i + len(op)] == op:
                parts.append(c[start:i])
                i += len(op)
                start = i
                continue
            i += 1
        if parts:
            parts.append(c[start:])
            if op == " OR ":
                return any(eval_cmake_gpu_cond(p, gpu, caps) for p in parts)
            return all(eval_cmake_gpu_cond(p, gpu, caps) for p in parts)

    neg = False
    if c.startswith("NOT "):
        neg = True
        c = c[4:].strip()
        if c.startswith("(") and c.endswith(")") and balanced_paren(c, 0) == c:
            return not eval_cmake_gpu_cond(c[1:-1], gpu, caps)

    if c == "XSPE_GPU_HAS_VK":
        val = caps["VK"]
    elif c == "XSPE_GPU_HAS_DX12":
        val = caps["DX12"]
    elif c == "XSPE_PRESENT_SWRASTER":
        val = caps["SWRASTER"]
    elif c == "XSPE_PRESENT_GRV_FP":
        val = caps["GRV_FP"]
    elif c == "XSPE_PRESENT_CLEARS_ONLY":
        val = caps["CLEARS_ONLY"]
    elif c == "XSPE_PRESENT_GUEST_MEMORY":
        val = caps["GUEST_MEMORY"]
    elif c == "XSPE_GPU_HAS_RASTER":
        val = caps["RASTER"]
    elif c == "XSPE_GPU_HAS_PIXELS":
        val = caps["PIXELS"]
    elif c == "XSPE_VOODOO_GPU":
        val = gpu == "voodoo"
    elif c == "XSPE_GRVX64":
        val = True
    elif re.match(r'^XSPE_GPU\s+STREQUAL\s+"?([^"\s]+)"?$', c):
        m = re.match(r'^XSPE_GPU\s+STREQUAL\s+"?([^"\s]+)"?$', c)
        assert m is not None
        val = gpu == m.group(1)
    elif re.match(r'^XSPE_GPU\s+MATCHES\s+"([^"]+)"$', c):
        m = re.match(r'^XSPE_GPU\s+MATCHES\s+"([^"]+)"$', c)
        assert m is not None
        val = bool(re.search(m.group(1), gpu))
    elif re.match(r'^XSPE_MODE\s+STREQUAL\s+"?lle"?$', c):
        val = False
    else:
        val = True
    return (not val) if neg else val


def active_machine_files_for_gpu(
    cmake_files: dict[str, str],
    src_lisp_set: set[str],
    mach: str,
    main_files: list[str],
    gpu: str,
    caps: dict[str, bool],
) -> set[str]:
    """Return active src/sys/<mach>/*.lisp paths for a given XSPE_GPU backend."""
    base_dir = f"src/sys/{mach}"
    active: set[str] = {f for f in main_files if f in src_lisp_set}
    fc_path = f"{base_dir}/files.cmake"
    if fc_path not in cmake_files:
        return active
    stack: list[list[bool]] = []
    for _, st in parse_cmake_statements(cmake_files[fc_path]):
        m = re.match(r'^(if|elseif|else|endif)\s*\((.*)\)$', st, re.I)
        if m:
            kw, arg = m.group(1).lower(), m.group(2)
            if kw == "if":
                parent_on = all(x[1] for x in stack)
                cv = eval_cmake_gpu_cond(arg, gpu, caps) if parent_on else False
                stack.append([cv, cv])
            elif kw == "elseif" and stack:
                parent_on = all(x[1] for x in stack[:-1])
                if stack[-1][0] or not parent_on:
                    stack[-1][1] = False
                else:
                    cv = eval_cmake_gpu_cond(arg, gpu, caps)
                    stack[-1][0] = cv
                    stack[-1][1] = cv
            elif kw == "else" and stack:
                parent_on = all(x[1] for x in stack[:-1])
                if stack[-1][0] or not parent_on:
                    stack[-1][1] = False
                else:
                    stack[-1][0] = True
                    stack[-1][1] = True
            elif kw == "endif" and stack:
                stack.pop()
            continue
        if not all(x[1] for x in stack):
            continue
        if re.match(r'^return\s*\(', st, re.I):
            break
        for tok in re.findall(r'\$\{CMAKE_CURRENT_LIST_DIR\}/([a-zA-Z0-9_./-]+\.lisp)', st):
            p2 = norm_path(f"{base_dir}/{tok}")
            if p2 in src_lisp_set:
                active.add(p2)
        for tok in re.findall(r'\$\{PROJECT_SOURCE_DIR\}/([a-zA-Z0-9_./-]+\.lisp)', st):
            p2 = norm_path(tok)
            if p2 in src_lisp_set:
                active.add(p2)
    return active


# ---------------------------------------------------------------------------
# Audit runner
# ---------------------------------------------------------------------------


def make_finding(
    fid: str,
    certainty: str,
    area: str,
    code: str,
    target_id: str,
    target_label: str,
    kit: str | None,
    file_path: str,
    line: int,
    message: str,
) -> dict:
    """Construct a single finding record matching tools/pencil/web/app.js."""
    if certainty not in ("certain", "to_be_checked"):
        raise ValueError(f"invalid certainty: {certainty!r}")
    return {
        "id": fid,
        "certainty": certainty,
        "area": area,
        "code": code,
        "targetId": target_id,
        "targetLabel": target_label,
        "kit": kit,
        "file": norm_path(file_path),
        "line": max(1, int(line)),
        "message": message,
    }


def run_audit(root: Path) -> dict:
    """Analyze the xspe checkout at root and return the complete audit JSON payload."""
    root = root.resolve()
    commit = detect_git_commit(root)
    inv = collect_repo_inventory(root)
    cmake_files: dict[str, str] = inv["cmake_files"]
    src_lisp_files: list[str] = inv["src_lisp_files"]
    src_lisp_set = set(src_lisp_files)
    resolute_files: list[str] = inv["resolute_files"]

    # 1. Discover ISAs, devices, OS layers, and libs
    isas: dict[str, dict] = {}
    for path in sorted(cmake_files):
        m = re.match(r'^src/isa/([^/]+)/files\.cmake$', path)
        if m:
            isa = m.group(1)
            isas[isa] = {
                "id": isa,
                "file": path,
                "is_host": f"src/isa/{isa}/cpuhost.cmake" in cmake_files,
            }
        m_hi = re.match(r'^src/hostisa/([^/]+)/files\.cmake$', path)
        if m_hi:
            hi = f"hostisa/{m_hi.group(1)}"
            isas[hi] = {"id": hi, "file": path, "is_host": True}

    devs: dict[str, dict] = {}
    dev_dirs_with_cmake: set[str] = set()
    for path in sorted(cmake_files):
        if path.startswith("src/dev/") and path.endswith("/files.cmake"):
            dmod = path[len("src/") : -len("/files.cmake")]
            dev_dirs_with_cmake.add(dmod)
            devs[dmod] = {"id": dmod, "file": path, "files": [], "has_cmake": True}
    for path in src_lisp_files:
        if path.startswith("src/dev/"):
            rel = path[len("src/") :]
            parts = rel.split("/")
            matched = None
            for depth in range(len(parts) - 1, 1, -1):
                cand = "/".join(parts[:depth])
                if cand in dev_dirs_with_cmake:
                    matched = cand
                    break
            if matched is None:
                cand = "/".join(parts[: min(3, len(parts) - 1)])
                if cand not in devs:
                    devs[cand] = {"id": cand, "file": path, "files": [], "has_cmake": False}
                matched = cand
            devs[matched]["files"].append(path)

    os_layers: dict[str, dict] = {}
    for path in sorted(cmake_files):
        if path.startswith("src/os/") and path.endswith("/files.cmake"):
            omod = path[len("src/") : -len("/files.cmake")]
            os_layers[omod] = {"id": omod, "file": path, "files": []}
    for path in src_lisp_files:
        if path.startswith("src/os/"):
            rel = path[len("src/") :]
            parts = rel.split("/")
            matched = None
            for depth in range(len(parts) - 1, 1, -1):
                cand = "/".join(parts[:depth])
                if cand in os_layers:
                    matched = cand
                    break
            if matched is None and len(parts) >= 3:
                cand = "/".join(parts[:2])
                if cand not in os_layers:
                    os_layers[cand] = {"id": cand, "file": path, "files": []}
                matched = cand
            if matched:
                os_layers[matched]["files"].append(path)

    libs: dict[str, dict] = {"lib/core": {"id": "lib/core", "file": "src/files.cmake"}}
    for path in sorted(cmake_files):
        m = re.match(r'^src/lib/([^/]+)/files\.cmake$', path)
        if m:
            libs[f"lib/{m.group(1)}"] = {"id": f"lib/{m.group(1)}", "file": path}

    # 2. Scan tools/ctil/resolute/ and tools/ctil/src/ line-by-line for C host impls
    resolute_impls: set[str] = set()
    resolute_dirs: set[str] = set()
    for path in resolute_files:
        if path.startswith("tools/ctil/resolute/"):
            parts = path.split("/")
            resolute_dirs.add(f"resolute/{parts[3]}" if len(parts) > 4 else "resolute/root")
        with (root / path).open("r", encoding="utf-8", errors="replace") as fh:
            for line in fh:
                for m in RE_CTIL_N.finditer(line):
                    nm = m.group(1)
                    resolute_impls.add(nm)
                    if not nm.startswith("host_"):
                        resolute_impls.add("host_" + nm)
                for m in RE_KIT_HOST.finditer(line):
                    resolute_impls.add(m.group(1))
                if "CTIL_N(host_" in line and "##" in line:
                    mp = re.search(r'CTIL_N\(\s*(host_[a-zA-Z0-9_]+)##', line)
                    if mp:
                        pref = mp.group(1)
                        for suffix in ("8", "16", "32", "64", "128"):
                            resolute_impls.add(pref + suffix)

    # 3. Parse presenter backends
    pres_info = parse_present_backends(root, cmake_files, src_lisp_set)
    pres_backends: dict[str, dict] = pres_info["backends"]
    pixel_exports: set[str] = pres_info["pixel_exports"]

    # 4. Discover machines from src/sys/**/machine.cmake
    findings: list[dict] = []
    guest_expansions: dict[str, list[str]] = defaultdict(list)
    gc_src = cmake_files.get("cmake/guests.cmake", "")
    for m in re.finditer(
        r'if\s*\(\s*"([^"]+)"\s+IN_LIST[^)]*\)\s*\n\s*list\s*\(\s*APPEND\s+\S+\s+([^)]+)\)', gc_src
    ):
        guest_expansions[m.group(1)].extend(m.group(2).split())

    machines: dict[str, dict] = {}
    for path in sorted(cmake_files):
        if not (path.startswith("src/sys/") and path.endswith("/machine.cmake")):
            continue
        mach = path[len("src/sys/") : -len("/machine.cmake")]
        mc = cmake_files[path]
        base_dir = f"src/sys/{mach}"

        guests: list[str] = []
        explicit_gpus: list[str] = []
        os_names: list[tuple[str, int]] = []
        declared_areas: list[tuple[str, int]] = []
        main_files: list[str] = []
        pixels_rules: list[str] = []

        for ln, st in parse_cmake_statements(mc):
            m_bad_gpu = re.match(r'^set\s*\(\s*(XSPE_MACHINE_GPU_BACKENDS)\s+([^)]*)\)$', st)
            if m_bad_gpu:
                bad_var = m_bad_gpu.group(1)
                bad_val = " ".join(m_bad_gpu.group(2).split())
                findings.append(
                    make_finding(
                        fid=f"A-cmake-gpuvar-{mach}-{ln}",
                        certainty="certain",
                        area="CMake wiring",
                        code="MISNAMED_GPU_VAR",
                        target_id=f"machine:{mach}",
                        target_label=mach,
                        kit=mach,
                        file_path=path,
                        line=ln,
                        message=(
                            f"Sets {bad_var} {bad_val}, which src/files.cmake ignores "
                            f"(expected XSPE_MACHINE_GPUS)."
                        ),
                    )
                )

            m_set = re.match(r'^set\s*\(\s*([A-Za-z0-9_]+)\s+(.*)\)$', st)
            if m_set:
                var, val = m_set.group(1), m_set.group(2).strip()
                val = re.sub(r'\s+CACHE\s+.*$', "", val).strip()
                toks = [t.strip('"') for t in val.split() if t.strip('"')]
                if var == "XSPE_GUESTS":
                    guests.extend(t for t in toks if t not in guests)
                elif var == "XSPE_MACHINE_GPUS":
                    explicit_gpus.extend(t for t in toks if t not in explicit_gpus)
                elif var == "XSPE_MACHINE_OS" and toks:
                    os_names.append((toks[0], ln))
                elif var in (
                    "XSPE_MACHINE_AREAS",
                    "XSPE_MACHINE_BASE",
                    "XSPE_MACHINE_DEV_AREAS",
                    "XSPE_MACHINE_DEVICE_AREAS",
                    "XSPE_MACHINE_HLE_AREAS",
                    "XSPE_MACHINE_SERVICE_AREAS",
                ):
                    declared_areas.extend((t, ln) for t in toks)
                elif var == "XSPE_MACHINE_PIXELS":
                    pixels_rules.extend(t for t in toks if t not in pixels_rules)
                elif var == "XSPE_MACHINE_MAIN":
                    for t in toks:
                        p2 = norm_path(
                            t.replace("${CMAKE_CURRENT_LIST_DIR}", base_dir).replace("${PROJECT_SOURCE_DIR}/", "")
                        )
                        if p2.endswith(".lisp") and p2 not in main_files:
                            main_files.append(p2)

            m_app = re.match(r'^list\s*\(\s*APPEND\s+([A-Za-z0-9_]+)\s+(.*)\)$', st)
            if m_app:
                var = m_app.group(1)
                toks = [t.strip('"') for t in m_app.group(2).split() if t.strip('"')]
                if var == "XSPE_GUESTS":
                    guests.extend(t for t in toks if t not in guests)
                elif var == "XSPE_MACHINE_GPUS":
                    explicit_gpus.extend(t for t in toks if t not in explicit_gpus)
                elif var in (
                    "XSPE_MACHINE_DEVICE_AREAS",
                    "XSPE_MACHINE_BASE",
                    "XSPE_MACHINE_AREAS",
                ):
                    declared_areas.extend((t, ln) for t in toks)

        expanded_guests = list(dict.fromkeys(guests))
        for g in list(expanded_guests):
            for extra in guest_expansions.get(g, []):
                if extra not in expanded_guests:
                    expanded_guests.append(extra)

        fc_text = cmake_files.get(f"{base_dir}/files.cmake", "")
        wired_devs: set[str] = set()
        wired_os: set[str] = set()
        for tok in re.findall(
            r'(?:src/|PROJECT_SOURCE_DIR\}/|\.\./\.\./)(dev/[a-zA-Z0-9_/-]+|os/[a-zA-Z0-9_/-]+|isa/[a-zA-Z0-9_-]+)',
            fc_text,
        ):
            if tok.startswith("dev/"):
                for dmod in devs:
                    if tok == dmod or tok.startswith(dmod + "/"):
                        wired_devs.add(dmod)
            elif tok.startswith("os/"):
                for omod in os_layers:
                    if tok == omod or tok.startswith(omod + "/"):
                        wired_os.add(omod)
            elif tok.startswith("isa/"):
                iname = tok.split("/")[1]
                if iname in isas and iname not in expanded_guests:
                    expanded_guests.append(iname)

        for os_name, os_ln in os_names:
            if os_name.startswith("$"):
                continue
            if f"os/{os_name}" in os_layers:
                wired_os.add(f"os/{os_name}")
            else:
                findings.append(
                    make_finding(
                        fid=f"A-cmake-os-{mach}-{os_name}-{os_ln}",
                        certainty="certain",
                        area="CMake wiring",
                        code="UNKNOWN_MACHINE_OS",
                        target_id=f"machine:{mach}",
                        target_label=mach,
                        kit=mach,
                        file_path=path,
                        line=os_ln,
                        message=f"XSPE_MACHINE_OS names {os_name}, but src/os/{os_name} does not exist.",
                    )
                )

        for area, area_ln in declared_areas:
            if area.startswith("$"):
                continue
            if area.startswith("dev/"):
                if area in devs:
                    wired_devs.add(area)
                else:
                    matched = [d for d in devs if d.startswith(area + "/") or area.startswith(d + "/")]
                    if matched:
                        wired_devs.update(matched)
                    else:
                        findings.append(
                            make_finding(
                                fid=f"A-cmake-dev-{mach}-{area.replace('/', '_')}-{area_ln}",
                                certainty="certain",
                                area="CMake wiring",
                                code="UNRESOLVED_DEVICE_AREA",
                                target_id=f"machine:{mach}",
                                target_label=mach,
                                kit=mach,
                                file_path=path,
                                line=area_ln,
                                message=f"Declared device area {area} has no matching src/{area} module.",
                            )
                        )
            elif area.startswith("os/"):
                if area in os_layers:
                    wired_os.add(area)
                else:
                    matched = [o for o in os_layers if o == "/".join(area.split("/")[:2])]
                    if matched:
                        wired_os.update(matched)

        for g in expanded_guests:
            if g.startswith("$"):
                continue
            if g not in isas:
                findings.append(
                    make_finding(
                        fid=f"A-cmake-isa-{mach}-{g}",
                        certainty="certain",
                        area="CMake wiring",
                        code="UNKNOWN_GUEST_ISA",
                        target_id=f"machine:{mach}",
                        target_label=mach,
                        kit=mach,
                        file_path=path,
                        line=1,
                        message=f"XSPE_GUESTS lists {g}, but src/isa/{g}/files.cmake was not found.",
                    )
                )

        machines[mach] = {
            "id": mach,
            "file": path,
            "guests": [g for g in expanded_guests if not g.startswith("$")],
            "gpus": explicit_gpus if explicit_gpus else ["vk"],
            "os": sorted(wired_os),
            "devs": sorted(wired_devs),
            "main_files": main_files,
            "pixels": pixels_rules,
        }

    # 5. Stream src/**/*.lisp one file at a time for defhost, present: calls, and guest ISA refs
    mach_prefixes = sorted(machines.keys(), key=len, reverse=True)

    def owner_of_src_file(path: str) -> str:
        if path.startswith("src/sys/"):
            rest = path[len("src/sys/") :]
            for m in mach_prefixes:
                if rest == m or rest.startswith(m + "/"):
                    return f"machine:{m}"
            return f"sys:{rest.split('/')[0]}"
        if path.startswith("src/isa/"):
            return f"isa:{path.split('/')[2]}"
        if path.startswith("src/hostisa/"):
            return f"isa:hostisa/{path.split('/')[2]}"
        if path.startswith("src/dev/"):
            rel = path[len("src/") :]
            parts = rel.split("/")
            for depth in range(len(parts) - 1, 1, -1):
                cand = "/".join(parts[:depth])
                if cand in devs:
                    return f"dev:{cand}"
            return f"dev:{'/'.join(parts[:2])}"
        if path.startswith("src/os/"):
            rel = path[len("src/") :]
            parts = rel.split("/")
            for depth in range(len(parts) - 1, 1, -1):
                cand = "/".join(parts[:depth])
                if cand in os_layers:
                    return f"os:{cand}"
            return f"os:{'/'.join(parts[:2])}"
        if path.startswith("src/lib/"):
            parts = path.split("/")
            if len(parts) > 3 and f"lib/{parts[2]}" in libs:
                return f"lib:lib/{parts[2]}"
            return "lib:lib/core"
        if path.startswith("src/present/"):
            return "present:shared"
        if path.startswith("src/run/"):
            return "run:core"
        return "core:core"

    defhost_decls: dict[str, list[dict]] = defaultdict(list)
    defhost_bodies: dict[str, list[dict]] = defaultdict(list)
    present_calls_by_file: dict[str, list[tuple[str, int]]] = defaultdict(list)

    for path in src_lisp_files:
        src = (root / path).read_text(encoding="utf-8", errors="replace")
        owner = owner_of_src_file(path)

        if "defhost" in src.lower():
            for mf in RE_DEFHOST_FORM.finditer(src):
                form_kind = mf.group(1).lower()
                sym = mf.group(2)
                if sym.startswith((",", "`")):
                    continue
                ln = src.count("\n", 0, mf.start()) + 1
                cn = lisp_sym_to_c_name(sym)
                if form_kind == "defhost":
                    form_txt = balanced_paren(src, src.find("(", mf.start()))
                    body_status = classify_defhost_lisp_body(form_txt)
                    defhost_decls[cn].append({
                        "sym": sym,
                        "cname": cn,
                        "file": path,
                        "line": ln,
                        "owner": owner,
                        "lisp_body": body_status,
                    })
                else:
                    defhost_bodies[cn].append({
                        "sym": sym,
                        "cname": cn,
                        "file": path,
                        "line": ln,
                        "owner": owner,
                    })

        if owner.startswith("machine:") and "isa." in src.lower():
            mobj = machines[owner[8:]]
            for im in re.finditer(r'(?<![a-zA-Z0-9_-])(?::)?isa\.([a-zA-Z0-9_-]+)(?::|\b)', src, re.I):
                iname = im.group(1).lower()
                if iname in ("a32", "a64"):
                    iname = "arm"
                if iname in isas and iname not in GPU_HOST_ISAS and iname not in mobj["guests"]:
                    mobj["guests"].append(iname)

        if "present:" in src.lower():
            code_only = strip_lisp_comments_and_strings(src)
            for pm in RE_PRESENT_CALL.finditer(code_only):
                ln = code_only.count("\n", 0, pm.start()) + 1
                present_calls_by_file[path].append((pm.group(1).lower(), ln))

    # 6. Discover CTests & map suites to modules
    test_suites: dict[str, int] = {}
    module_tests: dict[str, list[str]] = defaultdict(list)
    mach_slugs = {m: m.replace("/", "_") for m in machines}
    dev_leaf_to_id: dict[str, list[str]] = defaultdict(list)
    for d in devs:
        dev_leaf_to_id[d.split("/")[-1]].append(d)
    os_root_to_ids: dict[str, list[str]] = defaultdict(list)
    for o in os_layers:
        os_root_to_ids[o.split("/")[1]].append(o)

    for path in sorted(cmake_files):
        if not (path.startswith("tests/") and path.endswith("tests.cmake")):
            continue
        suite_rel = path[len("tests/") : -len("/tests.cmake")]
        suite_id = f"tests/{suite_rel}"
        txt = cmake_files[path]
        tests_found: list[str] = []
        for line in txt.splitlines():
            code = line.split("#", 1)[0]
            tm = RE_TEST_DECL.match(code)
            if tm:
                tests_found.append(tm.group(1))
        test_suites[suite_id] = len(tests_found)

        targets: set[str] = set()
        sparts = suite_rel.split("/")
        if sparts[0] == "sys" and len(sparts) >= 2:
            cand2 = "/".join(sparts[1:3]) if len(sparts) >= 3 else ""
            cand1 = sparts[1]
            if cand2 in machines:
                targets.add(f"machine:{cand2}")
            elif cand1 in machines:
                targets.add(f"machine:{cand1}")
        elif sparts[0] == "isa" and len(sparts) >= 2 and sparts[1] in isas:
            targets.add(f"isa:{sparts[1]}")
        elif sparts[0] == "hostisa" and len(sparts) >= 2 and f"hostisa/{sparts[1]}" in isas:
            targets.add(f"isa:hostisa/{sparts[1]}")
        elif sparts[0] == "dev" and len(sparts) >= 2:
            cand = "/".join(sparts)
            if cand in devs:
                targets.add(f"dev:{cand}")
            else:
                for d in devs:
                    if d.startswith(cand + "/") or cand.startswith(d + "/"):
                        targets.add(f"dev:{d}")
        elif sparts[0] == "os" and len(sparts) >= 2:
            cand = "/".join(sparts)
            for o in os_layers:
                if o == cand or o.startswith(cand + "/") or cand.startswith(o + "/"):
                    targets.add(f"os:{o}")
        elif sparts[0] == "present":
            for g in pres_backends:
                targets.add(f"present:{g}")

        for sm in re.finditer(r'src/(sys|isa|dev|os|lib|present|hostisa)/([a-zA-Z0-9_/-]+)', txt):
            area, rest = sm.group(1), sm.group(2)
            if area == "sys":
                for m in mach_prefixes:
                    if rest == m or rest.startswith(m + "/"):
                        targets.add(f"machine:{m}")
                        break
            elif area == "isa":
                i0 = rest.split("/")[0]
                if i0 in isas:
                    targets.add(f"isa:{i0}")
            elif area == "hostisa":
                h0 = f"hostisa/{rest.split('/')[0]}"
                if h0 in isas:
                    targets.add(f"isa:{h0}")
            elif area == "dev":
                full = f"dev/{rest}"
                for d in devs:
                    if full == d or full.startswith(d + "/"):
                        targets.add(f"dev:{d}")
            elif area == "os":
                full = f"os/{rest}"
                for o in os_layers:
                    if full == o or full.startswith(o + "/"):
                        targets.add(f"os:{o}")
            elif area == "present":
                for g, b in pres_backends.items():
                    if any(rest in f for f in b["files"]):
                        targets.add(f"present:{g}")

        for mm in re.finditer(r'XSPE_MACHINE\s+STREQUAL\s+"([^"]+)"', txt):
            if mm.group(1) in machines:
                targets.add(f"machine:{mm.group(1)}")
        for vm in re.finditer(r'\$\{XSPE_([A-Z0-9_]+)\}', txt):
            v = vm.group(1).lower()
            if v in machines:
                targets.add(f"machine:{v}")
            if v in isas:
                targets.add(f"isa:{v}")
            if v in os_root_to_ids:
                for oid in os_root_to_ids[v]:
                    targets.add(f"os:{oid}")
            if v in dev_leaf_to_id:
                for did in dev_leaf_to_id[v]:
                    targets.add(f"dev:{did}")
            if v.startswith("present_"):
                gkey = v[8:]
                alias = {"am": "amdgpu", "a8": "adreno", "i9": "i915", "vd": "voodoo", "pc": "pica"}
                g = alias.get(gkey, gkey)
                if g in pres_backends:
                    targets.add(f"present:{g}")

        for tname in tests_found:
            tl = tname.lower()
            for m, slug in mach_slugs.items():
                if len(slug) >= 2 and (
                    tl == slug or tl.startswith(slug + "_") or f"_{slug}_" in tl or tl.endswith("_" + slug)
                ):
                    targets.add(f"machine:{m}")

        for tgt in targets:
            if tests_found:
                module_tests[tgt].extend(tests_found)
            else:
                module_tests[tgt].append(suite_rel)

    # 7. Presenter Parity checks & matrix
    all_called_present_syms: dict[str, list[str]] = defaultdict(list)
    for path, calls in sorted(present_calls_by_file.items()):
        if path.startswith(("src/sys/", "src/run/", "src/os/")):
            for sym, ln in calls:
                if len(all_called_present_syms[sym]) < 6:
                    all_called_present_syms[sym].append(f"{path}:{ln}")

    for mach, m in sorted(machines.items()):
        has_pixels = bool(m["pixels"])
        for gpu in m["gpus"]:
            if gpu not in pres_backends:
                continue
            b = pres_backends[gpu]
            active_files = active_machine_files_for_gpu(
                cmake_files, src_lisp_set, mach, m["main_files"], gpu, b["caps"]
            )
            avail = b["exports"] | (pixel_exports if has_pixels else set())
            missing: dict[str, tuple[str, int]] = {}
            for f in sorted(active_files):
                for sym, ln in present_calls_by_file.get(f, []):
                    if sym not in avail and sym not in missing:
                        missing[sym] = (f, ln)
            if missing:
                first_sym = sorted(missing)[0]
                fpath, fline = missing[first_sym]
                sample = ", ".join(sorted(missing)[:6])
                extra = f" (+{len(missing) - 6} more)" if len(missing) > 6 else ""
                findings.append(
                    make_finding(
                        fid=f"A-present-call-{mach}-{gpu}-{first_sym}",
                        certainty="certain",
                        area="Presenter parity",
                        code="PRESENT_CALL_MISSING",
                        target_id=f"present:{gpu}",
                        target_label=f"{mach} -> present:{gpu}",
                        kit=mach,
                        file_path=fpath,
                        line=fline,
                        message=(
                            f"Calls {len(missing)} present:* symbol(s) missing from {b['pkg_file']} "
                            f"(XSPE_GPU={gpu}): {sample}{extra}"
                        ),
                    )
                )

    run_syms: dict[str, tuple[str, int]] = {}
    for path, calls in sorted(present_calls_by_file.items()):
        if path.startswith("src/run/"):
            for sym, ln in calls:
                if sym not in run_syms:
                    run_syms[sym] = (path, ln)
    for gpu, b in sorted(pres_backends.items()):
        avail = b["exports"] | pixel_exports
        miss_run = sorted(s for s in run_syms if s not in avail)
        if miss_run:
            fpath, fline = run_syms[miss_run[0]]
            sample = ", ".join(miss_run[:8])
            extra = f" (+{len(miss_run) - 8} more)" if len(miss_run) > 8 else ""
            findings.append(
                make_finding(
                    fid=f"A-present-run-{gpu}",
                    certainty="certain",
                    area="Presenter parity",
                    code="PRESENT_RUN_MISSING",
                    target_id=f"present:{gpu}",
                    target_label=f"present:{gpu}",
                    kit=None,
                    file_path=fpath,
                    line=fline,
                    message=(
                        f"Shared src/run/ calls {len(miss_run)} present:* symbol(s) missing from "
                        f"{b['pkg_file']}: {sample}{extra}"
                    ),
                )
            )

    if "sw" in pres_backends:
        sw_present_syms = {s for s in pres_backends["sw"]["exports"] if s.startswith("present-")}
        for g, b in sorted(pres_backends.items()):
            if g == "sw" or not b["caps"]["SWRASTER"]:
                continue
            miss_sw = sorted(sw_present_syms - b["exports"])
            if not miss_sw:
                continue
            non_raster = [s for s in miss_sw if not s.startswith("present-raster-")]
            if non_raster:
                sample = ", ".join(non_raster[:8])
                extra = f" (+{len(non_raster) - 8} more)" if len(non_raster) > 8 else ""
                findings.append(
                    make_finding(
                        fid=f"A-present-sw-{g}",
                        certainty="certain",
                        area="Presenter parity",
                        code="PRESENT_SW_PARITY",
                        target_id=f"present:{g}",
                        target_label=f"present:{g}",
                        kit=None,
                        file_path=b["pkg_file"],
                        line=1,
                        message=(
                            f"SW-raster backend {g} lacks {len(non_raster)} present-* export(s) from "
                            f"swpkg.lisp: {sample}{extra}"
                        ),
                    )
                )
            raster_only = [s for s in miss_sw if s.startswith("present-raster-")]
            if raster_only and b["caps"]["RASTER"]:
                sample = ", ".join(raster_only[:8])
                extra = f" (+{len(raster_only) - 8} more)" if len(raster_only) > 8 else ""
                findings.append(
                    make_finding(
                        fid=f"A-present-sw-raster-{g}",
                        certainty="certain",
                        area="Presenter parity",
                        code="PRESENT_SW_PARITY",
                        target_id=f"present:{g}",
                        target_label=f"present:{g}",
                        kit=None,
                        file_path=b["pkg_file"],
                        line=1,
                        message=(
                            f"SW-raster backend {g} (XSPE_GPU_HAS_RASTER=ON) lacks {len(raster_only)} "
                            f"present-raster-* export(s): {sample}{extra}"
                        ),
                    )
                )
            elif raster_only:
                sample = ", ".join(raster_only[:6])
                extra = f" (+{len(raster_only) - 6} more)" if len(raster_only) > 6 else ""
                findings.append(
                    make_finding(
                        fid=f"A-present-noraster-{g}",
                        certainty="to_be_checked",
                        area="Presenter parity",
                        code="PRESENT_NORASTER_FALLBACK",
                        target_id=f"present:{g}",
                        target_label=f"present:{g}",
                        kit=None,
                        file_path=b["pkg_file"],
                        line=1,
                        message=(
                            f"Backend {g} uses noraster.lisp (XSPE_GPU_HAS_RASTER=OFF) and omits "
                            f"{len(raster_only)} compute-rasterizer export(s): {sample}{extra}"
                        ),
                    )
                )

    if "vk" in pres_backends and "dx12" in pres_backends:
        common_3d = {
            s
            for s in (pres_backends["vk"]["exports"] & pres_backends["dx12"]["exports"])
            if s.startswith("present-")
        }
        for g in ("mtl", "voodoo", "pica"):
            if g not in pres_backends:
                continue
            b = pres_backends[g]
            miss_3d = sorted(common_3d - b["exports"])
            if miss_3d:
                sample = ", ".join(miss_3d[:8])
                extra = f" (+{len(miss_3d) - 8} more)" if len(miss_3d) > 8 else ""
                findings.append(
                    make_finding(
                        fid=f"A-present-3d-{g}",
                        certainty="to_be_checked",
                        area="Presenter parity",
                        code="PRESENT_3D_PARITY",
                        target_id=f"present:{g}",
                        target_label=f"present:{g}",
                        kit=None,
                        file_path=b["pkg_file"],
                        line=1,
                        message=(
                            f"Backend {g} implements {len(common_3d) - len(miss_3d)}/{len(common_3d)} "
                            f"common vk+dx12 present-* APIs (missing: {sample}{extra})"
                        ),
                    )
                )

    # 8. defhost without C resolute impl / defhost-body, and unused defhost-body
    for cn, locs in sorted(defhost_decls.items()):
        alt = cn[5:] if cn.startswith("host_") else "host_" + cn
        has_c = (cn in resolute_impls) or (alt in resolute_impls)
        has_body = (cn in defhost_bodies) or (alt in defhost_bodies)
        if not has_c and not has_body:
            first = locs[0]
            if "/sample/" in first["file"]:
                continue
            lb = first.get("lisp_body", "none")
            kit = first["owner"][8:] if first["owner"].startswith("machine:") else None
            if lb == "ref-body":
                code = "DEFHOST_MISSING_C_IMPL"
                msg = (
                    f"defhost {first['sym']} has a Lisp reference body at "
                    f"{first['file']}:{first['line']}, but no CTIL_N({cn}) in "
                    f"tools/ctil/resolute/ and no defhost-body."
                )
            else:
                code = "DEFHOST_UNIMPLEMENTED"
                msg = (
                    f"defhost {first['sym']} at {first['file']}:{first['line']} has no "
                    f"non-trivial Lisp body, no CTIL_N({cn}) in tools/ctil/resolute/, and no defhost-body."
                )
            findings.append(
                make_finding(
                    fid=f"A-defhost-{cn}-{first['line']}",
                    certainty="certain",
                    area="defhost gap",
                    code=code,
                    target_id=first["owner"],
                    target_label=f"{first['sym']} ({first['file']}:{first['line']})",
                    kit=kit,
                    file_path=first["file"],
                    line=first["line"],
                    message=msg,
                )
            )

    for cn, locs in sorted(defhost_bodies.items()):
        alt = cn[5:] if cn.startswith("host_") else "host_" + cn
        if cn not in defhost_decls and alt not in defhost_decls:
            first = locs[0]
            kit = first["owner"][8:] if first["owner"].startswith("machine:") else None
            findings.append(
                make_finding(
                    fid=f"A-defhost-unused-{cn}-{first['line']}",
                    certainty="certain",
                    area="defhost gap",
                    code="UNUSED_DEFHOST_BODY",
                    target_id=first["owner"],
                    target_label=f"{first['sym']} ({first['file']}:{first['line']})",
                    kit=kit,
                    file_path=first["file"],
                    line=first["line"],
                    message=(
                        f"defhost-body {first['sym']} at {first['file']}:{first['line']} has no "
                        f"matching (defhost ...) declaration."
                    ),
                )
            )

    # 9. Heuristic orphan & untested module checks (always "to_be_checked")
    wired_devs_any = {d for m in machines.values() for d in m["devs"]}
    wired_os_any = {o for m in machines.values() for o in m["os"]}
    wired_isas_any = {g for m in machines.values() for g in m["guests"]}
    sf_text = cmake_files.get("src/files.cmake", "")
    for isa, info in isas.items():
        if info["is_host"] or f"/{isa}" in sf_text or f" {isa}" in sf_text:
            wired_isas_any.add(isa)

    cmake_list = sorted(cmake_files.items())

    for did, d in sorted(devs.items()):
        if "/sample" in did or did.endswith("/sample") or did in wired_devs_any:
            continue
        other_refs = any((did in v) for k, v in cmake_list if not k.startswith(f"src/{did}/"))
        has_tests = bool(module_tests.get(f"dev:{did}"))
        if not other_refs and not has_tests:
            findings.append(
                make_finding(
                    fid=f"A-orphan-dev-{did.replace('/', '_')}",
                    certainty="to_be_checked",
                    area="Orphan module",
                    code="ORPHAN_DEVICE",
                    target_id=f"dev:{did}",
                    target_label=did,
                    kit=None,
                    file_path=d["file"],
                    line=1,
                    message=(
                        f"No static reference found in any machine.cmake, other files.cmake, or "
                        f"tests.cmake ({len(d['files'])} Lisp files). Static scan; verify before deleting."
                    ),
                )
            )
        elif not other_refs:
            findings.append(
                make_finding(
                    fid=f"A-unwired-dev-{did.replace('/', '_')}",
                    certainty="to_be_checked",
                    area="Orphan module",
                    code="UNWIRED_DEVICE_TESTS_ONLY",
                    target_id=f"dev:{did}",
                    target_label=did,
                    kit=None,
                    file_path=d["file"],
                    line=1,
                    message="Exercised by tests, but no static reference in any machine.cmake (static scan).",
                )
            )

    for oid, o in sorted(os_layers.items()):
        if "/sample" in oid or oid.endswith("/sample") or oid in wired_os_any:
            continue
        root_os = "/".join(oid.split("/")[:2])
        other_refs = any((oid in v or root_os in v) for k, v in cmake_list if not k.startswith(f"src/{oid}/"))
        if not other_refs:
            findings.append(
                make_finding(
                    fid=f"A-orphan-os-{oid.replace('/', '_')}",
                    certainty="to_be_checked",
                    area="Orphan module",
                    code="ORPHAN_OS",
                    target_id=f"os:{oid}",
                    target_label=oid,
                    kit=None,
                    file_path=o["file"],
                    line=1,
                    message=(
                        f"No static reference found in any machine.cmake, other files.cmake, or "
                        f"tests.cmake ({len(o['files'])} Lisp files). Static scan; verify before deleting."
                    ),
                )
            )

    for iid, isa in sorted(isas.items()):
        if iid == "sample" or "/sample" in iid or iid in wired_isas_any:
            continue
        if not module_tests.get(f"isa:{iid}"):
            findings.append(
                make_finding(
                    fid=f"A-orphan-isa-{iid.replace('/', '_')}",
                    certainty="to_be_checked",
                    area="Orphan module",
                    code="ORPHAN_ISA",
                    target_id=f"isa:{iid}",
                    target_label=iid,
                    kit=None,
                    file_path=isa["file"],
                    line=1,
                    message=(
                        f"src/isa/{iid} has no static machine or CTest reference. "
                        f"Static scan; verify before deleting."
                    ),
                )
            )

    for mach, m in sorted(machines.items()):
        if not module_tests.get(f"machine:{mach}"):
            findings.append(
                make_finding(
                    fid=f"A-untested-machine-{mach.replace('/', '_')}",
                    certainty="to_be_checked",
                    area="Untested module",
                    code="UNTESTED_MACHINE",
                    target_id=f"machine:{mach}",
                    target_label=mach,
                    kit=mach,
                    file_path=m["file"],
                    line=1,
                    message=(
                        f"No tests/**/tests.cmake matched {mach} by path or name "
                        f"(may be covered by shared or multi-machine tests)."
                    ),
                )
            )

    for did in sorted(wired_devs_any):
        if "/sample" in did or module_tests.get(f"dev:{did}"):
            continue
        d = devs[did]
        findings.append(
            make_finding(
                fid=f"A-untested-dev-{did.replace('/', '_')}",
                certainty="to_be_checked",
                area="Untested module",
                code="UNTESTED_DEVICE",
                target_id=f"dev:{did}",
                target_label=did,
                kit=None,
                file_path=d["file"],
                line=1,
                message=f"Wired into machines, but no tests/**/tests.cmake matched {did} by path or name.",
            )
        )

    for oid in sorted(wired_os_any):
        if "/sample" in oid or module_tests.get(f"os:{oid}"):
            continue
        o = os_layers[oid]
        findings.append(
            make_finding(
                fid=f"A-untested-os-{oid.replace('/', '_')}",
                certainty="to_be_checked",
                area="Untested module",
                code="UNTESTED_OS",
                target_id=f"os:{oid}",
                target_label=oid,
                kit=None,
                file_path=o["file"],
                line=1,
                message=f"Wired into machines, but no tests/**/tests.cmake matched {oid} by path or name.",
            )
        )

    # Deterministic sort: certain before to_be_checked, then area, code, file, line, targetId, id
    findings.sort(
        key=lambda f: (
            0 if f["certainty"] == "certain" else 1,
            AREA_ORDER.get(f["area"], 99),
            f["code"],
            f["file"],
            f["line"],
            f["targetId"],
            f["id"],
        )
    )

    backend_list = sorted(pres_backends.keys())
    presenter_summary = [
        {
            "gpu": g,
            "pkg_file": pres_backends[g]["pkg_file"],
            "exports": len(pres_backends[g]["exports"]),
            "files": len(pres_backends[g]["files"]),
            "caps": sorted(k for k, v in pres_backends[g]["caps"].items() if v),
        }
        for g in backend_list
    ]
    presenter_parity = []
    for sym in sorted(all_called_present_syms.keys()):
        presence = {
            g: (sym in pres_backends[g]["exports"]) or (sym in pixel_exports)
            for g in backend_list
        }
        missing_count = sum(1 for ok in presence.values() if not ok)
        presenter_parity.append({
            "sym": sym,
            "sites": all_called_present_syms[sym],
            "presence": presence,
            "missing": missing_count,
        })
    presenter_parity.sort(key=lambda r: (-r["missing"], r["sym"]))

    certain_count = sum(1 for f in findings if f["certainty"] == "certain")
    check_count = len(findings) - certain_count
    by_area = dict(sorted(Counter(f["area"] for f in findings).items()))
    by_code = dict(sorted(Counter(f["code"] for f in findings).items()))

    return {
        "version": 1,
        "commit": commit,
        "summary": {
            "total": len(findings),
            "certain": certain_count,
            "to_be_checked": check_count,
            "by_area": by_area,
            "by_code": by_code,
            "totals": {
                "machines": len(machines),
                "isas": len(isas),
                "devs": len(devs),
                "os": len(os_layers),
                "presenters": len(pres_backends),
                "resolutes": len(resolute_dirs),
                "test_suites": len(test_suites),
                "ctests": sum(test_suites.values()),
                "defhosts": len(defhost_decls),
            },
        },
        "presenter_summary": presenter_summary,
        "presenter_parity": presenter_parity,
        "findings": findings,
    }


def format_summary(payload: dict) -> str:
    """Format a compact human-readable audit summary."""
    s = payload["summary"]
    t = s["totals"]
    lines = [
        f"pencil-audit commit={payload['commit']} total={s['total']} "
        f"certain={s['certain']} to_be_checked={s['to_be_checked']}",
        f"  repo: {t['machines']} machines, {t['isas']} isas, {t['devs']} devs, "
        f"{t['os']} os, {t['presenters']} presenters, {t['defhosts']} defhosts, "
        f"{t['ctests']} ctests",
    ]
    if s["by_area"]:
        lines.append("  areas: " + ", ".join(f"{k}={v}" for k, v in s["by_area"].items()))
    if s["by_code"]:
        lines.append("  codes: " + ", ".join(f"{k}={v}" for k, v in s["by_code"].items()))
    return "\n".join(lines)


def main(argv: list[str] | None = None) -> int:
    """CLI entry point for tools/pencil/audit.py."""
    default_root = Path(__file__).resolve().parents[2]
    parser = argparse.ArgumentParser(
        description="Generate Pencil architectural & presenter-parity audit JSON (data/audit.json)."
    )
    parser.add_argument("--root", type=Path, default=default_root, help="Path to xspe repository root.")
    parser.add_argument("--out", type=Path, default=None, help="Output JSON path (or '-' for stdout).")
    parser.add_argument("--summary", action="store_true", help="Print a summary of findings.")
    parser.add_argument("--check", action="store_true", help="Exit 1 if any 'certain' findings exist.")
    args = parser.parse_args(argv)

    payload = run_audit(args.root)
    serialized = json.dumps(payload, indent=2) + "\n"

    if args.out is not None:
        if str(args.out) == "-":
            sys.stdout.write(serialized)
        else:
            args.out.parent.mkdir(parents=True, exist_ok=True)
            args.out.write_text(serialized, encoding="utf-8")

    if args.summary or (args.out is None and not args.check):
        print(format_summary(payload))

    if args.check and payload["summary"]["certain"] > 0:
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
