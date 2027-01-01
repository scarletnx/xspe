#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""tools/idiomize-lisp.py self-tests (test ci_idiomize_lisp):
  - if-progn->when, if-not-progn->unless, nested-if->cond, or-eq->case (int & sym);
  - opt-in --single-if for single-armed IFs;
  - CL CASE key safety: wrapping 't / 'nil / 'otherwise, rejecting float '=' and duplicate keys;
  - guardrails: 'quote, `quasiquote, #(...) vector, #|...|# nested block comments,
    #\\( / #\\) char literals, #+ reader conditionals, comment preservation;
  - CLI --check, --write, --areas, --no-sym-case, and dry-run on real repo files.
"""

from __future__ import annotations

import importlib.util
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

sys.dont_write_bytecode = True

HERE = Path(__file__).resolve().parent
ROOT = HERE.parent.parent
TOOL_PATH = ROOT / "tools" / "idiomize-lisp.py"

spec = importlib.util.spec_from_file_location("idiomize_lisp_mod", TOOL_PATH)
mod = importlib.util.module_from_spec(spec)
sys.modules["idiomize_lisp_mod"] = mod
spec.loader.exec_module(mod)

bad: list[str] = []


def check(name: str, inp: str, exp: str, exp_stats: dict[str, int], **kwargs) -> None:
    out, st, _ = mod.rewrite_source(inp, **kwargs)
    if out != exp:
        bad.append(f"{name}: output mismatch\n--- GOT ---\n{out}\n--- EXP ---\n{exp}")
        return
    for k, v in exp_stats.items():
        if st[k] != v:
            bad.append(f"{name}: stat {k} got {st[k]}, expected {v} (all={dict(st)})")


# 1. Core rewrite rules
check(
    "if-progn->when",
    "(if (> x 0)\n  (progn\n    (foo x)\n    (bar x)))",
    "(when (> x 0)\n  (foo x)\n  (bar x))",
    {"if-progn->when": 1},
)
check(
    "if-progn-nil->when",
    "(if ok (progn (a) (b)) nil)",
    "(when ok (a) (b))",
    {"if-progn->when": 1},
)
check(
    "if-not-progn->unless",
    "(if (not ready)\n  (progn\n    (init)\n    (go)))",
    "(unless ready\n  (init)\n  (go))",
    {"if-not-progn->unless": 1},
)
check(
    "if-nil-progn->unless",
    "(if done nil (progn (step) (bump)))",
    "(unless done (step) (bump))",
    {"if-not-progn->unless": 1},
)
check(
    "nested-if->cond",
    "(if (< x 0)\n  (progn (neg) -1)\n  (if (> x 0)\n    1\n    0))",
    "(cond\n  ((< x 0)\n    (neg)\n    -1)\n  ((> x 0) 1)\n  (t 0))",
    {"nested-if->cond": 1},
)
check(
    "or-eq->case:sym-multi",
    "(if (or (eq k 'a) (eq k 'nil) (eq k 't))\n  (progn (hit) 1)\n  0)",
    "(case k\n  ((a nil t)\n    (hit)\n    1)\n  (t 0))",
    {"or-eq->case:sym": 1},
)
check(
    "cond-eq->case-special-keys",
    "(cond ((eq k 't) 1) ((eq k 'otherwise) 2) ((eq k 'nil) 3) (t 4))",
    "(case k\n  ((t) 1)\n  ((otherwise) 2)\n  ((nil) 3)\n  (t 4))",
    {"or-eq->case:sym": 1},
)
check(
    "nested-if->case:int",
    "(if (= op 0) :add (if (= op 1) :sub (if (or (= op 2) (= op 3)) :mul :bad)))",
    "(case op\n  (0 :add)\n  (1 :sub)\n  ((2 3) :mul)\n  (t :bad))",
    {"or-eq->case:int": 1},
)
check(
    "no-sym-case-flag",
    "(cond ((eq k :a) 1) ((eq k :b) 2) (t 3))",
    "(cond ((eq k :a) 1) ((eq k :b) 2) (t 3))",
    {"or-eq->case:sym": 0},
    allow_sym_case=False,
)

# 2. Opt-in --single-if
check(
    "single-if-off-by-default",
    "(if ok (do-it) nil)\n(if ok nil (do-else))",
    "(if ok (do-it) nil)\n(if ok nil (do-else))",
    {"single-if->when": 0, "single-if->unless": 0},
    single_if=False,
)
check(
    "single-if-enabled",
    "(if ok (do-it) nil)\n(if ok nil (do-else))\n(if (not flag) (warn))",
    "(when ok (do-it))\n(unless ok (do-else))\n(unless flag (warn))",
    {"single-if->when": 1, "single-if->unless": 2},
    single_if=True,
)

# 3. Guardrails: quote, quasiquote, #| nested |#, #\( char, #+ conditional, comments, float '=', dup keys
check(
    "guardrails-syntax",
    "'(if a (progn (b) (c)))\n"
    "`(if ,a (progn (b) (c)))\n"
    "#| outer #| inner |# (if a (progn (b) (c))) |#\n"
    "(if (char= c #\\() (progn (push-open) (incf d)))\n"
    "#+sbcl (if flag (progn (x) (y)))",
    "'(if a (progn (b) (c)))\n"
    "`(if ,a (progn (b) (c)))\n"
    "#| outer #| inner |# (if a (progn (b) (c))) |#\n"
    "(when (char= c #\\() (push-open) (incf d))\n"
    "#+sbcl (when flag (x) (y))",
    {"if-progn->when": 2, "skipped_quote": 1, "skipped_quasiquote": 1},
)
check(
    "comment-in-gap-preserved",
    "(if ok\n  ;; important note on branch\n  (progn (a) (b)))",
    "(if ok\n  ;; important note on branch\n  (progn (a) (b)))",
    {"skipped_comment": 1},
)
check(
    "float-eq-not-case",
    "(if (= x 0.0) 1 (if (= x 1.0) 2 3))",
    "(cond\n  ((= x 0.0) 1)\n  ((= x 1.0) 2)\n  (t 3))",
    {"nested-if->cond": 1, "or-eq->case:int": 0},
)
check(
    "dup-case-key-not-case",
    "(cond ((= x 1) :a) ((= x 1) :b) (t :c))",
    "(cond ((= x 1) :a) ((= x 1) :b) (t :c))",
    {"or-eq->case:int": 0},
)

# 3b. Form-aware recursion: never mutate CASE keys, COND clauses, LET/FLET bindings, LAMBDA arglists, DECLARE, or COND 'otherwise'
check(
    "case-key-named-if-or-cond-untouched",
    "(case (car x)\n  (if (step1) (progn (foo) (bar)))\n  (cond ((= y 1) 10) ((= y 2) 20) (t 30))\n  (k (if ok (progn (a) (b))))\n  (t 0))",
    "(case (car x)\n  (if (step1) (progn (foo) (bar)))\n  (cond ((= y 1) 10) ((= y 2) 20) (t 30))\n  (k (when ok (a) (b)))\n  (t 0))",
    {"if-progn->when": 1, "or-eq->case:int": 0},
)
check(
    "cond-otherwise-is-variable-not-default",
    "(cond ((= x 1) :a) ((= x 2) :b) (otherwise :c))",
    "(cond ((= x 1) :a) ((= x 2) :b) (otherwise :c))",
    {"or-eq->case:int": 0},
)
check(
    "cond-clause-not-treated-as-call",
    "(cond\n  ((if ok (progn (a) (b))) (if flag (progn (c) (d))))\n  (if (progn (e) (f))))",
    "(cond\n  ((when ok (a) (b)) (when flag (c) (d)))\n  (if (progn (e) (f))))",
    {"if-progn->when": 2},
)
check(
    "let-flet-lambda-declare-form-aware",
    "(defun demo (if cond)\n  (declare (ignore cond))\n  (let ((if (if ok (progn (a) (b)))))\n    (flet ((if (x) (if x (progn (c) (d)))))\n      (if if (progn (e) (f))))))",
    "(defun demo (if cond)\n  (declare (ignore cond))\n  (let ((if (when ok (a) (b))))\n    (flet ((if (x) (when x (c) (d))))\n      (when if (e) (f)))))",
    {"if-progn->when": 3},
)

# 4. CLI tests: --check, --write, --areas, gen/ skipping
td = Path(tempfile.mkdtemp(prefix="test-idiomize-"))
try:
    (td / "src" / "a").mkdir(parents=True)
    (td / "src" / "gen").mkdir(parents=True)
    f_a = td / "src" / "a" / "foo.lisp"
    f_gen = td / "src" / "gen" / "auto.lisp"
    f_a.write_text("(if ok (progn (x) (y)))\n", encoding="utf-8")
    f_gen.write_text("(if ok (progn (x) (y)))\n", encoding="utf-8")

    rc_check = mod.main(["--check", str(td)])
    if rc_check != 1:
        bad.append(f"cli --check expected exit 1 on dirty tree, got {rc_check}")

    rc_area_miss = mod.main(["--check", "--areas", "src/other", str(td)])
    if rc_area_miss != 0:
        bad.append(f"cli --areas non-matching expected exit 0, got {rc_area_miss}")

    rc_write = mod.main(["--write", "--areas", "src/a", str(td)])
    if rc_write != 0:
        bad.append(f"cli --write expected exit 0, got {rc_write}")
    if f_a.read_text(encoding="utf-8") != "(when ok (x) (y))\n":
        bad.append(f"cli --write wrong content: {f_a.read_text(encoding='utf-8')!r}")
    if f_gen.read_text(encoding="utf-8") != "(if ok (progn (x) (y)))\n":
        bad.append("cli --write must NOT touch gen/ directory")

    rc_clean = mod.main(["--check", str(td)])
    if rc_clean != 0:
        bad.append(f"cli --check expected exit 0 after write, got {rc_clean}")
finally:
    shutil.rmtree(td, ignore_errors=True)

# 5. Real repo dry-run sanity on src/core/bits.lisp (must parse cleanly with 0 errors)
r = subprocess.run([sys.executable, str(TOOL_PATH), "--dry-run", "--stats", str(ROOT / "src" / "core" / "bits.lisp")],
                   capture_output=True, text=True)
if r.returncode != 0:
    bad.append(f"real-file dry-run failed ({r.returncode}): {r.stdout}\n{r.stderr}")

if bad:
    for b in bad:
        print(f"FAIL: {b}", file=sys.stderr)
    sys.exit(1)
print("ci_idiomize_lisp: PASS")
