#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""tools/ci/todo-sync.py on small synthetic trees (offline, using --issues-json):
verifies clean trees, closed-issue detection, unlinked open-issue detection,
tracked-title secondary-ref handling, local link/anchor checks, --report,
and --sync-links (--dry-run and in-place). Prints OK, or each case that differs."""

import json
import os
import subprocess
import sys
import tempfile
from pathlib import Path

sys.dont_write_bytecode = True  # the source tree stays as it is
TOOL = os.path.join(os.path.dirname(os.path.abspath(__file__)), 'todo-sync.py')


def write(root, rel, text):
    p = Path(root) / rel
    p.parent.mkdir(parents=True, exist_ok=True)
    p.write_text(text, encoding='utf-8')
    return p


def run_tool(root, *extra):
    cmd = [sys.executable, TOOL, '--root', str(root), *extra]
    return subprocess.run(cmd, capture_output=True, text=True)


def make_base(root):
    write(root, 'README.md', '# Demo\n\nSee [todo](docs/todo.md).\n')
    write(root, 'docs/other.md', '# Other\n\n## Details\n\nText.\n')
    write(
        root,
        'docs/todo.md',
        '# Open work\n\n- [ISA](todo/isa.md)\n- [Tools](todo/tools.md)\n',
    )
    write(
        root,
        'docs/todo/isa.md',
        '# ISAs\n\nSee [other](../other.md#details) and #10.\n\n'
        '```lisp\n;; #99 in code fence is ignored\n(defvar *x* #x99)\n```\n'
        'Inline `#99` is ignored too.\n\n'
        '## Open GitHub issues\n\n'
        '- [#10](https://github.com/scarletnx/xspe/issues/10) — open isa bug (after #99)\n',
    )
    write(
        root,
        'docs/todo/tools.md',
        '# Tools\n\n## Open GitHub issues\n\n'
        '- [#20](https://github.com/scarletnx/xspe/issues/20) — open tool issue\n',
    )
    issues = [
        {
            'number': 10,
            'title': 'open isa bug (after #99)',
            'state': 'OPEN',
            'labels': [],
            'url': 'https://github.com/scarletnx/xspe/issues/10',
        },
        {
            'number': 20,
            'title': 'open tool issue',
            'state': 'OPEN',
            'labels': [{'name': 'enhancement'}],
            'url': 'https://github.com/scarletnx/xspe/issues/20',
        },
        {
            'number': 99,
            'title': 'already closed issue',
            'state': 'CLOSED',
            'labels': [],
            'url': 'https://github.com/scarletnx/xspe/issues/99',
        },
    ]
    return write(root, 'issues.json', json.dumps(issues))


def main():
    bad = []

    def check(name, cond, detail=''):
        if not cond:
            bad.append(f'FAIL {name}: {detail}')

    # 1. Clean tree passes check + --check-links + --links-only
    with tempfile.TemporaryDirectory() as td:
        ij = make_base(td)
        r = run_tool(td, '--issues-json', str(ij), '--check-links')
        check('clean', r.returncode == 0 and r.stdout == '', f'rc={r.returncode} out={r.stdout!r} err={r.stderr!r}')

        r2 = run_tool(td, '--links-only')
        check('links_only_clean', r2.returncode == 0 and r2.stdout == '', f'rc={r2.returncode} out={r2.stdout!r}')

        # 2. --sync-links --dry-run rewrites bare #10 in isa.md (not code/inline/already-linked)
        r3 = run_tool(td, '--issues-json', str(ij), '--sync-links', '--dry-run')
        check(
            'sync_dry_run',
            r3.returncode == 0 and 'docs/todo/isa.md: would link 1 issue reference(s)' in r3.stdout,
            f'rc={r3.returncode} out={r3.stdout!r}',
        )
        check('sync_dry_unchanged', 'and #10.' in (Path(td) / 'docs/todo/isa.md').read_text(encoding='utf-8'))

        # 3. --sync-links in-place rewrites bare #10 once, second run is a no-op
        r4 = run_tool(td, '--issues-json', str(ij), '--sync-links')
        txt = (Path(td) / 'docs/todo/isa.md').read_text(encoding='utf-8')
        check(
            'sync_inplace',
            r4.returncode == 0
            and '[#10](https://github.com/scarletnx/xspe/issues/10).' in txt
            and '`#99`' in txt
            and '(after #99)' in txt,
            f'rc={r4.returncode} txt={txt!r}',
        )
        r5 = run_tool(td, '--issues-json', str(ij), '--sync-links')
        check('sync_idempotent', r5.returncode == 0 and 'no bare issue references' in r5.stdout, r5.stdout)

    # 4. Closed issue reference, unlinked open issue, and broken link all caught
    with tempfile.TemporaryDirectory() as td:
        ij = make_base(td)
        write(
            td,
            'docs/todo/tools.md',
            '# Tools\n\nStale ref to #99 and broken [missing](../nope.md) and [bad anchor](../other.md#missing).\n',
        )
        r = run_tool(td, '--issues-json', str(ij), '--check-links')
        check('drift_rc', r.returncode == 1, f'rc={r.returncode}')
        check('drift_closed', 'references CLOSED issue #99' in r.stdout, r.stdout)
        check('drift_unlinked', 'OPEN issue #20 is not linked' in r.stdout, r.stdout)
        check('drift_missing_file', 'nope.md is not there' in r.stdout, r.stdout)
        check('drift_bad_anchor', 'has no heading or name with anchor #missing' in r.stdout, r.stdout)

        # 5. --report exits 0 by default, 1 with --strict
        rep = run_tool(td, '--issues-json', str(ij), '--check-links', '--report')
        check(
            'report_ok',
            rep.returncode == 0
            and '# Todo / GitHub Issues Sync Report' in rep.stdout
            and '#99' in rep.stdout
            and '#20' in rep.stdout
            and 'nope.md' in rep.stdout,
            f'rc={rep.returncode} out={rep.stdout!r}',
        )
        rep_strict = run_tool(td, '--issues-json', str(ij), '--check-links', '--report', '--strict')
        check('report_strict', rep_strict.returncode == 1, f'rc={rep_strict.returncode}')

        # 6. --allow-unlinked passes when only unlinked open issues exist, still fails on closed refs or broken links
        write(td, 'docs/todo/tools.md', '# Tools\n\nNo issues linked here yet.\n')
        r_unlinked = run_tool(td, '--issues-json', str(ij), '--check-links', '--allow-unlinked', '--report', '--strict')
        check(
            'allow_unlinked_ok',
            r_unlinked.returncode == 0 and '#20' in r_unlinked.stdout,
            f'rc={r_unlinked.returncode} out={r_unlinked.stdout!r}',
        )
        write(td, 'docs/todo/tools.md', '# Tools\n\nStill mentions closed #99.\n')
        r_closed_fail = run_tool(td, '--issues-json', str(ij), '--check-links', '--allow-unlinked', '--report', '--strict')
        check('allow_unlinked_still_fails_closed', r_closed_fail.returncode == 1, f'rc={r_closed_fail.returncode}')

    if bad:
        for line in bad:
            print(line)
        return 1
    print('OK')
    return 0


if __name__ == '__main__':
    sys.exit(main())
