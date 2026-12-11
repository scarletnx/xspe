#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""todo-sync.py: cross-check docs/todo.md and docs/todo/*.md against GitHub issues and local links.

    tools/ci/todo-sync.py [--root DIR] [--repo OWNER/NAME]
                          [--issues-json FILE | --links-only]
                          [--check-links] [--report] [--sync-links [--dry-run]]
                          [--strict]

Checks:
- closed: todo items in docs/todo.md or docs/todo/*.md referencing a CLOSED GitHub issue
- unlinked: OPEN GitHub issues not referenced from docs/todo.md or docs/todo/*.md
- links (--check-links or --links-only): broken relative links and anchors across docs/ and README.md

With --sync-links, bare #NNN references to known issues in docs/todo.md and docs/todo/*.md (outside
fenced code, inline code, and existing Markdown links) are formatted as
[#NNN](https://github.com/<repo>/issues/NNN) without removing or rewriting surrounding prose.

Exit 0 when clean (or with --report unless --strict is given); 1 when drift or broken links are found;
2 on refused arguments or failed gh invocation.
"""

import argparse
import bisect
import json
import re
import subprocess
import sys
from pathlib import Path
from urllib.parse import unquote

sys.dont_write_bytecode = True  # the source tree stays as it is

ROOT = Path(__file__).resolve().parents[2]
DEFAULT_REPO = 'scarletnx/xspe'
DEFAULT_LIMIT = 1000

FENCE = re.compile(r'^\s*(```|~~~)')
HEADING = re.compile(r'^(#{1,6})\s+(.*?)\s*#*\s*$')
CODE_SPAN = re.compile(r'(`+)(.+?)\1')
REFERENCE = re.compile(
    r'^ {0,3}\[[^\]]+\]:[ \t]*(<[^>]*>|\S+)[ \t]*(?:"[^"]*"|\'[^\']*\'|\([^)]*\))?[ \t]*$',
    re.M,
)
HTML_LINK = re.compile(r'\b(?:src|href)\s*=\s*"([^"]*)"')
HTML_ANCHOR = re.compile(r'<a\s[^>]*\bname\s*=\s*"([^"]+)"|\bid\s*=\s*"([^"]+)"')
SCHEME = re.compile(r'^[A-Za-z][A-Za-z0-9+.-]*:')
LINE_ANCHOR = re.compile(r'^L(\d+)(?:-L(\d+))?$')

# Issue reference in prose: #NNN not preceded by an identifier, path, anchor or entity char.
# Skips Lisp hex literals (#x123), anchors (file.md#123), and HTML entities (&#123;).
ISSUE_REF = re.compile(r'(?<![A-Za-z0-9_/#&-])#([1-9][0-9]*)\b')
# A canonical tracked-issue bullet line: "- [#NNN](url) — <copied GitHub issue title>"
# Only the leading #NNN is the item's own issue; secondary #NNN inside the copied title are ignored.
TRACKED_LINE = re.compile(r'^\s*[-*]\s+(?:\[#([1-9][0-9]*)\]\([^)]*\)|#([1-9][0-9]*))\s+[—–-]\s+')
# An existing Markdown link around #NNN, used by --sync-links to avoid double-linking.
LINKED_ISSUE = re.compile(r'\[#([1-9][0-9]*)\]\([^)]*\)')


def prose_lines(text):
    """Lines of text with fenced code blocks and inline code spans blanked."""
    out, fenced = [], False
    for line in text.split('\n'):
        if FENCE.match(line):
            fenced = not fenced
            out.append('')
            continue
        out.append('' if fenced else CODE_SPAN.sub(lambda m: ' ' * len(m.group(0)), line))
    return out


def headings(text):
    """(line index, level, heading text) for each heading outside fenced code."""
    out, fenced = [], False
    for i, line in enumerate(text.split('\n')):
        if FENCE.match(line):
            fenced = not fenced
            continue
        m = None if fenced else HEADING.match(line)
        if m:
            out.append((i, len(m.group(1)), m.group(2)))
    return out


def slug(text, seen):
    """GitHub heading anchor slug."""
    text = re.sub(r'!?\[([^\]]*)\]\([^)]*\)', r'\1', text)
    text = re.sub(r'<[^>]+>', '', text)
    text = re.sub(r'[`*]', '', text)
    text = re.sub(r'(?<![A-Za-z0-9])_+|_+(?![A-Za-z0-9])', '', text)
    base = re.sub(r'[^\w\- ]', '', text.lower()).replace(' ', '-')
    n = seen.get(base, 0)
    seen[base] = n + 1
    return base if n == 0 else f'{base}-{n}'


def anchors(text):
    """Every heading and HTML anchor in a Markdown document."""
    seen, out = {}, set()
    for _, _, name in headings(text):
        out.add(slug(name, seen))
    for line in prose_lines(text):
        for m in HTML_ANCHOR.finditer(line):
            out.add(m.group(1) or m.group(2))
    return out


def md_links(text):
    """(1-based line number, target) for every Markdown and HTML link outside code."""
    lines = prose_lines(text)
    prose = '\n'.join(lines)
    starts = [0]
    for line in lines[:-1]:
        starts.append(starts[-1] + len(line) + 1)

    def number(offset):
        return bisect.bisect_right(starts, offset)

    out = []
    for m in re.finditer(r'\]\(', prose):
        i, depth = m.end(), 1
        while i < len(prose) and depth:
            depth += {'(': 1, ')': -1}.get(prose[i], 0)
            i += 1
        inner = prose[m.end() : i - 1].strip()
        if inner.startswith('<'):
            target = inner[1 : inner.find('>')] if '>' in inner else inner[1:]
        else:
            target = inner.split()[0] if inner.split() else ''
        out.append((number(m.start()), target))
    for m in REFERENCE.finditer(prose):
        out.append((number(m.start()), m.group(1).strip('<>')))
    for m in HTML_LINK.finditer(prose):
        out.append((number(m.start()), m.group(1)))
    return sorted(out)


def check_docs_links(root):
    """Check relative links and anchors in README.md and all docs/**/*.md."""
    docs = []
    readme = root / 'README.md'
    if readme.is_file():
        docs.append(readme)
    docs_dir = root / 'docs'
    if docs_dir.is_dir():
        docs += sorted((p for p in docs_dir.rglob('*.md') if p.is_file()), key=lambda p: p.parts)

    texts = {}

    def text_of(path):
        if path not in texts:
            texts[path] = path.read_text(encoding='utf-8', errors='replace')
        return texts[path]

    failures = []
    root_res = root.resolve()
    for doc in docs:
        rel = doc.relative_to(root).as_posix()
        for line, target in md_links(text_of(doc)):
            if not target or SCHEME.match(target) or target.startswith('//'):
                continue
            path, _, anchor = target.partition('#')
            path = unquote(path.split('?')[0])
            if path:
                dest = (root / path.lstrip('/')) if path.startswith('/') else (doc.parent / path)
                try:
                    dest.resolve().relative_to(root_res)
                except ValueError:
                    failures.append(f'{rel}:{line}: {target}: outside the checkout')
                    continue
                if not dest.exists():
                    failures.append(f'{rel}:{line}: {target}: {path} is not there')
                    continue
            else:
                dest = doc
            if not anchor:
                continue
            if dest.is_dir():
                failures.append(f'{rel}:{line}: {target}: #{anchor} on a folder, which has no anchors')
            elif dest.suffix.lower() == '.md':
                if anchor not in anchors(text_of(dest)):
                    where = 'this document' if dest == doc else dest.resolve().relative_to(root_res).as_posix()
                    failures.append(f'{rel}:{line}: {target}: {where} has no heading or name with anchor #{anchor}')
            else:
                m = LINE_ANCHOR.match(anchor)
                if not m:
                    failures.append(f'{rel}:{line}: {target}: #{anchor} on a non-Markdown file takes #L<n> alone')
                    continue
                count = len(text_of(dest).splitlines())
                last = int(m.group(2) or m.group(1))
                if last > count:
                    failures.append(f'{rel}:{line}: {target}: line {last} is past end of {path} ({count} lines)')
    return failures


def todo_files(root):
    """docs/todo.md and sorted docs/todo/*.md that exist in root."""
    out = []
    index = root / 'docs' / 'todo.md'
    if index.is_file():
        out.append(index)
    todo_dir = root / 'docs' / 'todo'
    if todo_dir.is_dir():
        out += sorted((p for p in todo_dir.glob('*.md') if p.is_file()), key=lambda p: p.name)
    return out


def parse_todo_refs(root):
    """Return list of (rel_path, line_no, issue_num, snippet) across docs/todo.md and docs/todo/*.md."""
    refs = []
    for doc in todo_files(root):
        rel = doc.relative_to(root).as_posix()
        raw_lines = doc.read_text(encoding='utf-8').split('\n')
        clean_lines = prose_lines('\n'.join(raw_lines))
        for idx, (raw, clean) in enumerate(zip(raw_lines, clean_lines), 1):
            if not clean.strip():
                continue
            tm = TRACKED_LINE.match(clean)
            if tm:
                num = int(tm.group(1) or tm.group(2))
                refs.append((rel, idx, num, raw.strip()))
                continue
            for m in ISSUE_REF.finditer(clean):
                refs.append((rel, idx, int(m.group(1)), raw.strip()))
    return refs


def load_issues(repo, issues_json, limit):
    """Load GitHub issues as dict[int, dict] from JSON file or live gh CLI."""
    if issues_json is not None:
        try:
            data = json.loads(Path(issues_json).read_text(encoding='utf-8'))
        except (OSError, json.JSONDecodeError) as exc:
            raise RuntimeError(f'cannot read {issues_json}: {exc}') from exc
    else:
        cmd = [
            'gh',
            'issue',
            'list',
            '--repo',
            repo,
            '--state',
            'all',
            '--limit',
            str(limit),
            '--json',
            'number,title,state,labels,url',
        ]
        try:
            res = subprocess.run(cmd, capture_output=True, text=True, timeout=60)
        except (OSError, subprocess.TimeoutExpired) as exc:
            raise RuntimeError(f'gh failed: {exc}') from exc
        if res.returncode != 0:
            err = (res.stderr or res.stdout).strip()
            raise RuntimeError(f'gh issue list exited {res.returncode}: {err}')
        try:
            data = json.loads(res.stdout)
        except json.JSONDecodeError as exc:
            raise RuntimeError(f'gh returned invalid JSON: {exc}') from exc

    if not isinstance(data, list):
        raise RuntimeError('issues JSON must be a list of issue objects')
    issues = {}
    for item in data:
        num = int(item['number'])
        issues[num] = {
            'number': num,
            'title': str(item.get('title', '')),
            'state': str(item.get('state', '')).upper(),
            'url': str(item.get('url', f'https://github.com/{repo}/issues/{num}')),
            'labels': [
                lbl['name'] if isinstance(lbl, dict) else str(lbl)
                for lbl in item.get('labels', [])
            ],
        }
    return issues


def sync_issue_links(root, issues, repo, dry_run=False):
    """Convert bare #NNN refs for known issues in docs/todo*.md to Markdown links.

    Returns list of (rel_path, count_updated).
    """
    changed = []
    for doc in todo_files(root):
        rel = doc.relative_to(root).as_posix()
        raw_text = doc.read_text(encoding='utf-8')
        lines = raw_text.split('\n')
        out_lines = []
        fenced = False
        file_updates = 0

        for line in lines:
            if FENCE.match(line):
                fenced = not fenced
                out_lines.append(line)
                continue
            if fenced:
                out_lines.append(line)
                continue

            # Preserve tracked-issue lines' copied title text past the separator
            prefix = line
            suffix = ''
            tm = TRACKED_LINE.match(line)
            if tm:
                prefix = line[: tm.end()]
                suffix = line[tm.end() :]

            # Protect inline code spans and already-linked [#NNN](...) spans
            protected = []

            def stash(m):
                protected.append(m.group(0))
                return f'\x00PROT{len(protected) - 1}\x00'

            work = CODE_SPAN.sub(stash, prefix)
            work = LINKED_ISSUE.sub(stash, work)

            def replace_ref(m):
                nonlocal file_updates
                num = int(m.group(1))
                if num not in issues:
                    return m.group(0)
                file_updates += 1
                url = issues[num].get('url') or f'https://github.com/{repo}/issues/{num}'
                return f'[#{num}]({url})'

            work = ISSUE_REF.sub(replace_ref, work)
            work = re.sub(r'\x00PROT(\d+)\x00', lambda m: protected[int(m.group(1))], work)
            out_lines.append(work + suffix)

        if file_updates:
            changed.append((rel, file_updates))
            if not dry_run:
                doc.write_text('\n'.join(out_lines), encoding='utf-8')
    return changed


def analyse(root, issues):
    """Cross-check todo refs against issues dict."""
    refs = parse_todo_refs(root)
    closed_refs = []
    referenced_numbers = set()
    for rel, lineno, num, snippet in refs:
        referenced_numbers.add(num)
        issue = issues.get(num)
        if issue is not None and issue['state'] == 'CLOSED':
            closed_refs.append((rel, lineno, num, issue['title'], snippet))

    unlinked_open = [
        issues[n]
        for n in sorted(issues)
        if issues[n]['state'] == 'OPEN' and n not in referenced_numbers
    ]
    return refs, closed_refs, unlinked_open


def format_report(refs, closed_refs, unlinked_open, link_failures, issues_checked=True):
    """Format a Markdown drift report."""
    out = ['# Todo / GitHub Issues Sync Report', '']
    if issues_checked:
        out.append(f'- Todo issue references scanned: {len(refs)}')
        out.append(f'- Closed issues still referenced in `docs/todo`: {len(closed_refs)}')
        out.append(f'- Open GitHub issues not linked in `docs/todo`: {len(unlinked_open)}')
    if link_failures is not None:
        out.append(f'- Broken local links in `docs/` and `README.md`: {len(link_failures)}')

    if issues_checked:
        out += ['', '## Closed issues referenced in docs/todo', '']
        if closed_refs:
            for rel, lineno, num, title, _ in closed_refs:
                out.append(f'- `{rel}:{lineno}` — #{num} ({title})')
        else:
            out.append('None.')

        out += ['', '## Open GitHub issues not linked in docs/todo', '']
        if unlinked_open:
            for item in unlinked_open:
                out.append(f'- [#{item["number"]}]({item["url"]}) — {item["title"]}')
        else:
            out.append('None.')

    if link_failures is not None:
        out += ['', '## Broken local links', '']
        if link_failures:
            for f in link_failures:
                out.append(f'- `{f}`')
        else:
            out.append('None.')

    return '\n'.join(out) + '\n'


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__.split('\n\n')[0])
    ap.add_argument('--root', type=Path, default=ROOT, help='checkout root (default: this script\'s repo)')
    ap.add_argument('--repo', default=DEFAULT_REPO, help=f'GitHub repository (default: {DEFAULT_REPO})')
    ap.add_argument('--issues-json', type=Path, help='read issues from a gh JSON snapshot instead of running gh')
    ap.add_argument('--limit', type=int, default=DEFAULT_LIMIT, help=f'gh issue list limit (default: {DEFAULT_LIMIT})')
    ap.add_argument('--check-links', action='store_true', help='check relative links and anchors in docs/ and README.md')
    ap.add_argument('--links-only', action='store_true', help='run only the local docs link check (no gh or JSON)')
    ap.add_argument('--report', action='store_true', help='print a Markdown summary report of drift')
    ap.add_argument('--sync-links', action='store_true', help='rewrite bare #NNN refs in docs/todo*.md to issue URLs')
    ap.add_argument('--dry-run', action='store_true', help='with --sync-links, report counts without writing files')
    ap.add_argument('--strict', action='store_true', help='exit 1 on drift even when --report is used')
    ap.add_argument(
        '--allow-unlinked',
        action='store_true',
        help='report unlinked open issues without failing (still fails on closed refs and broken links)',
    )
    args = ap.parse_args(argv)

    if args.dry_run and not args.sync_links:
        ap.error('--dry-run requires --sync-links')
    if args.links_only and (args.issues_json or args.sync_links):
        ap.error('--links-only cannot be combined with --issues-json or --sync-links')

    root = args.root.resolve()
    link_failures = check_docs_links(root) if (args.check_links or args.links_only) else None

    refs, closed_refs, unlinked_open = [], [], []
    issues_checked = not args.links_only

    if issues_checked:
        try:
            issues = load_issues(args.repo, args.issues_json, args.limit)
        except RuntimeError as exc:
            print(f'todo-sync: {exc}', file=sys.stderr)
            return 2

        if args.sync_links:
            changed = sync_issue_links(root, issues, args.repo, dry_run=args.dry_run)
            verb = 'would link' if args.dry_run else 'linked'
            if changed:
                for rel, count in changed:
                    print(f'{rel}: {verb} {count} issue reference(s)')
            else:
                print('docs/todo: no bare issue references to link')

        refs, closed_refs, unlinked_open = analyse(root, issues)

    has_drift = bool(closed_refs or link_failures or (unlinked_open and not args.allow_unlinked))

    if args.report:
        sys.stdout.write(format_report(refs, closed_refs, unlinked_open, link_failures, issues_checked))
        return 1 if (args.strict and has_drift) else 0

    if issues_checked:
        for rel, lineno, num, title, _ in closed_refs:
            print(f'{rel}:{lineno}: references CLOSED issue #{num}: {title}')
        for item in unlinked_open:
            print(f'docs/todo: OPEN issue #{item["number"]} is not linked: {item["title"]}')
    if link_failures:
        for f in link_failures:
            print(f)

    if has_drift:
        parts = []
        if closed_refs:
            parts.append(f'{len(closed_refs)} closed ref(s)')
        if unlinked_open:
            parts.append(f'{len(unlinked_open)} unlinked open issue(s)')
        if link_failures:
            parts.append(f'{len(link_failures)} broken link(s)')
        print('todo-sync: ' + ', '.join(parts), file=sys.stderr)
        return 1
    return 0


if __name__ == '__main__':
    sys.exit(main())
