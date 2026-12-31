#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""boards.py --kit KIT --cpu CPU --roms DIR --work DIR (--write FILE | --check FILE) [ID ..]

Runs the firmware of the kit's PCs, two at a time, with the floppy of mkrom.py in drive A, and says how far each gets:

  boots     the floppy's boot sector ran (its line is on the screen), or the firmware's own BASIC started
  disk      the firmware asked a drive for a sector, and the boot sector did not run
  screen    text is on the screen, and no drive was asked
  post      no text; the last POST code
  missing   the board has devices xspe lacks (their names); it was not run
  no file   the ROM set has not the board's firmware

--write puts the rows into FILE's table (docs/systems/pcs.md) and leaves the rows of other PCs; --check fails when a PC
gets less far than its row says. Nothing of the firmware goes into the table: a level, a POST code, device names."""
import argparse
import os
import re
import subprocess
import sys
from concurrent.futures import ThreadPoolExecutor

LEVELS = ['missing', 'no file', 'stops', 'post', 'screen', 'disk', 'boots']
HEAD = '| Board | Name | Processor | Reaches | |\n|---|---|---|---|---|\n'
# what is pressed while the firmware waits (HID usages, in turn): F1, Escape, F10, Y and Enter, which also gets
# through a setup program and saves; nothing; Enter; Escape
KEYS = (int.from_bytes(bytes((58, 41, 67, 28, 40)), 'little'), 0, 40, 41)


def output(cmd, seconds):
    """(exit status, output), or None when the program did not end in time; then it is asked to (TERM, never KILL: a program
    killed while it has the GPU open can take the machine down)"""
    p = subprocess.Popen(cmd, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
    try:
        out, err = p.communicate(timeout=seconds)
        return p.returncode, (out + err).decode('latin-1')
    except subprocess.TimeoutExpired:
        p.terminate()
        p.communicate()
        return None


def kit_list(kit):
    r = output([kit, '--headless', '--no-gpu', '--list-models'], 60) or (1, '')
    return [l.split('|') for l in r[1].split('\n') if l.count('|') == 5]


def run(a, row, key, frames, blank=False):
    img = 'boot360.img' if row[2] in ('8088', '8086', '186') else 'boot1440.img'
    cmd = [a.kit, '--headless', '--no-gpu', '--deterministic', '--frames', str(frames), '--model', row[0],
           '--roms', a.roms, '--fda', os.path.join(a.work, img), '--text']
    if row[5]:
        cmd += ['--without-missing']
    if blank:
        cmd += ['--cmos-blank']
    if key:
        cmd += ['--press', str(key)]
    if a.nice:
        cmd = ['nice'] + cmd
    r = output(cmd, a.timeout)
    if r is None:
        return 'stops', 'no end after %d s' % a.timeout
    status, t = r
    if 'cannot be opened' in t and 'firmware file' in t:
        return 'no file', ''
    m = re.search(r'board: POST (\w+) \((\d+) codes\), text lines (\d+), disk reads asked (\d+)', t)
    if not m:
        return 'stops', 'the kit ended with %d' % status
    code = 'POST ' + m.group(1) if m.group(2) != '0' else 'no POST code'
    stop = re.search(r'CPU stop (\d+) at (\w+)', t)
    if 'XSPE BOOT SECTOR RAN' in t:
        return 'boots', ''
    if re.search(r'\| .*Personal Computer Basic|\| .*Cassette Basic', t, re.I):
        return 'boots', 'BASIC in ROM'
    tail = ', the processor stopped at ' + stop.group(2) if stop else ''
    if int(m.group(4)):
        return 'disk', code + tail
    if int(m.group(3)):
        return 'screen', code + tail
    return 'post', code + tail


def board(a, row):
    if row[5]:
        lacks = row[5].replace(' ', ', ')
        # a row of a PC that lacks a device says that; how far the rest of it gets is told beside it
        if a.lacking:
            got = run(a, row, KEYS[0], a.frames)
            lacks += '; without: ' + ' '.join(got).strip()
        return 'missing', lacks
    best = ('missing', '')
    for key in KEYS if not a.quick else KEYS[:1]:
        got = run(a, row, key, a.frames)
        if LEVELS.index(got[0]) > LEVELS.index(best[0]):
            best = got
        if got[0] in ('boots', 'no file', 'stops', 'post'):
            break
    # a CMOS RAM that is set up but without the BIOS's own bytes is a state a real board never has: one that stops then
    # is started as after a new battery
    if best[0] not in ('boots', 'no file') and not best[1].startswith('no end'):
        got = run(a, row, KEYS[0], a.frames, True)
        if LEVELS.index(got[0]) > LEVELS.index(best[0]):
            best = got[0], (got[1] + '; with a blank CMOS').lstrip('; ')
    return best


def table_read(path):
    t = open(path, encoding='utf-8').read() if os.path.exists(path) else ''
    i = t.find(HEAD)
    if i < 0:
        return t.rstrip('\n') + '\n\n', {}, ''
    j = i + len(HEAD)
    rows = {}
    while t.startswith('| `', j):
        k = t.index('\n', j)
        c = [x.strip() for x in t[j:k].strip('|').split('|')]
        rows[c[0].strip('`')] = c[1:]
        j = k + 1
    return t[:i], rows, t[j:]


def ids_in_order(root):
    s = open(os.path.join(root, 'src/sys/pc/models.lisp'), encoding='utf-8').read()
    return re.findall(r'^\(defpc "([^"]+)" "([^"]*)"', s, re.M)


def told(a, r):
    res = board(a, r)
    if not a.write and not a.check:
        print('%-16s %-8s %s' % (r[0], *res), flush=True)
    return res


def main():
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument('--kit', required=True)
    p.add_argument('--cpu', required=True)
    p.add_argument('--roms', required=True)
    p.add_argument('--work', required=True, help='where mkrom.py wrote the floppies')
    p.add_argument('--write')
    p.add_argument('--check')
    p.add_argument('--frames', type=int, default=3600, help='60 a second of the PC')
    p.add_argument('--timeout', type=int, default=60)
    p.add_argument('--jobs', type=int, default=2)
    p.add_argument('--quick', action='store_true', help='one run a board')
    p.add_argument('--lacking', action='store_true', help='run the PCs that lack devices too, without them')
    p.add_argument('--nice', action='store_true')
    p.add_argument('id', nargs='*')
    a = p.parse_args()
    a.kit = os.path.abspath(a.kit)
    rows = [r for r in kit_list(a.kit) if not a.id or r[0] in a.id]
    rows = [r for r in rows if r[2] != 'emulated' and (a.cpu in r[4].split() or not r[4])]
    if not rows:
        sys.exit('boards.py: the kit has none of these PCs')
    with ThreadPoolExecutor(a.jobs) as ex:
        res = dict(zip((r[0] for r in rows), ex.map(lambda r: told(a, r), rows)))
    n = {}
    for v in res.values():
        n[v[0]] = n.get(v[0], 0) + 1
    print(', '.join('%s %d' % (l, n[l]) for l in reversed(LEVELS) if l in n))
    if a.write:
        head, old, rest = table_read(a.write)
        for r in rows:
            old[r[0]] = [r[1], a.cpu, res[r[0]][0], res[r[0]][1]]
        out = HEAD
        root = os.path.join(os.path.dirname(os.path.abspath(__file__)), '../../..')
        for i, name in ids_in_order(root):
            if i in old:
                out += '| `%s` | %s |\n' % (i, ' | '.join(old[i]))
        open(a.write, 'w', encoding='utf-8').write(head + out + rest)
    bad = 0
    if a.check:
        old = table_read(a.check)[1]
        for r in rows:
            o = old.get(r[0])
            if o and o[1] == a.cpu and LEVELS.index(res[r[0]][0]) < LEVELS.index(o[2]):
                bad += 1
                print('%s: reaches "%s" (%s), its row says "%s"' % (r[0], *res[r[0]], o[2]))
    elif a.write:
        for r in rows:
            print('%-16s %-8s %s' % (r[0], *res[r[0]]))
    sys.exit(1 if bad else 0)


if __name__ == '__main__':
    main()
