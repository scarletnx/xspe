# wlproto.py - the Wayland opcodes and values of wlraw.c checked against the protocol's XML files of the system
# ([WAYLAND] wayland.xml, [XDGSHELL], [PRESTIME], [VIEWPORTER], [LINUXDMABUF], [TEARING], [WLFIFO], [COMMITTIMING],
# [WLSYNCOBJ], [DRMLEASE], [XDGDECO]): each WL_*, XDG_*, WP_*, ZWP_*, ZXDG_* #define is a request's or an
# event's position in its interface, or an enumeration's entry. "skipped" when the XML files are not there.
# python3 wlproto.py <wlraw.c> <xml> ...
# SPDX-License-Identifier: GPL-3.0-or-later
import re
import sys
import xml.etree.ElementTree as ET

src, xmls = sys.argv[1], [x for x in sys.argv[2:]]
ifaces = {}
for x in xmls:
    try:
        root = ET.parse(x).getroot()
    except (OSError, ET.ParseError):
        print("skipped (no %s)" % x)
        sys.exit(0)
    for i in root.iter("interface"):
        ifaces[i.get("name")] = i

defines = re.findall(r"^#define ((?:WL|XDG|WP|ZWP|ZXDG)_[A-Z0-9_]+) (\S+)", open(src).read(), re.M)
names = sorted(ifaces, key=len, reverse=True)
bad = 0
for name, value in defines:
    low = name.lower()
    iface = next((n for n in names if low.startswith(n + "_")), None)
    if iface is None:
        print("FAIL %s: no interface of that name" % name)
        bad += 1
        continue
    rest = low[len(iface) + 1:]
    v = int(value, 0)
    found = []
    for kind in ("request", "event"):
        msgs = [m for m in ifaces[iface] if m.tag == kind]
        found += ["%s %d" % (kind, k) for k, m in enumerate(msgs) if m.get("name") == rest]
    for e in ifaces[iface].iter("enum"):
        en = e.get("name")
        if rest.startswith(en + "_"):
            found += ["enum %s" % x.get("value") for x in e.iter("entry") if x.get("name") == rest[len(en) + 1:]]
    ok = [f for f in found if int(f.split()[-1], 0) == v]
    if not ok:
        print("FAIL %s = %s: the XML says %s" % (name, value, ", ".join(found) or "nothing"))
        bad += 1
print("%d values checked against %d interfaces, %d wrong" % (len(defines), len(ifaces), bad))
sys.exit(1 if bad else 0)
