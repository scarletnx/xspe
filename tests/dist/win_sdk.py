# SPDX-License-Identifier: GPL-3.0-or-later
"""Stage Windows SDKs, move them away from the toolchain and check the result."""
from pathlib import Path
import subprocess
import sys
import tempfile

helper = Path(__file__).resolve().parents[2] / "tools/dist/win-sdk.sh"
targets = ("x86_64-w64-mingw32", "aarch64-w64-mingw32")
headers = "_mingw.h stdio.h windows.h winsock2.h d3d12.h dxgi.h".split()
libraries = """advapi32 avrt bcrypt d3d12 dxgi dxguid gdi32 hid iphlpapi kernel32 ksuser mmdevapi
               ole32 setupapi shell32 shlwapi ucrt user32 uuid winmm ws2_32 xinput xinput1_4""".split()
notice = "COPYING.MinGW-w64-runtime.txt"


def synthetic(prefix):
    prefix.mkdir()
    (prefix / "LICENSE.TXT").write_text("toolchain")
    inc = prefix / "shared headers"
    (inc / "c++").mkdir(parents=True)
    (inc / "c++/vector").write_text("excluded")
    for header in headers:
        (inc / header).write_text(header)
    (inc / "sys").mkdir()
    (inc / "sys/types.h").symlink_to(inc / "stdio.h")
    for target in targets:
        root = prefix / target
        (root / "lib").mkdir(parents=True)
        (root / "include").symlink_to(inc, target_is_directory=True)
        (root / "share/mingw32").mkdir(parents=True)
        (root / "share/mingw32" / notice).write_text("runtime")
        for name in libraries:
            (root / "lib" / f"lib{name}.a").write_text(target)
        (root / "lib/libc++.a").write_text("excluded")


def stage(tmp, prefix, target):
    sdk = tmp / "initial SDK"
    subprocess.run(["sh", helper, prefix, target, sdk], check=True)
    moved = tmp / ("extracted package " + target) / "sdk"
    moved.parent.mkdir()
    sdk.rename(moved)
    for path in moved.rglob("*"):
        assert not path.is_symlink(), path
        if path.is_file():
            data = path.read_bytes()
            assert bytes(prefix) not in data and bytes(tmp) not in data, path
    assert not (moved / "include/c++").exists()
    assert not (moved / "lib/libc++.a").exists()
    for header in headers:
        assert (moved / "include" / header).is_file(), header
    for name in libraries:
        lib = Path("lib") / f"lib{name}.a"
        assert (moved / lib).read_bytes() == (prefix / target / lib).read_bytes(), lib
    assert (moved / "licenses/LICENSE.TXT").read_bytes() == (prefix / "LICENSE.TXT").read_bytes()
    assert (moved / "licenses" / notice).read_bytes() == (prefix / target / "share/mingw32" / notice).read_bytes()
    return moved


def missing(tmp, prefix, relative):
    root = prefix / targets[0]
    path = root / relative
    data = path.read_bytes()
    path.unlink()
    result = subprocess.run(["sh", helper, prefix, targets[0], tmp / "bad SDK"], capture_output=True, text=True)
    assert result.returncode and relative in result.stderr, result
    path.write_bytes(data)


with tempfile.TemporaryDirectory(prefix="dist win sdk ") as folder:
    tmp = Path(folder)
    if len(sys.argv) == 1:
        prefix = tmp / "fake llvm mingw"
        synthetic(prefix)
        for target in targets:
            sdk = stage(tmp, prefix, target)
            assert (sdk / "include/sys/types.h").read_text() == "stdio.h"
        for item in ("include/windows.h", "include/winsock2.h", "lib/libkernel32.a", "share/mingw32/" + notice):
            missing(tmp, prefix, item)
    else:
        prefix = Path(sys.argv[1])
        sdk = stage(tmp, prefix, targets[0])
        stage(tmp, prefix, targets[1])
        source = tmp / "socket test.c"
        source.write_text("""#include <winsock2.h>
#include <windows.h>
int main(void) { WSADATA data; return WSAStartup(0x202, &data) || !GetCurrentProcessId(); }
""")
        obj = tmp / "socket test.o"
        subprocess.run([sys.argv[2], "-t", "x86_64-win64", "--os", "windows", "-D__GNUC__=13",
                        "-D__GNUC_MINOR__=0", "-I", sdk / "include", "-c", source, "-o", obj], check=True)
        assert obj.stat().st_size
