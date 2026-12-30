# SPDX-License-Identifier: GPL-3.0-or-later
"""Check simple xcc link commands against the dependencies visible to CTest."""
import json
from pathlib import Path
import re
import subprocess
import sys


def links(driver):
    # Only literal default-target links. A variable in place of flags may hide -c or a target.
    source = driver.read_text(encoding="utf-8")
    for command in re.findall(r'execute_process\(\s*COMMAND\s+"?\$\{XCC\}"?\s+([^)]*)', source):
        args = command.split()
        if "-o" not in args or set(args) & {"-c", "-S", "-E", "--lisp", "--bitcode", "-t"}:
            continue
        if any(arg.startswith("--cbcaot") for arg in args):
            continue
        if not any(arg.startswith("$") for arg in args[:args.index("-o")]):
            return True
    return False


ctest, build = sys.argv[1:]
tests = json.loads(subprocess.check_output(
    [ctest, "--test-dir", build, "--show-only=json-v1", "-R", "^xcc_"]))
missing = []
for test in tests["tests"]:
    cmd = test.get("command", [])
    if "-P" not in cmd or not any(arg.startswith("-DXCC=") for arg in cmd):
        continue
    labels = next((p["value"] for p in test["properties"] if p["name"] == "LABELS"), [])
    if "build:cbcaot" in labels or any(Path(arg).name in {"cbcaot", "cbcaot.exe"} for arg in cmd):
        continue
    if links(Path(cmd[cmd.index("-P") + 1])):
        missing.append(test["name"])
if missing:
    sys.exit("xcc links without declaring build:cbcaot: " + ", ".join(missing))
