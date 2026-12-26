#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""val.py - wasm-tools on the module of emit.lisp: val.py WASM-TOOLS FEATURES BELOW MODULE.wat

The module must be valid with FEATURES, those of its edition, and must not be with BELOW, those of the edition before
("-": there is none). wasm-tools then prints it, and each function must hold the instruction that its line in MODULE
names: an opcode of another instruction of the same type would be valid too."""
import re
import subprocess
import sys


def main():
    tool, features, below, path = sys.argv[1:5]
    text = open(path, encoding="utf-8").read().replace("[exit 0]\n", "")  # ctil --eval's own line

    def wasm_tools(*args, **more):
        return subprocess.run([tool, *args], input=text, stdout=subprocess.PIPE, text=True, **more)
    wasm_tools("validate", "--features", features, check=True)
    if below != "-" and wasm_tools("validate", "--features", below, stderr=subprocess.DEVNULL).returncode == 0:
        sys.exit(f"the module is valid with {below} only")
    if ";; the validator: 0\n" not in text:
        sys.exit("the module's own validator refuses it")
    names = re.findall(r'^  "[^"]*" ;; (\S+)', text, re.M)
    printed = wasm_tools("print", check=True).stdout
    functions = re.split(r"^  \(func ", printed, flags=re.M)[1:]
    wrong = 0
    if len(functions) != len(names) or not names:
        sys.exit(f"{len(names)} instructions, {len(functions)} functions printed")
    for name, body in zip(names, functions):
        # the text form has one name for select with and without its type
        spelt = "select (result" if name == "select_t" else name
        lines = [re.sub(r"\s*;;.*", "", line).strip() for line in body.splitlines()]
        if not any(line == spelt or line.startswith(spelt + " ") for line in lines):
            print(f"{name}: wasm-tools reads\n{body}")
            wrong += 1
    print(f"{len(names)} instructions, {wrong} read as others")
    sys.exit(1 if wrong else 0)


if __name__ == "__main__":
    main()
