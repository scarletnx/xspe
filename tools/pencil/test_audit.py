#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Unit tests for tools/pencil/audit.py."""

from __future__ import annotations

import json
import sys
import tempfile
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import audit  # noqa: E402

REQUIRED_FINDING_KEYS = {
    "id",
    "certainty",
    "area",
    "code",
    "targetId",
    "targetLabel",
    "kit",
    "file",
    "line",
    "message",
}


def write_files(root: Path, files: dict[str, str]) -> None:
    """Create repo-relative files under root."""
    for rel, content in files.items():
        p = root / rel
        p.parent.mkdir(parents=True, exist_ok=True)
        p.write_text(content, encoding="utf-8")


def base_repo_files() -> dict[str, str]:
    """Return a minimal valid synthetic xspe layout with zero audit findings."""
    return {
        "CMakeLists.txt": "cmake_minimum_required(VERSION 3.20)\n",
        "cmake/guests.cmake": "",
        "src/files.cmake": (
            'if(XSPE_GPU MATCHES "^(vk|sw)$")\n'
            "    set(XSPE_GPU_HAS_RASTER ON)\n"
            "else()\n"
            "    set(XSPE_GPU_HAS_RASTER OFF)\n"
            "endif()\n"
            "if(XSPE_GPU_HAS_RASTER)\n"
            "    set(XSPE_GPU_HAS_PIXELS ON)\n"
            "endif()\n"
        ),
        "src/present/files.cmake": (
            "set(XSPE_PRESENT_VK\n"
            "    ${CMAKE_CURRENT_LIST_DIR}/package.lisp\n"
            "    ${CMAKE_CURRENT_LIST_DIR}/vk.lisp)\n"
            "set(XSPE_PRESENT_SW\n"
            "    ${CMAKE_CURRENT_LIST_DIR}/swpkg.lisp\n"
            "    ${CMAKE_CURRENT_LIST_DIR}/sw.lisp)\n"
            'if(XSPE_GPU STREQUAL "sw")\n'
            "    list(APPEND XSPE_LISP ${XSPE_PRESENT_SW})\n"
            "else()\n"
            "    list(APPEND XSPE_LISP ${XSPE_PRESENT_VK})\n"
            "endif()\n"
            "set(XSPE_PRESENT_SWRASTER OFF)\n"
            'if(XSPE_GPU MATCHES "^(sw)$")\n'
            "    set(XSPE_PRESENT_SWRASTER ON)\n"
            "endif()\n"
        ),
        "src/present/package.lisp": (
            "(defpackage :present\n"
            "  (:use :cl)\n"
            "  (:export #:present-open #:present-close #:present-vk-only))\n"
        ),
        "src/present/vk.lisp": "(in-package :present)\n",
        "src/present/swpkg.lisp": (
            "(defpackage :present\n"
            "  (:use :cl)\n"
            "  (:export #:present-open #:present-close #:present-raster-open))\n"
        ),
        "src/present/sw.lisp": "(in-package :present)\n",
        "src/isa/cpua/files.cmake": "set(XSPE_ISA_FILES ${CMAKE_CURRENT_LIST_DIR}/isa.lisp)\n",
        "src/isa/cpua/isa.lisp": (
            "(in-package :isa.cpua)\n"
            "(defhost host-a-read ((addr u32)) u32 0)\n"
            "(defhost host-a-lisp-body ((x u32)) u32 (+ x 1))\n"
            "(defhost-body host-a-lisp-body ((x u32)) u32 x)\n"
        ),
        "tools/ctil/resolute/cpua/host.c": "CTIL_N(host_a_read)(u32 addr) { return 0; }\n",
        "src/dev/io/deva/files.cmake": "set(XSPE_DEV_FILES ${CMAKE_CURRENT_LIST_DIR}/deva.lisp)\n",
        "src/dev/io/deva/deva.lisp": "(in-package :dev.io.deva)\n",
        "src/os/osa/files.cmake": "set(XSPE_OS_FILES ${CMAKE_CURRENT_LIST_DIR}/osa.lisp)\n",
        "src/os/osa/osa.lisp": "(in-package :os.osa)\n",
        "src/sys/mach1/machine.cmake": (
            "set(XSPE_MACHINE_KIND home)\n"
            "set(XSPE_GUESTS cpua)\n"
            "set(XSPE_MACHINE_OS osa)\n"
            "set(XSPE_MACHINE_DEVICE_AREAS dev/io/deva)\n"
            "set(XSPE_MACHINE_GPUS vk sw)\n"
            "set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)\n"
        ),
        "src/sys/mach1/files.cmake": (
            "if(XSPE_GPU_HAS_VK)\n"
            "    list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/vk_only.lisp)\n"
            "endif()\n"
        ),
        "src/sys/mach1/main.lisp": (
            "(in-package :sys.mach1)\n"
            "(defun run () (present:present-open))\n"
        ),
        "src/sys/mach1/vk_only.lisp": (
            "(in-package :sys.mach1)\n"
            "(defun vk-hook () (present:present-vk-only))\n"
        ),
        "tests/sys/mach1/tests.cmake": "add_test(NAME mach1_smoke COMMAND true)\n",
        "tests/dev/io/deva/tests.cmake": "add_test(NAME deva_smoke COMMAND true)\n",
        "tests/os/osa/tests.cmake": "add_test(NAME osa_smoke COMMAND true)\n",
    }


class AuditTests(unittest.TestCase):
    """Tests for tools/pencil/audit.py."""

    def test_clean_repo_zero_findings(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_files(root, base_repo_files())
            payload = audit.run_audit(root)
            self.assertEqual(payload["summary"]["total"], 0)
            self.assertEqual(payload["summary"]["certain"], 0)
            self.assertEqual(payload["summary"]["to_be_checked"], 0)
            self.assertEqual(payload["findings"], [])
            out = root / "out" / "audit.json"
            rc = audit.main(["--root", str(root), "--out", str(out), "--check"])
            self.assertEqual(rc, 0)
            self.assertTrue(out.is_file())

    def test_cmake_wiring_anomalies_are_certain(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            files = base_repo_files()
            files["src/sys/mach1/machine.cmake"] = (
                "set(XSPE_MACHINE_KIND home)\n"
                "set(XSPE_GUESTS cpua badisa)\n"
                "set(XSPE_MACHINE_GPU_BACKENDS vk sw)\n"
                "set(XSPE_MACHINE_OS bados)\n"
                "set(XSPE_MACHINE_DEVICE_AREAS dev/io/baddev)\n"
                "set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)\n"
            )
            write_files(root, files)
            payload = audit.run_audit(root)
            certain = {f["code"]: f for f in payload["findings"] if f["certainty"] == "certain"}
            self.assertEqual(certain["MISNAMED_GPU_VAR"]["line"], 3)
            self.assertEqual(certain["MISNAMED_GPU_VAR"]["kit"], "mach1")
            self.assertEqual(certain["MISNAMED_GPU_VAR"]["file"], "src/sys/mach1/machine.cmake")
            self.assertEqual(certain["UNKNOWN_MACHINE_OS"]["line"], 4)
            self.assertEqual(certain["UNRESOLVED_DEVICE_AREA"]["line"], 5)
            self.assertIn("UNKNOWN_GUEST_ISA", certain)

    def test_defhost_gaps_and_unused_body(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            files = base_repo_files()
            files["src/isa/cpua/isa.lisp"] = (
                "(in-package :isa.cpua)\n"
                "(defhost host-a-read ((addr u32)) u32 0)\n"
                "(defhost host-missing-c ((x u32)) u32 (+ x 1))\n"
                "(defhost host-unimpl () nil nil)\n"
                "(defhost-body host-extra-body () nil)\n"
            )
            write_files(root, files)
            payload = audit.run_audit(root)
            by_code = {f["code"]: f for f in payload["findings"] if f["certainty"] == "certain"}
            self.assertEqual(by_code["DEFHOST_MISSING_C_IMPL"]["line"], 3)
            self.assertEqual(by_code["DEFHOST_UNIMPLEMENTED"]["line"], 4)
            self.assertEqual(by_code["UNUSED_DEFHOST_BODY"]["line"], 5)
            self.assertEqual(by_code["DEFHOST_MISSING_C_IMPL"]["area"], "defhost gap")

    def test_presenter_parity_guards_and_sw_parity(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            files = base_repo_files()
            files["src/present/files.cmake"] = (
                "set(XSPE_PRESENT_VK\n"
                "    ${CMAKE_CURRENT_LIST_DIR}/package.lisp\n"
                "    ${CMAKE_CURRENT_LIST_DIR}/vk.lisp)\n"
                "set(XSPE_PRESENT_SW\n"
                "    ${CMAKE_CURRENT_LIST_DIR}/swpkg.lisp\n"
                "    ${CMAKE_CURRENT_LIST_DIR}/sw.lisp)\n"
                "set(XSPE_PRESENT_AM\n"
                "    ${CMAKE_CURRENT_LIST_DIR}/ampkg.lisp\n"
                "    ${CMAKE_CURRENT_LIST_DIR}/am.lisp)\n"
                "set(XSPE_PRESENT_NVRM\n"
                "    ${CMAKE_CURRENT_LIST_DIR}/nvrmpkg.lisp\n"
                "    ${CMAKE_CURRENT_LIST_DIR}/nvrm.lisp)\n"
                'if(XSPE_GPU STREQUAL "sw")\n'
                "    list(APPEND XSPE_LISP ${XSPE_PRESENT_SW})\n"
                'elseif(XSPE_GPU STREQUAL "amdgpu")\n'
                "    list(APPEND XSPE_LISP ${XSPE_PRESENT_AM})\n"
                'elseif(XSPE_GPU STREQUAL "nvrm")\n'
                "    list(APPEND XSPE_LISP ${XSPE_PRESENT_NVRM})\n"
                "else()\n"
                "    list(APPEND XSPE_LISP ${XSPE_PRESENT_VK})\n"
                "endif()\n"
                "set(XSPE_PRESENT_SWRASTER OFF)\n"
                'if(XSPE_GPU MATCHES "^(sw|amdgpu|nvrm)$")\n'
                "    set(XSPE_PRESENT_SWRASTER ON)\n"
                "endif()\n"
            )
            files["src/present/ampkg.lisp"] = (
                "(defpackage :present\n"
                "  (:use :cl)\n"
                "  (:export #:present-open #:present-raster-open))\n"
            )
            files["src/present/am.lisp"] = "(in-package :present)\n"
            files["src/present/nvrmpkg.lisp"] = (
                "(defpackage :present\n"
                "  (:use :cl)\n"
                "  (:export #:present-open #:present-close))\n"
            )
            files["src/present/nvrm.lisp"] = "(in-package :present)\n"
            files["src/sys/mach1/main.lisp"] = (
                "(in-package :sys.mach1)\n"
                "(defun run ()\n"
                "  (present:present-open)\n"
                "  (present:present-vk-only))\n"
            )
            write_files(root, files)
            payload = audit.run_audit(root)
            certain = [f for f in payload["findings"] if f["certainty"] == "certain"]
            check = [f for f in payload["findings"] if f["certainty"] == "to_be_checked"]
            self.assertTrue(
                any(
                    f["code"] == "PRESENT_CALL_MISSING"
                    and f["kit"] == "mach1"
                    and f["file"] == "src/sys/mach1/main.lisp"
                    and f["line"] == 4
                    for f in certain
                )
            )
            self.assertTrue(
                any(f["code"] == "PRESENT_SW_PARITY" and f["targetId"] == "present:amdgpu" for f in certain)
            )
            self.assertTrue(
                any(f["code"] == "PRESENT_NORASTER_FALLBACK" and f["targetId"] == "present:nvrm" for f in check)
            )
            self.assertGreaterEqual(len(payload["presenter_parity"]), 2)

    def test_heuristics_and_schema_invariants(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            files = base_repo_files()
            files["src/dev/misc/unused/files.cmake"] = "set(XSPE_DEV_FILES ${CMAKE_CURRENT_LIST_DIR}/u.lisp)\n"
            files["src/dev/misc/unused/u.lisp"] = "(in-package :dev.misc.unused)\n"
            files["src/os/unusedos/files.cmake"] = "set(XSPE_OS_FILES ${CMAKE_CURRENT_LIST_DIR}/o.lisp)\n"
            files["src/os/unusedos/o.lisp"] = "(in-package :os.unusedos)\n"
            files["src/isa/unusedisa/files.cmake"] = "set(XSPE_ISA_FILES ${CMAKE_CURRENT_LIST_DIR}/i.lisp)\n"
            files["src/isa/unusedisa/i.lisp"] = "(in-package :isa.unusedisa)\n"
            files["src/sys/mach2/machine.cmake"] = (
                "set(XSPE_MACHINE_KIND handheld)\n"
                "set(XSPE_GUESTS cpua)\n"
                "set(XSPE_MACHINE_OS osa)\n"
                "set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)\n"
            )
            files["src/sys/mach2/main.lisp"] = "(in-package :sys.mach2)\n"
            write_files(root, files)

            p1 = audit.run_audit(root)
            p2 = audit.run_audit(root)
            j1 = json.dumps(p1, indent=2)
            j2 = json.dumps(p2, indent=2)
            self.assertEqual(j1, j2)
            self.assertNotIn("/home/", j1)
            self.assertEqual(p1["summary"]["certain"], 0)

            codes = {f["code"] for f in p1["findings"]}
            self.assertEqual(codes, {"ORPHAN_DEVICE", "ORPHAN_OS", "ORPHAN_ISA", "UNTESTED_MACHINE"})
            for f in p1["findings"]:
                self.assertEqual(set(f.keys()), REQUIRED_FINDING_KEYS)
                self.assertEqual(f["certainty"], "to_be_checked")
                self.assertIsInstance(f["line"], int)
                self.assertGreaterEqual(f["line"], 1)
                self.assertFalse(f["file"].startswith("/"))

    def test_cli_check_exits_nonzero_on_certain(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            files = base_repo_files()
            files["src/isa/cpua/isa.lisp"] = "(defhost host-unimpl () nil nil)\n"
            write_files(root, files)
            out = root / "audit.json"
            rc = audit.main(["--root", str(root), "--out", str(out), "--check"])
            self.assertEqual(rc, 1)
            data = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual(data["summary"]["certain"], 1)


if __name__ == "__main__":
    unittest.main()
