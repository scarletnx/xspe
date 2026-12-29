;;;; rtti_gate.lisp - cold-start RTTI gating when *PROGRAM-RTTI-ENABLED* is 0 (--interp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies that disabling *PROGRAM-RTTI-ENABLED* skips speculative relocate-all/relocate-undo
;;;; and RTTI scans cleanly during program-load-exefs while keeping program execution intact,
;;;; and that re-enabling it restores full RTTI discovery.

(in-package :os.horizon)

(defvar *fails* 0)

(defun want (what got expected)
  (format t "~48A ~16,'0X~:[  WRONG, want ~16,'0X~;~]~%" what got (= got expected) expected)
  (unless (= got expected) (incf *fails*)))

(defun stage-string (s)
  (let ((p (stage-alloc (length s))))
    (dotimes (i (length s)) (mem-write 8 (+ p i) (char-code (char s i))))
    (values p (length s))))

(defun fix (name)
  (let ((path (concatenate 'string *fix-dir* "/" name)))
    (ref-host-file-slurp path)
    path))

(stage-reset)
(fix "exefs_rtti/main.npdm") (fix "exefs_rtti/rtld") (fix "exefs_rtti/main") (fix "exefs_rtti/sdk")

;; 1. Gated off (--interp): no RTTI scan and no speculative relocations
(setq *program-rtti-enabled* 0)
(relocate-reset)
(multiple-value-bind (p n) (stage-string (concatenate 'string *fix-dir* "/exefs_rtti"))
  (want "load ExeFS with RTTI gated off" (program-load-exefs p n) fmt-ok))
(want "modules loaded" *mod-count* 3)
(want "vtable symbols skipped" nx-vtsym-nsym 0)
(want "vtables skipped" nx-rtti-nvt 0)
(want "classes skipped" nx-rtti-ncls 0)
(want "methods skipped" nx-rtti-nmethods 0)
(want "no speculative RELA relative" *rel-relative* 0)
(want "no speculative RELA abs" *rel-abs* 0)
(want "no speculative RELA glob" *rel-glob* 0)
(want "no speculative RELA jump" *rel-jump* 0)
(want "no speculative RELR" *rel-relr* 0)

;; Program still relocates itself and runs to svc #7 cleanly in interpreter
(let ((cpu (make-a64)))
  (setf (a64-pc cpu) *program-entry* (aref (a64-x cpu) 31) #x4000000000)
  (a64-run cpu 0 100000)
  (want "interp stopped at svc" (a64-exc cpu) +exc-syscall+)
  (want "  svc #0x7" (ldb (byte 16 5) (wr32 (a64-pc cpu))) 7))

;; 2. Re-enabled (default): full RTTI scan restored
(stage-reset)
(setq *program-rtti-enabled* 1)
(multiple-value-bind (p n) (stage-string (concatenate 'string *fix-dir* "/exefs_rtti"))
  (want "reload ExeFS with RTTI enabled" (program-load-exefs p n) fmt-ok))
(want "vtables restored" nx-rtti-nvt 5)
(want "classes restored" nx-rtti-ncls 2)
(want "methods collected (>0)" (if (> nx-rtti-nmethods 0) 1 0) 1)

(format t "~:[FAIL~;PASS~]~%" (= *fails* 0))
