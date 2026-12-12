;;;; enc.lisp - Fujitsu FR-V encoding, 100% coverage and 743-instruction round-trip tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.frv)

(defun frv-check (label got want)
  (unless (eql got want)
    (error "frv_enc ~A: got ~S, want ~S" label got want)))

(defun run-enc-tests ()
  (let* ((encs (frv-encodings))
         (insns (isa-insn-list 'frv))
         (missing 0))
    (frv-check "generated-count" (length encs) 743)
    (frv-check "defined-count" (length insns) 743)
    ;; Every single generated encoding has semantics (0 missing)
    (dolist (e encs)
      (let ((i (find-insn 'frv (first e))))
        (unless (and i (insn-body i))
          (setq missing (+ missing 1))
          (format t "MISSING: ~A~%" (first e)))))
    (frv-check "missing" missing 0)

    ;; Spot-check canonical binutils FR-V words (P=1 sets bit 31 = #x80000000)
    (frv-check "add-r1-r2-r3" (frv-enc/add 1 3 1 2) #x86001002)
    (frv-check "sub-r4-r5-r6" (frv-enc/sub 1 6 4 5) #x8C004105)
    (frv-check "ori-r0-0-r0-nop" (frv-enc/ori 1 0 0 0) #x80880000)
    (frv-check "mnop" (frv-enc/mnop 1) #xFFEE0EC0)
    (frv-check "fnop" (frv-enc/fnop 1) #x81E40340)

    ;; Round-trip encode -> decode on ALL 743 instructions (both P=0 and P=1)
    ;; For mclracc-1 (overlapped by mnop when acck=0), test with acck=1 so it decodes to mclracc-1!
    (dolist (i insns)
      (let* ((nm (insn-name i))
             (base (if (eq nm 'mclracc-1)
                       (logior (insn-match i) (ash 1 25))
                       (insn-match i))))
        (frv-check (format nil "rt0-~A" nm) (frv-decode base) (insn-index i))
        (frv-check (format nil "rt1-~A" nm) (frv-decode (logior base #x80000000)) (insn-index i))))

    (format t "insns ~D/743 coverage 100% roundtrip 1486/1486~%" (length insns))
    (format t "ok~%")))

(run-enc-tests)
