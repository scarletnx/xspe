;;;; enc.lisp - Blackfin encoding, coverage and 65,536-word 16-bit decode tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.bfin)

(defun bfin-check (label got want)
  (unless (eql got want)
    (error "bfin_enc ~A: got ~S, want ~S" label got want)))

(defun run-enc-tests ()
  (let* ((encs (bfin-encodings))
         (n16 (length (isa-insn-list 'bfin16)))
         (n32 (length (isa-insn-list 'bfin32)))
         (total (+ n16 n32)))
    ;; Every generated format has semantics (100% coverage)
    (bfin-check "generated-count" (length encs) 38)
    (bfin-check "bfin16-count" n16 26)
    (bfin-check "bfin32-count" n32 12)
    (bfin-check "total-count" total 38)
    (dolist (e encs)
      (let* ((nm (first e))
             (w (third e))
             (isa (if (= w 16) 'bfin16 'bfin32))
             (i (find-insn isa nm)))
        (unless (and i (insn-body i))
          (error "bfin_enc: missing semantics for ~S" nm))
        ;; Verify generated mask & match agree with binutils dispatch mask/opc
        (bfin-check (format nil "mask-~A" nm) (insn-mask i) (fifth e))
        (bfin-check (format nil "opc-~A" nm) (insn-match i) (fourth e))))

    ;; Verify well-known GNU binutils Blackfin encodings
    (bfin-check "nop" (bfin-enc/progctrl 0 0) #x0000)
    (bfin-check "rts" (bfin-enc/progctrl 1 0) #x0010)
    (bfin-check "mnop" (bfin-enc/mnop 0) #xC0031800)
    (bfin-check "mnop-m" (bfin-enc/mnop 1) #xC8031800)
    (bfin-check "add-r0-r1-r2" (bfin-enc/comp3op 0 0 2 1) #x5011)
    (bfin-check "link-16" (bfin-enc/linkage 0 4) #xE8000004)
    (bfin-check "unlink" (bfin-enc/linkage 1 0) #xE8010000)
    (bfin-check "regmv-r0-p1" (bfin-enc/regmv 0 1 0 1) #x3041)
    (bfin-check "r0.l=1234" (bfin-enc/ldimmhalf 0 0 0 0 0 #x1234) #xE1001234)
    (bfin-check "r0.h=5678" (bfin-enc/ldimmhalf 0 1 0 0 0 #x5678) #xE1405678)

    ;; Round-trip encode -> decode on every 16-bit and 32-bit format
    (dolist (i (isa-insn-list 'bfin16))
      (let* ((w (insn-match i))
             (idx (bfin16-decode w)))
        (bfin-check (format nil "rt16-~A" (insn-name i)) idx (insn-index i))))
    (dolist (i (isa-insn-list 'bfin32))
      (let* ((w (insn-match i))
             (idx (bfin32-decode w)))
        (bfin-check (format nil "rt32-~A" (insn-name i)) idx (insn-index i))))

    ;; Exhaustive 65,536-word 16-bit decode sweep: count defined vs illegal words
    (let ((defined 0) (undef 0))
      (dotimes (w 65536)
        (if (>= (bfin16-decode w) 0)
            (setq defined (+ defined 1))
            (setq undef (+ undef 1))))
      (format t "formats ~D (16b=~D 32b=~D) coverage 100%~%" total n16 n32)
      (format t "bfin16-sweep defined=~D undef=~D~%" defined undef)
      (format t "ok~%"))))

(run-enc-tests)
