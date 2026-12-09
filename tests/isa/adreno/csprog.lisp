;;;; csprog.lisp - the compute program the raw dispatch runs (compute.lisp's test and device run): word I of the storage buffer is 3 I + 7.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Encoded by ir3-encode-ct from Mesa's ir3 description when it expands, as turnip's own program for the same
;;;; shader encodes its instructions (tests/isa/adreno/compute.lisp checks five of ours against its words): full
;;;; registers, an immediate source "#mulitsrc-immed" (Mesa's spelling), a register source "#multisrc-gpr". Each
;;;; result waits three nops before it is read ((rpt2)nop), where turnip's scheduler packs them into (nopN) flags.
;;;; r48.x is a shared register: an ALU write to it reaches a later read only after (ss) (turnip's program syncs
;;;; there; nops alone gave every workgroup's first word, on the F8), so the program never writes it.
;;;;   r48.x  the workgroup's ID (SP_CS_WIE_CNTL_0);  r0.y  that times 64
;;;;   r0.x   the invocation's local ID, plus r0.y: the global ID I
;;;;   r0.y   2 I, then 3 I;  r0.w  3 I + 7, stored at element I of UAV 0 of bindless base 0

(in-package :isa.adreno)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun csp-sub (name &rest fields)
    "the value of sub-encoding leaf NAME with FIELDS, as ir3-encode finds it"
    (apply #'ir3-encode-ct (find-if (lambda (l) (and (string= (ir3-leaf-name l) name) (ir3-on-gen-p l (ir3-gen))))
                                    *ir3-all-leaves*)
           fields))
  (defun csp-gpr (r &optional (last 0)) (csp-sub "#multisrc-gpr" :src r :last last))
  (defun csp-imm (v) (csp-sub "#mulitsrc-immed" :immed v))
  (defun csp-wait () (ir3-encode-ct "nop" :repeat 2))
  (defun csp-store ()
    "stib.b.untyped.1d.u32.1.imm.base0 r0.w, r0.x, 0: r0.w at element r0.x of UAV 0 of bindless base 0"
    (ir3-encode-ct "stib.b" :type 3 :src1 3 :src2 0 :bindless 1 :base 0 :uav 0))
  (defun csp-program ()
    "the program's 64-bit words"
    (list (ir3-encode-ct "shl.b" :full 1 :dst 1 :src1 (csp-gpr #xc0) :src2 (csp-imm 6))
          (csp-wait)
          (ir3-encode-ct "add.u" :full 1 :dst 0 :src1 (csp-gpr 1) :src2 (csp-gpr 0))
          (csp-wait)
          (ir3-encode-ct "shl.b" :full 1 :dst 1 :src1 (csp-gpr 0) :src2 (csp-imm 1))
          (csp-wait)
          (ir3-encode-ct "add.u" :full 1 :dst 1 :src1 (csp-gpr 1) :src2 (csp-gpr 0))
          (csp-wait)
          (ir3-encode-ct "add.u" :full 1 :dst 3 :src1 (csp-gpr 1) :src2 (csp-imm 7))
          (csp-wait)
          (csp-store)
          (ir3-encode-ct "end"))))

(defconstant +csp-instructions+ 64 "the program's instructions with its nops: two 32s, as turnip's size")

(defmacro csp-write (m off)
  "the program at byte OFF of map M, padded with nops -> its instructions"
  (let ((words (csp-program)))
    `(progn ,@(loop for w in words for i from 0
                    collect `(host-adreno-map-write32 ,m (+ ,off ,(* 8 i)) ,(ldb (byte 32 0) w))
                    collect `(host-adreno-map-write32 ,m (+ ,off ,(+ 4 (* 8 i))) ,(ldb (byte 32 32) w)))
            (loop for i from ,(length words) below +csp-instructions+
                  do (host-adreno-map-write32 ,m (+ ,off (* 8 i)) 0)
                     (host-adreno-map-write32 ,m (+ ,off (* 8 i) 4) 0))
            +csp-instructions+)))
