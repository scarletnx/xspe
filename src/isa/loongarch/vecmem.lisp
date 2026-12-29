;;;; vecmem.lisp - LSX and LASX loads and stores.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Sources: vec.lisp's header. A 256-bit access is two of 128 bits, the low
;;;; half first; a load reads both before it writes the register, and in a
;;;; system build a store translates both before it stores (LA-PROBE-STORE).

(in-package :isa.loongarch)

(defmacro la-vload (ea) `(set-reg vr vd (mem 128 ,ea)))
(defmacro la-vstore (ea) `(set-mem 128 ,ea (reg vr vd)))
(defmacro la-xvload (ea)
  `(let ((ea ,ea))
     (la-set-xr vd (mem 128 ea) (mem 128 (la-addr (+ ea 16))))))
(defmacro la-xvstore (ea)
  `(let ((ea ,ea))
     (la-sys-case (progn (la-probe-store cpu ea) (la-exc-exit)
                         (la-probe-store cpu (logand (wrap 64 (+ ea 31)) #xFFFFFFFFFFFFF000)) (la-exc-exit))
                  nil)
     (set-mem 128 ea (reg vr vd))
     (set-mem 128 (la-addr (+ ea 16)) (reg xrh vd))))

(defmacro la-ea-imm () `(la-addr (+ (la-reg-u rj) imm)))
(defmacro la-ea-reg () `(la-addr (+ (la-reg-u rj) (la-reg-u rk))))

(defla vld (:doc "Vector Load") (la-vload (la-ea-imm)))
(defla vst (:doc "Vector Store") (la-vstore (la-ea-imm)))
(defla vldx (:doc "Vector Load Indexed") (la-vload (la-ea-reg)))
(defla vstx (:doc "Vector Store Indexed") (la-vstore (la-ea-reg)))
(defla xvld (:doc "Vector Load") (la-xvload (la-ea-imm)))
(defla xvst (:doc "Vector Store") (la-xvstore (la-ea-imm)))
(defla xvldx (:doc "Vector Load Indexed") (la-xvload (la-ea-reg)))
(defla xvstx (:doc "Vector Store Indexed") (la-xvstore (la-ea-reg)))

;; the immediates are in elements: gen/opcodes.lisp's :shl makes them bytes
(defmacro def-la-vmem-lanes ()
  `(progn
     ,@(loop for (suffix w) in (la-lane-set :bhwd)
             collect `(defla ,(la-vec-symbol "VLDREPL" suffix) (:doc "Load an Element and Replicate It")
                        (set-reg vr vd (vsplat ,w (mem ,w (la-ea-imm)))))
             collect `(defla ,(la-vec-symbol "XVLDREPL" suffix) (:doc "Load an Element and Replicate It")
                        (let ((v (vsplat ,w (mem ,w (la-ea-imm)))))
                          (la-set-xr vd v v)))
             collect `(defla ,(la-vec-symbol "VSTELM" suffix) (:doc "Store an Element")
                        (set-mem ,w (la-ea-imm) (la-u ,w (reg vr vd) imm2)))
             collect `(defla ,(la-vec-symbol "XVSTELM" suffix) (:doc "Store an Element")
                        (set-mem ,w (la-ea-imm) (la-xr-lane ,w vd imm2))))))
(def-la-vmem-lanes)
