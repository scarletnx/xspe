;;;; state.lisp - DEX method frame, code units and resolved data [DEX039].
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.dex)

;; The longest instruction is five consecutive 16-bit code units.
(defisa dex :width 80 :endian :little :state dex :doc "Android Dalvik DEX 039")
(defstruct dex
  (pc 0 :type u32) (npc 0 :type u32) (exc 0 :type u8)
  (limit 0 :type u32)
  (code (make-array 65536 :element-type 'u16 :initial-element 0) :type (simple-array u16 (65536)))
  (v (make-array 65536 :element-type 'u32 :initial-element 0) :type (simple-array u32 (65536)))
  (result 0 :type u64) (exception 0 :type u32)
  ;; The embedding resolves pool indices and dispatches calls.
  (pool-index 0 :type u32) (proto 0 :type u16) (argc 0 :type u8)
  (argv (make-array 256 :element-type 'u32 :initial-element 0) :type (simple-array u32 (256)))
  ;; Handle zero is null. A heap header holds the type, length and lock depth.
  (heap (make-array 16384 :element-type 'u64 :initial-element 0) :type (simple-array u64 (16384)))
  (free 1 :type u32)
  (statics (make-array 65536 :element-type 'u64 :initial-element 0) :type (simple-array u64 (65536)))
  (offsets (make-array 65536 :element-type 'u16 :initial-element 0) :type (simple-array u16 (65536)))
  (sizes (make-array 65536 :element-type 'u16 :initial-element 0) :type (simple-array u16 (65536)))
  (parents (make-array 65536 :element-type 'u32 :initial-element 0) :type (simple-array u32 (65536))))

(defregs dex
  (v :count 65536 :width 32 :role :gpr :slot dex-v)
  (result :width 64 :slot dex-result)
  (exception :width 32 :slot dex-exception))
(defcontrol dex :pc (dex-pc cpu) :npc (dex-npc cpu) :addr-width 32 :insn-bytes :variable :rel-base :pc)
(defexceptions dex :place (dex-exc cpu)
  :kinds ((:illegal 1) (:truncated 2) (:arithmetic 3) (:null 4) (:bounds 5)
          (:negative-size 6) (:heap 7) (:cast 8) (:monitor 9) (:payload 10)
          (:return 11) (:throw 12) (:invoke 13) (:resolve 14) (:instance 15)))

;; A pair may start on an odd register and overlap its source by one.
(defmacro dex-pair (i)
  `(logior (reg v ,i) (ash (reg v (1+ ,i)) 32)))

(defmacro dex-set (i expr wide)
  (if wide
      `(let ((bits (wrap 64 ,expr)))
         (set-reg v ,i (wrap 32 bits))
         (set-reg v (1+ ,i) (wrap 32 (ash bits -32))))
      `(set-reg v ,i (wrap 32 ,expr))))
