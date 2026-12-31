;;;; calltrap.lisp - which trap conditions may be tested before the instruction's call (gen.lisp, CALL-AFTER-TRAP-P)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Before it only where they read nothing that the call leaves: its result, a slot or a register file that it writes.
;;;; An atomic access has a keyword for its name and is no declared call.
(in-package :core)
(defcall calltrap-gpr (cpu isa.spu::spu) ((v u32)) u32
  (:memory nil :channels nil :blocking nil :registers (:read nil :write (gpr)) :flags nil :end-block nil
   :doc "Declares the general registers.")
  v)
(defcall calltrap-none (cpu isa.spu::spu) ((v u32)) u32
  (:memory nil :channels nil :blocking nil :registers (:read (gpr) :write nil) :flags nil :end-block nil
   :doc "Reads the general registers and leaves its result alone.")
  v)
(in-package :rec)
(defun asked (what call trap)
  (format t "~A: ~:[after the call~;before it~]~%" what
          (call-after-trap-p (list (cons (list :call call) nil) (cons '(:gpr isa.spu::rt) '(:leaf :call-result)) (cons '(:trap) trap)))))
(let* ((slot (first (call-writes-slots (find-call 'isa.spu::spu-chan-write t))))
       (reg '(:op :any :i64 nil (:leaf (:reg isa.spu::ra)))) (res '(:op :any :i64 nil (:leaf :call-result))))
  (format t "the channel write's call leaves a slot: ~:[no~;yes~]~%" slot)
  (asked "a trap that reads that slot" 'isa.spu::spu-chan-write (list :op :any :i64 nil (list :leaf (list :slot slot))))
  (asked "one that reads a register beside that call" 'isa.spu::spu-chan-write reg)
  (asked "one that reads the general registers, which the call writes" 'core::calltrap-gpr reg)
  (asked "the same where the call only reads them" 'core::calltrap-none reg)
  (asked "one that reads the result" 'core::calltrap-none res)
  (asked "an atomic access" :cas-mem reg)
  (format t "a call with no trap: ~:[as it was~;before it~]~%" (call-after-trap-p (list (list (list :call 'core::calltrap-none))))))
