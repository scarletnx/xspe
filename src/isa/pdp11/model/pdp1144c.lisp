;;;; pdp1144c.lisp - the PDP-11 model pdp1144c: the PDP-11/44 (KD11-Z) with KE44-A CIS and FP11-F.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [PDP11AH] Appendix B, [SIMH] pdp11_cpumod.h (11/44): kernel,
;;;; supervisor and user mode, two sets of R0-R5, the 22-bit MMU with I/D
;;;; spaces (no trap modes), the fixed stack limit (400), PIRQ, SPL, CSM,
;;;; MFPT (type 1), MTPS/MFPS, the FP11-F floating point processor, and
;;;; the KE44-A Commercial Instruction Set (CIS, cis.lisp).
;;;; The properties and features are model.lisp's.

(in-package :isa.pdp11)

(defmodel pdp1144c :family pdp11
  :doc "the PDP-11/44 (KD11-Z): 22-bit MMU, FP11-F, KE44-A CIS"
  :modes :ksu
  :psw-mask #o174377
  :mmu :kdj11
  :par-mask #o177777 :pdr-mask #o77516 :mmr0-mask #o160177 :mmr3-mask #o77
  :stack-limit :fixed
  :jmp-reg-vector #o10
  :fpu :fp11 :fp-option :fp11f
  :mfpt 1
  :exts (:basic :leis :csm :eis :mfpt :mxps :spl :fpp :cis)
  :features (:odd-trap :mxpy :halt-trap :regsets :pirq :rti-trace :cis))
(defisa pdp1144c :width 16 :endian :little :state pdp11 :doc "PDP-11, the model pdp1144c")
