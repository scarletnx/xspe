;;;; pdp1160.lisp - the PDP-11 model pdp1160: the PDP-11/60 (KD11-K) with FP11-E microcode and WCS instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [PDP11AH] Appendix B, [SIMH] pdp11_cpumod.h (11/60): kernel and user
;;;; mode, the 18-bit MMU without I/D spaces, supervisor mode or MMR3; the
;;;; fixed stack limit (400); the EIS, MTPS and MFPS, standard FP11-E
;;;; floating point microcode, and the PDP-11/60 microcode instructions
;;;; (LDUB, MED, XFC, cis.lisp).
;;;; The properties and features are model.lisp's.

(in-package :isa.pdp11)

(defmodel pdp1160 :family pdp11
  :doc "the PDP-11/60 (KD11-K): KT11-D MMU, FP11-E, microcode instructions"
  :modes :ku
  :psw-mask #o170377
  :mmu :kt11d
  :par-mask #o7777 :pdr-mask #o77516 :mmr0-mask #o160557 :mmr3-mask 0
  :stack-limit :fixed
  :jmp-reg-vector #o10
  :fpu :fp11 :fp-option :fp11e
  :mfpt nil
  :exts (:basic :leis :eis :mxps :fpp :ucode)
  :features (:odd-trap :mxpy :rti-trace :ucode))
(defisa pdp1160 :width 16 :endian :little :state pdp11 :doc "PDP-11, the model pdp1160")
