;;;; state.lisp - Sharp SM8500 / SM8521 architectural state: PS0/PS1/SYS/SP/PC, IRQs, flags.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Sharp SM8500 8-bit big-endian CPU [MAME src/devices/cpu/sm8500/sm8500.cpp]:
;;;;   - 64 KiB address space (0000h-FFFFh), big-endian 16-bit values & vectors
;;;;   - Working register file R0-R15 / RR0-RR14 mapped in internal RAM page 0
;;;;     at base (PS0 & F8h) [MAME]
;;;;   - 16-bit Stack Pointer SP (or 8-bit SPL in internal RAM when SYS.6 = 1)
;;;;   - PS0: bits 7:3 Register Bank Pointer (RBP), bits 2:0 interrupt priority
;;;;   - PS1: Flags C(7) Z(6) S(5) V(4) D(3) H(2) B(1) I(0)
;;;;   - SYS: System control (bit 6 = 8-bit SP mode)
;;;;   - IE0/IE1 & IR0/IR1: Interrupt enable and request masks

(in-package :isa.sm8500)

(defisa sm8500 :width 8 :endian :big :state sm8500
  :doc "Sharp SM8500 / SM8521 8-bit microcontroller CPU [MAME]")

(defstruct (sm8500 (:conc-name sm8500-))
  (pc 0 :type u16)
  (npc 0 :type u16)
  (sp 0 :type u16)
  (ps0 0 :type u8)
  (ps1 0 :type u8)
  (sys 0 :type u8)
  (ie0 0 :type u8)
  (ie1 0 :type u8)
  (ir0 0 :type u8)
  (ir1 0 :type u8)
  (halt 0 :type u8)
  (dm 0 :type u8)
  (cycles 0 :type u64)
  (exc 0 :type u8)
  (refused 0 :type u8))

;; PS1 flag bits (MSB to LSB: C Z S V D H B I) [MAME sm8500.h]
(defconstant +flag-c+ #x80)
(defconstant +flag-z+ #x40)
(defconstant +flag-s+ #x20)
(defconstant +flag-v+ #x10)
(defconstant +flag-d+ #x08)
(defconstant +flag-h+ #x04)
(defconstant +flag-b+ #x02)
(defconstant +flag-i+ #x01)

(defconstant +halt-run+  0)
(defconstant +halt-halt+ 1)
(defconstant +halt-stop+ 2)

;; Reset vector at 0000h-0001h (big-endian) *(unverified: SM8521 boots from 0000h/1000h vector table [MAME])*
(defconstant +vec-reset+ #x0000)

(defconstant +exc-refused+ 1)

(defregs sm8500
  (sp  :width 16)
  (ps0 :width 8 :fields ((imask 0 3) (rbp 3 5)))
  (ps1 :width 8 :role :flags :codes (cf zf sf vf df hf bf)
       :fields ((iflag 0) (bf 1) (hf 2) (df 3) (vf 4) (sf 5) (zf 6) (cf 7)))
  (sys :width 8 :fields ((sp8 6))))

(defexceptions sm8500 :place (sm8500-exc cpu)
  :kinds ((:illegal +exc-refused+)
          (:not-described +exc-refused+)))

(defcontrol sm8500
  :pc (sm8500-pc cpu) :npc (sm8500-npc cpu)
  :addr-width 16 :insn-bytes 1 :rel-base :pc)

(defmem sm8500 :order :be :addr-width 16 :bus sm8500-bus)
