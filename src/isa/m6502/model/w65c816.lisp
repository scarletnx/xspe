;;;; w65c816.lisp - the WDC W65C816S: 8/16-bit 6502 with 24-bit addresses, native and emulation modes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [W65C816S]: 16-bit A (C = B:A), X, Y, S and direct page D; 8-bit
;;;; program bank PBR (K) and data bank DBR (B); emulation mode (E = 1)
;;;; and native mode (E = 0) with M and X register-width flags; 24-bit
;;;; address bus, long/stack-relative/indirect-long addressing, block moves
;;;; (MVN, MVP), WAI and STP. Bus cycles checked against [SST65816].

(in-package :isa.m6502)

(defm6502 w65c816
  :doc "WDC W65C816S: 8/16-bit 6502 with 24-bit addresses, native and emulation modes"
  :features (:c816 :decimal :wai-stp)
  :insn-bits 32 :rwidth 16)
