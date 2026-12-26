;;;; cfv4e.lisp - the 680x0/ColdFire model cfv4e: Freescale ColdFire V4e (ISA_B + EMAC + FPU + MMU, MCF5475 / MCF5485).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [CFPRM], [MCF5475RM]: ISA_B 32-bit ColdFire V4e core (MCF5475 / MCF5485 /
;;;; FireBee class) adding IEEE-754 double-precision FPU (FP0..FP7), paged MMU
;;;; (MMUBAR, ASID, ACR0..ACR3), Enhanced MAC (EMAC), MVS/MVZ/MOV3Q/SATS/INTTOUCH,
;;;; BITREV/BYTEREV/FF1, HWDIV, and self-aligning Format 4..7 exception frames.
;;;; The properties and features are model.lisp's.

(in-package :isa.m68k)

(defmodel cfv4e :family m68k
  :doc "Freescale ColdFire V4e (ISA_B + EMAC + FPU + MMU: MCF5475 / MCF5485)"
  :level 2
  :addr-bits 32
  :frames :coldfire
  :sr-mask #xB71F
  :fpu :cfv4e
  :mmu :cfv4e
  :cacr-mask #xFFFFFFFF
  :features (:coldfire :cf-isa-a :cf-isa-aplus :cf-isa-b :cf-mac :cf-emac :cf-fpu :cf-mmu :vbr :scaled :hwdiv))
(defisa cfv4e :width 32 :endian :big :state m68k :doc "ColdFire V4e (ISA_B + EMAC + FPU + MMU, MCF5475 / MCF5485)")
