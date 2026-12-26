;;;; cfv2.lisp - the 680x0/ColdFire model cfv2: Freescale ColdFire V2 (ISA_A / ISA_A+, MCF5206 / MCF5208).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [CFPRM] (Freescale ColdFire Family Programmer's Reference Manual, Rev. 3):
;;;; ISA_A / ISA_A+ 32-bit ColdFire V2 core (MCF5206 / MCF5206e / MCF5208 class),
;;;; optional MAC unit, hardware divide (DIVS/DIVU/REMS/REMU), self-aligning
;;;; 4-word Format 4..7 exception frames, VBR/CACR/ACR0..1/RAMBAR0/ROMBAR0/MBAR
;;;; control registers, no FPU, no MMU.
;;;; The properties and features are model.lisp's.

(in-package :isa.m68k)

(defmodel cfv2 :family m68k
  :doc "Freescale ColdFire V2 (ISA_A / ISA_A+, MAC, HWDIV: MCF5206 / MCF5208)"
  :level 2
  :addr-bits 32
  :frames :coldfire
  :sr-mask #xA71F
  :fpu nil
  :mmu nil
  :cacr-mask #xFFFFFFFF
  :features (:coldfire :cf-isa-a :cf-isa-aplus :cf-mac :vbr :scaled :hwdiv))
(defisa cfv2 :width 32 :endian :big :state m68k :doc "ColdFire V2 (ISA_A / ISA_A+, MCF5206 / MCF5208)")
