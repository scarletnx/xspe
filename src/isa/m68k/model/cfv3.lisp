;;;; cfv3.lisp - the 680x0/ColdFire model cfv3: Freescale ColdFire V3 (ISA_A+ / EMAC, MCF5307 / MCF5329).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [CFPRM]: ISA_A+ 32-bit ColdFire V3 core (MCF5307 / MCF5329 class) with
;;;; BITREV/BYTEREV/FF1/STRLDSR, Enhanced MAC (4 accumulators ACC0..ACC3 +
;;;; ACCext01/ACCext23 + MOVCLR), HWDIV, self-aligning Format 4..7 frames,
;;;; VBR/CACR/ACR0..1/RAMBAR0/ROMBAR0/MBAR, no FPU, no MMU.
;;;; The properties and features are model.lisp's.

(in-package :isa.m68k)

(defmodel cfv3 :family m68k
  :doc "Freescale ColdFire V3 (ISA_A+ / EMAC, HWDIV: MCF5307 / MCF5329)"
  :level 2
  :addr-bits 32
  :frames :coldfire
  :sr-mask #xA71F
  :fpu nil
  :mmu nil
  :cacr-mask #xFFFFFFFF
  :features (:coldfire :cf-isa-a :cf-isa-aplus :cf-mac :cf-emac :vbr :scaled :hwdiv))
(defisa cfv3 :width 32 :endian :big :state m68k :doc "ColdFire V3 (ISA_A+ / EMAC, MCF5307 / MCF5329)")
