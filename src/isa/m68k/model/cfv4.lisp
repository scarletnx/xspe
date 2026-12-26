;;;; cfv4.lisp - the 680x0/ColdFire model cfv4: Freescale ColdFire V4 (ISA_B / EMAC, MCF5407).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [CFPRM]: ISA_B 32-bit ColdFire V4 core (MCF5407 class) adding MVS/MVZ,
;;;; MOV3Q, SATS, INTTOUCH, 32-bit branch displacements, ACR0..ACR3, RAMBAR0..1,
;;;; Enhanced MAC (EMAC), HWDIV, and self-aligning Format 4..7 exception frames.
;;;; The properties and features are model.lisp's.

(in-package :isa.m68k)

(defmodel cfv4 :family m68k
  :doc "Freescale ColdFire V4 (ISA_B / EMAC, HWDIV: MCF5407)"
  :level 2
  :addr-bits 32
  :frames :coldfire
  :sr-mask #xB71F
  :fpu nil
  :mmu nil
  :cacr-mask #xFFFFFFFF
  :features (:coldfire :cf-isa-a :cf-isa-aplus :cf-isa-b :cf-mac :cf-emac :vbr :scaled :hwdiv))
(defisa cfv4 :width 32 :endian :big :state m68k :doc "ColdFire V4 (ISA_B / EMAC, MCF5407)")
