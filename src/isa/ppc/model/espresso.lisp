;;;; espresso.lisp - the PowerPC model of IBM's Espresso, the Wii U's tri-core CPU (750CL-derived).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A 32-bit big-endian tri-core PowerPC 750CL-derived processor (:xlen 32,
;;;; :cores 3; no :ppc64, no :vmx, no :fsqrt): 32-byte cache line and
;;;; reservation granule, operating environment (:oea, oea.lisp), mcrxr
;;;; (:ppc32), paired singles and GQR quantization with locked L1 cache
;;;; (:paired-singles, ps.lisp), secondary BAT registers (:high-bats: IBAT4-7,
;;;; DBAT4-7 gated by HID4[SBE], SPR 1011), and 750 undefined-result choices
;;;; (g750-choice, util.lisp).
;;;;
;;;; Espresso-specific SPRs (:espresso, oea.lisp *(unverified: public WiiUBrew /
;;;; Decaf / Cemu facts, not pinned in docs/refs.md)*):
;;;;   - PVR (SPR 287): #x70010201 (retail Espresso)
;;;;   - UGQR0..7 (SPR 896..903), UHID2 (904), UWPAR (905), UDMAU (906),
;;;;     UDMAL (907): user-mode aliases of GQR0..7/HID2/WPAR/DMAU/DMAL
;;;;   - HID5 (SPR 944): Espresso hardware control register
;;;;   - PIR (SPR 1023): read-only Processor Identification Register (0, 1 or 2
;;;;     for the three cores, initialized by the machine)
;;;;   - UPIR (SPR 1007): user-mode read-only mirror of PIR
;;;;
;;;; Core clock: 1.243125 GHz (248.625 MHz bus * 5); timebase: 62.15625 MHz
;;;; (248.625 MHz bus / 4) *(unverified)*.

(in-package :isa.ppc)

(defmodel espresso :family ppc :isa ppu
  :doc "IBM Espresso (Wii U): tri-core 32-bit PowerPC 750CL-derived with paired singles, high BATs, HID5 and PIR"
  :endian :big
  :xlen 32
  :features (:oea :ppc32 :paired-singles :high-bats :espresso)
  :pvr #x70010201
  :cache-line 32
  :reservation 32
  :clock-hz 1243125000
  :timebase-hz 62156250
  :cores 3)
