;;;; broadway.lisp - the PowerPC model of IBM's Broadway, the Wii's CPU (a PowerPC 750CL).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A 32-bit big-endian PowerPC 750CL (Gekko's successor, gekko.lisp): 32-bit
;;;; registers (:xlen 32, no :ppc64, no :vmx, no :fsqrt), 32-byte cache line
;;;; and reservation granule, operating environment (:oea, oea.lisp), mcrxr
;;;; (:ppc32), paired singles and GQR quantization with locked L1 cache
;;;; (:paired-singles, ps.lisp), and 750 undefined-result choices
;;;; (g750-choice, util.lisp).
;;;;
;;;; Over Gekko, Broadway adds the 750CL's secondary BAT registers (:high-bats:
;;;; IBAT4-7 at SPR 560-567, DBAT4-7 at SPR 568-575, gated by HID4[SBE], bit 6
;;;; MSB-0 / bit 25 LSB-0 of SPR 1011; [DOLPHIN] Gekko.h, MMU.cpp UpdateBATs).
;;;; Its PVR reads #x00087102 (IBM PowerPC 750CL / Broadway retail rev 2.1,
;;;; [DOLPHIN] PowerPC.cpp), its core clock is 729 MHz, and its timebase ticks
;;;; at 60.75 MHz (729 MHz / 12 = 243 MHz bus / 4, [DOLPHIN] SystemTimers.h
;;;; TIMER_RATIO and SystemTimers.cpp).

(in-package :isa.ppc)

(defmodel broadway :family ppc :isa ppu
  :doc "IBM Broadway (Wii): a 32-bit PowerPC 750CL with paired singles and 8 IBAT/8 DBAT"
  :endian :big
  :xlen 32
  :features (:oea :ppc32 :paired-singles :high-bats)
  :pvr #x00087102
  :cache-line 32
  :reservation 32
  :clock-hz 729000000
  :timebase-hz 60750000
  :cores 1)
