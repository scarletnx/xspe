;;;; state.lisp - General Instrument CP1610 16-bit microprocessor architectural state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; General Instrument CP1610 (CP1600 family) ([GI-CP1600], [MAME]):
;;;;   - R0..R7: eight 16-bit registers:
;;;;       R0..R3: general-purpose data registers (also shift/rotate & GSWD targets)
;;;;       R4..R5: auto-increment indirect registers (post-incremented on indirect access)
;;;;       R6:     upward-growing stack pointer (post-inc on MVO@/PSHR, pre-dec on MVI@/PULR)
;;;;       R7:     16-bit word-addressed program counter (indirect via R7 = immediate mode)
;;;;   - Flags (8-bit):
;;;;       bit 7 (80h): S (Sign)
;;;;       bit 6 (40h): Z (Zero)
;;;;       bit 5 (20h): O (Overflow)
;;;;       bit 4 (10h): C (Carry; 1 = no borrow on SUB/CMP)
;;;;       bit 3 (08h): I (Interrupt Enable; EIS=1, DIS=0)
;;;;       bit 2 (04h): D (SDBD Set Double Byte Data prefix active for next instruction)
;;;;       bit 1 (02h): INTRM non-interruptible instruction inhibit latch
;;;;   - Reset PC: 1000h; maskable interrupt vector (INTRM): 1004h.

(in-package :isa.cp1610)

(defisa cp1610 :width 10 :endian :big :state cp1610
  :doc "the General Instrument CP1610 16-bit microprocessor (10-bit decles)")

(defstruct (cp1610 (:conc-name cp1610-))
  (r (make-array 8 :element-type 'u16 :initial-element 0)
     :type (simple-array u16 (8)))
  (pc #x1000 :type u16)
  (npc #x1000 :type u16)
  (flags 0 :type u8)
  (halt 0 :type u8)
  (irq 0 :type u8)
  (irq-vec #x1004 :type u16)
  (cycles 0 :type u64)
  (exc 0 :type u8)
  (refused 0 :type u16))

;;; Status / control flag bit masks ([GI-CP1600], [MAME])
(defconstant +flag-s+     #x80)         ; Sign
(defconstant +flag-z+     #x40)         ; Zero
(defconstant +flag-o+     #x20)         ; Overflow
(defconstant +flag-c+     #x10)         ; Carry (1 = no borrow on SUB/CMP)
(defconstant +flag-i+     #x08)         ; Interrupt Enable (EIS / DIS)
(defconstant +flag-d+     #x04)         ; SDBD Double Byte Data prefix active
(defconstant +flag-intrm+ #x02)         ; Non-interruptible instruction inhibit

(defconstant +exc-none+    0)
(defconstant +exc-refused+ 1)

(defregs cp1610
  (gpr :count 8 :width 16 :role :gpr :slot cp1610-r)
  (flags :width 8 :role :flags :codes (c o z s)
         :fields ((intrm 1) (d 2) (i 3) (c 4) (o 5) (z 6) (s 7))))

(defexceptions cp1610 :place (cp1610-exc cpu)
  :kinds ((:not-described +exc-refused+))
  :interrupts ((:irq (and (/= (cp1610-irq cpu) 0)
                          (/= (logand (cp1610-flags cpu) +flag-i+) 0)
                          (= (logand (cp1610-flags cpu) (logior +flag-d+ +flag-intrm+)) 0)))))

(defcontrol cp1610 :pc (cp1610-pc cpu) :npc (cp1610-npc cpu)
  :addr-width 16 :insn-bytes 1 :rel-base :pc)

(defmem cp1610 :order :be :addr-width 16 :bus cp1610-bus)
