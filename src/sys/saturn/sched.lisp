;;;; sched.lisp - Saturn dual SH-2 state, 28.63636 MHz clock, memory layout and scanline timing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.saturn)

(defconstant +cpu-hz+ 28636360)         ; 28.63636 MHz NTSC SH-2 clock
(defconstant +lines-per-frame+ 263)     ; NTSC 263 scanlines (0..223 active, 224..262 VBlank)
(defconstant +vblank-start+ 224)
(defconstant +line-cycles+ 1816)        ; ~477,608 cycles per 59.94 Hz frame

;; Guest memory backing windows (all disjoint inside the flat 32-bit guest memory space)
(defconstant +bios-base+  #x00000000)   ; 512 KiB Boot ROM
(defconstant +bios-size+  #x00080000)
(defconstant +bup-ram+    #x00180000)   ; 64 KiB Backup RAM window
(defconstant +wraml-base+ #x00200000)   ; 1 MiB Low Work RAM
(defconstant +wraml-size+ #x00100000)
(defconstant +scsp-ram+   #x05A00000)   ; 512 KiB SCSP Sound RAM
(defconstant +vdp1-vram+    #x05C00000) ; 512 KiB VDP1 VRAM
(defconstant +vdp1-fb+      #x05C80000) ; 256 KiB VDP1 Draw Framebuffer (SH-2 05C80000h)
(defconstant +vdp1-fb-disp+ #x05CC0000) ; 256 KiB VDP1 Display Framebuffer (VDP2 scanout)
(defconstant +vdp2-vram+  #x05E00000)   ; 512 KiB VDP2 VRAM
(defconstant +vdp2-cram+  #x05F00000)   ; 4 KiB VDP2 CRAM
(defconstant +wramh-base+ #x06000000)   ; 1 MiB High Work RAM
(defconstant +wramh-size+ #x00100000)
(defconstant +cache-ram0+ #x07000000)   ; 4 KiB Master SH-2 cache-as-RAM
(defconstant +cache-ram1+ #x07001000)   ; 4 KiB Slave SH-2 cache-as-RAM
(defconstant +cdb-buf+    #x07010000)   ; 512 KiB CD Block 200-sector buffer + transfer staging
(defconstant +stage-base+ #x08000000)   ; Loader staging buffer
;; what no :ram or :rom line of the buses has, and what the files fill of the shared staging area on a host that has RAM for a
;; part alone (src/core/guestram.lisp)
(own-memory (+vdp1-fb-disp+ #x40000) (+cdb-buf+ #x80000) (+stage-base+ #x200000))
(own-staging #x00800000)

;; Dual SH-2 processors
(declaim (type sh *msh2* *ssh2*)
         (type u8 *active-sh2* *ssh2-on* *saturn-stop* *frame-done*)
         (type u32 *scanline* *cpi*)
         (type u64 *insns* *sh2-insns* *frames* *frame-limit* *insn-limit*))
(defvar *msh2* (make-sh))
(defvar *ssh2* (make-sh))
(defparameter *active-sh2* 0)           ; 0: Master SH-2, 1: Slave SH-2
(defparameter *ssh2-on* 0)              ; 0: Slave halted, 1: Slave running (SMPC SSHON)
(defparameter *scanline* 0)
(defparameter *cpi* 2)
(defparameter *insns* 0)
(defparameter *sh2-insns* 0)            ; total Master + Slave SH-2 instructions (for rec-summary)
(defparameter *frames* 0)
(defparameter *frame-limit* 0)
(defparameter *insn-limit* 0)
(defparameter *saturn-stop* 0)          ; 0: running, 1: limit, 2: fault
(defparameter *frame-done* 0)

(defun saturn-clock-usec ()
  (floor (* *now* 1000000) +cpu-hz+))

;; Watch 4-byte words across 1 MiB High Work RAM (cached 06xxxxxx and cache-through 26xxxxxx views)
(define-code-watch :base #x06000000 :bytes #x00100000 :line-shift 2 :views (0 #x20000000))

(defun sat-note-wramh-write (off)
  "Queue the 4-byte High Work RAM line at OFF if it holds translated SH-2 code."
  (declare (type u32 off))
  (code-line-check (+ #x06000000 (logand off #x000FFFFF)))
  nil)

(defconstant ev-scanline 0)
(define-event-slots ev-count 1 run-event)
