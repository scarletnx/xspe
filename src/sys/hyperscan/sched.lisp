;;;; sched.lisp - Mattel HyperScan memory backing, clocks, globals, and event scheduler.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.hyperscan)

;;; ---- Flat guest memory backing regions (disjoint from lib stage-base #x60000000) ----

(defconstant +ram-backing+    #x00000000)    ; 16 MiB SDRAM backing (phys 00000000h..00FFFFFFh)
(defconstant +ram-size+       #x01000000)
(defconstant +sram-backing+   #x02000000)    ; 32 KiB internal SRAM backing (phys 09000000h)
(defconstant +sram-size+      #x00008000)
(defconstant +flash-backing+  #x03000000)    ; 8 MiB NOR Flash backing (phys 1F000000h)
(defconstant +flash-size+     #x00800000)
(defconstant +stage-cd-buf+   #x04000000)    ; 4 KiB scratch for ATAPI sector reads
(defconstant +stage-file-buf+ #x04010000)    ; up to 16 MiB host file staging buffer

(defconstant +reset-vec+      #xBF000000)    ; S+core7 KSEG1 NOR Flash reset vector [MAME]
(defconstant +irq-vec-base+   #x80000200)    ; default S+core7 IRQ vector base *(unverified)*
(defconstant +hle-code-base+  #x80090000)    ; default HYPER.EXE raw load address *(unverified)*
(defconstant +hle-stack-top+  #x80FE0000)    ; initial SP (r0) in HLE direct boot

;;; ---- Machine global state --------------------------------------------------

(declaim (type isa.score::score *cpu*)
         (type spg290-soc *soc*)
         (type u64 *insns* *cycles* *frames* *vblanks*
               *frame-limit* *insn-limit* *hash-every*
               *unmapped-reads* *unmapped-writes* *dma-xfers* *hle-calls*)
         (type u32 *scanline* *exit-code*)
         (type u8 *hs-stop* *frame-done* *frame-presented*))

(defparameter *cpu*             (isa.score::make-score))
(defparameter *soc*             (make-spg290-soc))
(defparameter *insns*           0)
(defparameter *cycles*          0)
(defparameter *frames*          0)
(defparameter *vblanks*         0)
(defparameter *scanline*        0)
(defparameter *frame-limit*     0)
(defparameter *insn-limit*      0)
(defparameter *hash-every*      0)
(defparameter *hs-stop*         0)           ; 0=go, 1=limit, 2=exit, 3=fault
(defparameter *frame-done*      0)
(defparameter *frame-presented* 0)
(defparameter *exit-code*       0)
(defparameter *unmapped-reads*  0)
(defparameter *unmapped-writes* 0)
(defparameter *dma-xfers*       0)
(defparameter *hle-calls*       0)

;;; ---- Event slots (src/lib/sched.lisp) --------------------------------------

(defconstant ev-scanline 0)
(defconstant ev-audio    1)
(defconstant ev-timer    2)
(define-event-slots ev-count 3 hs-run-event)

(defun hs-clock-usec ()
  "Virtual elapsed time in microseconds at 108 MHz S+core7 clock."
  (let ((hz (with-machine-model (hyperscanhw) (model-value :clock-hz))))
    (declare (type u32 hz))
    (floor (* *now* 1000000) hz)))
