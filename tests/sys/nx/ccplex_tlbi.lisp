;;;; ccplex_tlbi.lisp - a TLBI ...IS of one core of the CCPLEX reaches the others, a sleeping one too; a local TLBI does not.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Four cores with one table (EL1, Secure, 4 KiB granule). VA C000_0000h is a 2 MiB block, first at page A, and
;;;; each core reads it, so each has it in its TLB. Then core 0 moves the block to page B and does a TLBI:
;;;;   cores 1 and 3  sleep in WFE, their turns skipped (CCPLEX-SAME-P), and read again after core 0's SEV;
;;;;   core 2         reads the block in a loop all the time.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +car+ #x60006000)
(defconstant +flow+ #x60007000)
(defconstant +sb+ #x6000C000)
(defconstant +pmc+ #x7000E400)
(defconstant +tzram+ #x7C010000)
(defconstant +l1+ #x80000000)
(defconstant +box+ #x80001000)          ; what the test tells core 0
(defconstant +l2+ #x80003000)
(defconstant +page-a+ #x80200000)
(defconstant +page-b+ #x80400000)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun w64 (pa v)
  (w32 pa (logand v +all+))
  (w32 (+ pa 4) (logand (ash v -32) +all+)))

(defparameter *prog*
  '(;; EL3, each core: SCR_EL3 RW, to EL1h at 7C010028h
    #xD2808000 #xD51E1100               ; movz x0, #0x400; msr scr_el3, x0
    #xD28078A0 #xD51E4000               ; movz x0, #0x3C5; msr spsr_el3, x0
    #xD2800500 #xF2AF8020 #xD51E4020    ; movz x0, #0x28; movk x0, #0x7C01, lsl #16; msr elr_el3, x0
    #xD5033FDF #xD69F03E0 #xD503201F    ; isb; eret; nop
    ;; EL1: the MMU on
    #xD29FE001 #xD518A201               ; movz x1, #0xFF00; msr mair_el1, x1
    #xD2800322 #xD5182042               ; movz x2, #0x19; msr tcr_el1, x2 (T0SZ 25)
    #xD2B00003 #xD5182003               ; movz x3, #0x8000, lsl #16; msr ttbr0_el1, x3
    #xD5381004 #xD2800025 #xAA050084    ; mrs x4, sctlr_el1; movz x5, #1; orr x4, x4, x5
    #xD5181004 #xD5033FDF               ; msr sctlr_el1, x4; isb
    #xD2B80014                          ; movz x20, #0xC000, lsl #16: the block
    #xD282000F #xF2B0000F               ; movz x15, #0x1000; movk x15, #0x8000, lsl #16: +BOX+
    #xD53800A0 #x92400400               ; mrs x0, mpidr_el1; and x0, x0, #3
    #xB4000160 #x360000E0               ; cbz x0, core0 (+11); tbz w0, #0, core2 (+7)
    ;; cores 1 and 3 (word 28)
    #xB9400288 #xD50320BF               ; ldr w8, [x20]; sevl
    #xD503205F #xD503205F               ; wfe (the event taken); wfe (sleeps)
    #xB9400289 #x14000000               ; ldr w9, [x20]; b .
    ;; core 2 (word 34)
    #xB9400288 #xB9400289 #x17FFFFFF    ; ldr w8, [x20]; ldr w9, [x20]; b back one
    ;; core 0 (word 37): waits for +BOX+, moves the block, the TLBI (word 45), reads; waits for +BOX+ + 4, SEV
    #xB9400288                          ; ldr w8, [x20]
    #xB94001ED #x34FFFFED               ; ldr w13, [x15]; cbz w13, back one
    #xF94005EB #xF94009EC #xF9400DEE    ; ldr x11, [x15, #8]; ldr x12, [x15, #16]; ldr x14, [x15, #24]
    #xF900018B #xD5033B9F               ; str x11, [x12]; dsb ish
    #xD503201F                          ; (the TLBI)
    #xD5033B9F #xD5033FDF #xB9400289    ; dsb ish; isb; ldr w9, [x20]
    #xB94005ED #x34FFFFED               ; ldr w13, [x15, #4]; cbz w13, back one
    #xD503209F #x14000000))             ; sev; b .

(defun x-of (n r) (aref (a64-x (aref *ccplex* n)) r))
(defun steps (k) (dotimes (i k) (ccplex-step)))

(defun setup (tlbi)
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  (dotimes (n 4) (dotimes (r 31) (setf (aref (a64-x (aref *ccplex* n)) r) 0)))
  (w64 (+ +l1+ 8) #x40000405)           ; 4000_0000h: TZRAM, a 1 GiB block (Normal, AF)
  (w64 (+ +l1+ 16) #x80000405)          ; 8000_0000h: DRAM, the same
  (w64 (+ +l1+ 24) (logior +l2+ 3))     ; C000_0000h: the level 2 table
  (w64 +l2+ (logior +page-a+ #xC05))    ; nG: ASID 0's, so that a TLBI of that ASID takes it
  (w32 +page-a+ #xAAAAAAAA)
  (w32 +page-b+ #xBBBBBBBB)
  (w32 +box+ 0)
  (w32 (+ +box+ 4) 0)
  (w64 (+ +box+ 8) (logior +page-b+ #xC05))
  (w64 (+ +box+ 16) +l2+)
  (w64 (+ +box+ 24) #xC0000)            ; the TLBI's operand: VA >> 12, ASID 0
  (loop for insn in *prog* for i from 0 do (w32 (+ +tzram+ (* i 4)) insn))
  (w32 (+ +tzram+ (* 45 4)) tlbi)
  (dolist (p '(0 15 14 9 10 11)) (w32 (+ +pmc+ #x30) (logior #x100 p)))
  (w32 (+ +flow+ #x040) 1)              ; FLOW_CTLR_RAM_REPAIR
  (w32 (+ +sb+ #x230) +tzram+)          ; SB_AA64_RESET_LOW
  (w32 (+ +sb+ #x234) 0)                ; SB_AA64_RESET_HIGH
  (w32 (+ +car+ #x454) (logior #xF (ash #xF 16) (ash 1 29))))

(defun run-tlbi (name tlbi others)
  "the program with TLBI in it: core 0 reads page B after it, and each other core page OTHERS"
  (format t "~A~%" name)
  (setup tlbi)
  (steps 60)
  (check "  each core read page A"
         (loop for n below 4 collect (x-of n 8)) '(#xAAAAAAAA #xAAAAAAAA #xAAAAAAAA #xAAAAAAAA))
  (check "  cores 1 and 3 sleep, their turns skipped"
         (list (a64-wait (aref *ccplex* 1)) (a64-wait (aref *ccplex* 3)) (logand *ccplex-core-valid* #xA))
         '(2 2 #xA))
  (w32 +box+ 1)
  (steps 30)
  (check "  after it: core 0 reads page B" (x-of 0 9) #xBBBBBBBB)
  (check "  core 2, at work" (x-of 2 9) others)
  (check "  cores 1 and 3 still sleep" (list (a64-wait (aref *ccplex* 1)) (a64-wait (aref *ccplex* 3))) '(2 2))
  (w32 (+ +box+ 4) 1)
  (steps 20)
  (check "  cores 1 and 3, woken" (list (x-of 1 9) (x-of 3 9)) (list others others))
  (check "  no exception" (loop for n below 4 collect (list (a64-el (aref *ccplex* n)) (a64-exc (aref *ccplex* n))))
         '((1 0) (1 0) (1 0) (1 0))))

(run-tlbi "tlbi vmalle1is" #xD508831F #xBBBBBBBB)
(run-tlbi "tlbi vae1is, x14" #xD508832E #xBBBBBBBB)
(run-tlbi "tlbi aside1is, x14" #xD508834E #xBBBBBBBB)
(run-tlbi "tlbi vaale1is, x14" #xD50883EE #xBBBBBBBB)
;; the control: the other cores keep what they had, so the reads above are the broadcast's work
(run-tlbi "tlbi vmalle1, this core's alone" #xD508871F #xAAAAAAAA)
(format t "nx_ccplex_tlbi: all passed~%")
