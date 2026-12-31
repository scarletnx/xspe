;;;; dmac.lisp - tests of the DMAC in the machine: CPCOND0, which BC0T and BC0F test, D_STAT's two halves, and the
;;;; scratchpad's channels: fromSPR's destination chain, both channels' interleave mode, their address registers;
;;;; a chain taken up again in the middle of a tag; the VUs' memories as addresses; what is not modelled, said.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Through the registers the EE writes: the DMAC is enabled at boot, as the
;;;; console's kernel leaves it; CPCOND0 is 1 when every channel D_PCR's CPC
;;;; selects has its D_STAT CIS set ([EEUM] "D_PCR"; PCSX2's COP0.cpp), so a
;;;; program that starts a channel and loops on BC0F until it is done goes on
;;;; once the transfer ends. The interleave mode's cases and results are those of
;;;; [PS2AUTOTESTS] dma/spr/interleave: which quadwords go where, MADR and SADR
;;;; after them; what SADR and MADR keep of a write is from its dma/spr/normal.

(in-package :sys.ps2)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun cpcond0 () (isa.mips:mips-cpcond0 *ee*))

;; quadword Q of the scratchpad or of RAM at #x90000, for the channels 8 and 9
(defconstant +t-ram+ #x90000)
(defun spr-at (q) (+ +spr-flat+ (ash q 4)))
(defun ram-at (q) (+ +t-ram+ (ash q 4)))
(defun put-q (a lo hi) (ram-write64 a lo) (ram-write64 (+ a 8) hi))
(defun get-q (a) (list (qword-lo a) (qword-hi a)))
(defun fill-numbered (at base)
  "quadwords 0 to 31 at AT: BASE plus the quadword's number, and its complement"
  (dotimes (q 32) (put-q (funcall at q) (+ base q) (logxor (+ base q) #xFFFFFFFF))))
(defun numbers-at (at base n)
  "the numbers FILL-NUMBERED gave the first N quadwords at AT, nil for one that is not of BASE"
  (loop for q below n
        collect (let ((lo (qword-lo (funcall at q))) (hi (qword-hi (funcall at q))))
                  (and (<= base lo (+ base 31)) (= hi (logxor lo #xFFFFFFFF)) (- lo base)))))
(defun put-tag (q id qwc addr &optional (irq 0))
  (put-q (spr-at q) (logior qwc (ash id 28) (ash irq 31) (ash addr 32)) 0))
(defun spr-regs (ch)
  "channel CH's STR, CHCR's TAG, MADR from +T-RAM+, QWC, SADR"
  (let ((chcr (io-read32 (dma-ch-base ch))))
    (list (ldb (byte 1 8) chcr) (ldb (byte 16 16) chcr) (- (d-madr ch) +t-ram+) (d-qwc ch) (d-sadr ch))))
(defun spr-start (ch chcr madr qwc sadr)
  (io-write32 #x1000E010 (ash 1 ch))
  (io-write32 (+ (dma-ch-base ch) #x10) madr) (io-write32 (+ (dma-ch-base ch) #x20) qwc)
  (io-write32 (+ (dma-ch-base ch) #x80) sadr) (io-write32 (dma-ch-base ch) (logior chcr #x100)))

(defun dmac-chain-tests ()
  ;; two tags with data for two places, an end tag with one quadword more; what lies after it is not read
  (fill-numbered #'spr-at #x500) (fill-numbered #'ram-at #x900)
  (put-tag 4 1 2 (ram-at 10)) (put-tag 7 0 1 (ram-at 3)) (put-tag 9 7 1 (ram-at 20)) (put-tag 11 1 1 (ram-at 0))
  (spr-start 8 #x4 0 0 #x70000040)
  (check "destination chain: cnt's, cnts's and end's data at their ADDRs"
         (list (numbers-at #'ram-at #x500 24) (count nil (numbers-at #'ram-at #x900 24)))
         (list (loop for q below 24 collect (case q (10 5) (11 6) (3 8) (20 10))) 4))
  (check "... its registers: STR clear, TAG the end tag's, MADR and SADR after the last data" (spr-regs 8) '(0 #x7000 #x150 0 #xB0))
  (check "... its CIS" (logand (io-read32 #x1000E010) #x3FF) #x100)
  ;; an IRQ tag ends the chain after its data with TIE alone
  (dolist (tie '(1 0))
    (fill-numbered #'spr-at #x500) (fill-numbered #'ram-at #x900)
    (put-tag 0 1 1 (ram-at 1) 1) (put-tag 2 7 1 (ram-at 2))
    (spr-start 8 (logior #x4 (ash tie 7)) 0 0 0)
    (check (if (= tie 1) "an IRQ tag with TIE: its data, then the end" "without TIE: the chain goes on")
           (list (numbers-at #'ram-at #x500 4) (spr-regs 8))
           (if (= tie 1) '((nil 1 nil nil) (0 #x9000 #x20 0 #x20)) '((nil 1 3 nil) (0 #x7000 #x30 0 #x40)))))
  ;; the tags and the data go round the scratchpad's end
  (fill-numbered #'spr-at #x500) (fill-numbered #'ram-at #x900)
  (put-q (spr-at 1023) #x51F (logxor #x51F #xFFFFFFFF)) (put-tag 1022 7 3 (ram-at 0))
  (spr-start 8 #x4 0 0 #x3FE0)
  (check "round the scratchpad's end" (list (numbers-at #'ram-at #x500 4) (spr-regs 8)) '((31 0 1 nil) (0 #x7000 #x30 0 #x20)))
  ;; quadwords left at the start are the tag's in CHCR: an end tag's are the last, another's are followed by the chain
  (dolist (id '(7 1))
    (fill-numbered #'spr-at #x500) (fill-numbered #'ram-at #x900)
    (put-tag 1 7 1 (ram-at 2))
    (spr-start 8 (logior #x4 (ash id 28)) (ram-at 0) 1 0)
    (check (if (= id 7) "started with QWC 1 and an end tag in CHCR: that quadword alone" "... a cnt tag in CHCR: the chain follows")
           (list (numbers-at #'ram-at #x500 4) (spr-regs 8))
           (if (= id 7) '((0 nil nil nil) (0 #x7000 #x10 0 #x10)) '((0 nil 2 nil) (0 #x7000 #x30 0 #x30)))))
  ;; tags without an end: the console's channel never stops
  (dotimes (q 1024) (put-tag q 1 0 (ram-at 0)))
  (spr-start 8 #x4 0 0 0)
  (check "no end in the scratchpad: STR stays set, no CIS" (list (first (spr-regs 8)) (logand (io-read32 #x1000E010) #x100)) '(1 0))
  (io-write32 #x1000D000 0))

(defun dmac-interleave-tests ()
  (loop for (sqwc tqwc qwc madr) in '((0 1 3 #x30) (1 1 3 #x60) (2 1 3 #x90) (1 2 4 #x60) (1 3 6 #x80) (2 2 6 #xC0) (3 3 9 #x120)
                                      (14 1 2 #x1E0))
        do (let* ((mem (loop for k below qwc collect (+ k (* sqwc (floor k tqwc)))))      ; memory's quadword of each one moved
                  (end (list 0 0 madr 0 (ash qwc 4))))
             (io-write32 #x1000E030 (logior sqwc (ash tqwc 16)))
             (fill-numbered #'spr-at #x500) (fill-numbered #'ram-at #x900)
             (spr-start 9 #x8 (ram-at 0) qwc 0)
             (check (format nil "toSPR interleaved, skip ~D, transfer ~D, count ~D" sqwc tqwc qwc)
                    (list (numbers-at #'spr-at #x900 32) (spr-regs 9))
                    (list (loop for q below 32 collect (nth q mem)) end))
             (fill-numbered #'spr-at #x500) (fill-numbered #'ram-at #x900)
             (spr-start 8 #x8 (ram-at 0) qwc 0)
             (check (format nil "fromSPR interleaved, skip ~D, transfer ~D, count ~D" sqwc tqwc qwc)
                    (list (numbers-at #'ram-at #x500 32) (spr-regs 8))
                    (list (loop for q below 32 collect (position q mem)) end))))
  ;; D_SQWC 0: the console's channel moves the 1024 quadwords and ends (the program's own clearing of the scratchpad)
  (io-write32 #x1000E030 0)
  (fill-numbered #'spr-at #x500) (fill-numbered #'ram-at #x900)
  (spr-start 9 #x8 (ram-at 0) 1024 0)
  (check "toSPR interleaved, skip 0, transfer 0, count 1024: all moved, ended"
         (list (numbers-at #'spr-at #x900 32) (spr-regs 9)) (list (loop for q below 32 collect q) '(0 0 #x4000 0 0)))
  (io-write32 #x1000D000 0)
  ;; the other channels have no interleave mode: said, with the channel and its CHCR
  (io-write32 #x10008010 #x80000) (io-write32 #x10008020 1) (io-write32 #x10008000 #x109)
  (check "VIF0 with MOD 2: said" (list *dma-mode-said* (io-read32 #x10008020)) '(1 0)))

(defun dmac-address-tests ()
  "what the scratchpad channels' address registers keep of a write, and the memories an address names"
  (check "SADR keeps a quadword's address of 14 bits"
         (loop for v in '(#x14 #x81234028 #x6703802C) for ch in '(8 9 8)
               collect (let ((r (+ (dma-ch-base ch) #x80))) (io-write32 r v) (io-read32 r)))
         '(#x10 #x20 #x20))
  ;; MADR with the SPR bit: RAM's quadwords all the same
  (fill-numbered #'spr-at #x500) (fill-numbered #'ram-at #x900)
  (spr-start 9 0 (logior (ram-at 5) #x80000000) 2 0)
  (check "toSPR from MADR with the SPR bit: RAM's, the bit gone" (list (numbers-at #'spr-at #x900 3) (spr-regs 9)) '((5 6 nil) (0 0 #x70 0 #x20)))
  (fill-numbered #'spr-at #x500) (fill-numbered #'ram-at #x900)
  (spr-start 8 0 (logior (ram-at 5) #x80000000) 2 #x30)
  (check "fromSPR to MADR with the SPR bit: RAM's too" (list (numbers-at #'ram-at #x500 8) (spr-regs 8))
         '((nil nil nil nil nil 3 4 nil) (0 0 #x70 0 #x50)))
  ;; the VUs' memories: VU1's data memory from the scratchpad and back, VU1's programs
  (fill-numbered #'spr-at #x500) (setq isa.vu::*vu-micro-written* 0)
  (spr-start 8 0 #x11004010 2 0)
  (check "fromSPR to VU0's data memory" (list (get-q (+ +vu0-data+ 16)) (io-read32 #x1000D010) isa.vu::*vu-micro-written*)
         (list (get-q (spr-at 0)) #x11004030 0))
  (spr-start 8 0 +vu1-micro+ 1 #x10)
  (check "fromSPR to VU1's programs: there, and told to be new" (list (get-q +vu1-micro+) isa.vu::*vu-micro-written*) (list (get-q (spr-at 1)) 1))
  (spr-start 9 0 #x11004010 2 #x100)
  (check "toSPR from VU0's data memory" (list (get-q (spr-at 16)) (get-q (spr-at 17))) (list (get-q (spr-at 0)) (get-q (spr-at 1))))
  (check "no address said so far" (logand *gif-said* 32) 0)
  (spr-start 9 0 #x12000000 1 0)
  (check "the GS's registers as an address: said" (logand *gif-said* 32) 32))

(defun dmac-resume-tests ()
  "a source chain started with QWC over 0: CHCR's TAG is the tag of those quadwords ([PS2TEK] \"DMA Resuming\")"
  (fill-numbered #'ram-at #x900)
  (ram-write64 (ram-at 8) (logior 1 (ash 7 28))) (ram-write64 (+ (ram-at 8) 8) 0)     ; at TADR: an end tag, quadword 9
  (loop for (what tag chcr more) in '(("end" #x7000 #x04 nil) ("refe" #x0000 #x04 nil) ("IRQ with TIE" #x9000 #x84 nil)
                                      ("IRQ without TIE" #x9000 #x04 t) ("cnt" #x1000 #x04 t))
        do (fill-numbered #'spr-at #x500)
           (io-write32 #x1000D430 (ram-at 8))
           (spr-start 9 (logior (ash tag 16) chcr) (ram-at 2) 2 0)
           (check (format nil "a chain taken up with 2 quadwords of a tag, ~A: ~A" what (if more "goes on at TADR" "ends"))
                  (list (numbers-at #'spr-at #x900 4) (first (spr-regs 9)) (d-madr 9))
                  (if more (list '(2 3 9 nil) 0 (ram-at 10)) (list '(2 3 nil nil) 0 (ram-at 4)))))
  ;; fromSPR's destination chain: IRQ with TIE there too
  (fill-numbered #'spr-at #x500) (fill-numbered #'ram-at #x900)
  (put-tag 2 7 1 (ram-at 7))
  (spr-start 8 (logior (ash #x9000 16) #x84) (ram-at 0) 2 0)
  (check "fromSPR's chain taken up, IRQ with TIE: ends" (list (numbers-at #'ram-at #x500 8) (spr-regs 8))
         '((0 1 nil nil nil nil nil nil) (0 #x9000 #x20 0 #x20))))

(defun dmac-said-tests ()
  (check "stall control and PSE: not said so far" (logand *gif-said* (+ 16 128)) 0)
  (io-write32 #x1000E000 #x61)                        ; STS fromSPR, STD VIF1
  (io-write32 #x1000E000 1)
  (gif-reg-write #x10003000 8)
  (check "D_CTRL's STS and STD, GIF_CTRL's PSE: said" (logand *gif-said* (+ 16 128)) (+ 16 128)))

(defun dmac-main ()
  (stage-reset)
  (kern-boot #x100000 0)
  (check "at boot, no channel selected: 1" (cpcond0) 1)
  (check "at boot, D_CTRL: DMAE" (io-read32 #x1000E000) 1)
  (io-write32 #x1000E020 1)                         ; D_PCR: CPC of channel 0 (VIF0)
  (check "VIF0 selected, its CIS clear: 0" (cpcond0) 0)
  (ram-write64 #x80000 0) (ram-write64 #x80008 0)   ; four VIF NOPs
  (io-write32 #x10008010 #x80000) (io-write32 #x10008020 1) (io-write32 #x10008000 #x101)
  (check "VIF0's transfer done, CIS set: 1" (cpcond0) 1)
  (io-write32 #x1000E020 3)
  (check "VIF1 selected too, its CIS clear: 0" (cpcond0) 0)
  (io-write32 #x1000E020 1)
  (check "back to VIF0 alone: 1" (cpcond0) 1)
  (io-write32 #x1000E010 1)
  (check "VIF0's CIS cleared: 0" (cpcond0) 0)
  ;; a channel held by D_ENABLEW's CPND starts when it clears, not through the DMAC's own registers
  (io-write32 #x1000F590 #x10000)
  (io-write32 #x10008010 #x80000) (io-write32 #x10008020 1) (io-write32 #x10008000 #x101)
  (check "held by CPND: not done, 0" (list (ldb (byte 1 8) (io-read32 #x10008000)) (cpcond0)) '(1 0))
  (io-write32 #x1000F590 0)
  (check "CPND cleared: the transfer ran, 1" (list (ldb (byte 1 8) (io-read32 #x10008000)) (cpcond0)) '(0 1))
  ;; D_STAT ([EEUM] "D_STAT"): a 1 written clears a channel's CIS, and turns its CIM over
  (io-write32 #x1000E010 #x3FF)
  (check "D_STAT: every CIS cleared, no CIM touched" (io-read32 #x1000E010) 0)
  (io-write32 #x1000E010 #x30000)
  (check "D_STAT: two CIM turned on" (io-read32 #x1000E010) #x30000)
  (io-write32 #x1000E010 #x50000)
  (check "D_STAT: one turned off again, a third on, the second kept" (io-read32 #x1000E010) #x60000)
  (io-write32 #x1000E010 #x60000)
  (check "D_STAT: both off" (io-read32 #x1000E010) 0)
  ;; a channel's registers end before +100h: STR's bit there starts nothing
  (io-write32 #x10008010 #x80000) (io-write32 #x10008020 1)
  (io-write32 #x10008100 #x101)
  (check "a word 100h past VIF0's CHCR: the channel stands, its QWC kept" (list (io-read32 #x1000E010) (io-read32 #x10008020)) '(0 1))
  (dmac-chain-tests)
  (dmac-interleave-tests)
  (dmac-address-tests)
  (dmac-resume-tests)
  (dmac-said-tests)
  nil)

(dmac-main)
