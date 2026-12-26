;;;; loop.lisp - Mattel HyperScan S+core7 reset, boot, IRQ/syscall dispatch, and frame loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.hyperscan)

(defun hs-line-cycles ()
  "CPU cycles per TV scanline (108 MHz / (frame-hz * scanlines))."
  (let ((hz (with-machine-model (hyperscanhw) (model-value :clock-hz)))
        (fps (with-machine-model (hyperscanhw) (model-value :frame-hz)))
        (lines (with-machine-model (hyperscanhw) (model-value :scanlines))))
    (declare (type u32 hz fps lines))
    (floor hz (* fps lines))))

(defun hs-scanline-event ()
  "Advance one TV scanline, update PPU HBlank/VBlank IRQs, and present on VBlank."
  (let* ((p (spg-ppu-dev *soc*))
         (lines (with-machine-model (hyperscanhw) (model-value :scanlines)))
         (active (sppu-height p))
         (line (+ *scanline* 1)))
    (declare (type spg-ppu p) (type u32 lines active line))
    (when (>= line lines) (setq line 0))
    (setq *scanline* line)
    (sppu-set-scanline p line)
    (when (= line active)
      (sppu-vblank-pulse p)
      (setq *frames* (+ *frames* 1)
            *vblanks* (+ *vblanks* 1))
      (hs-poll-pads)
      (when (and (= *frame-presented* 0) (/= *hs-stop* 3))
        (hs-present-frame))
      (hs-audio-step-frame)
      (setq *frame-presented* 0
            *frame-done* 1))
    (spg290-sync-irqs *soc*)
    (sched-in ev-scanline (hs-line-cycles)))
  nil)

(defun hs-timer-event ()
  "Periodic SPG290 timer and watchdog tick (every 1000 CPU cycles)."
  (spg290-tick *soc* 1000)
  (sched-in ev-timer 1000)
  nil)

(defun hs-run-event (slot)
  (declare (type u8 slot))
  (case slot
    (0 (hs-scanline-event))
    (2 (hs-timer-event))
    (t nil))
  nil)

(defun hs-reset ()
  "Reset S+core7 CPU, SPG290 SoC, RFID reader, memory backing, and event scheduler."
  (setq *now* 0 *insns* 0 *cycles* 0 *frames* 0 *vblanks* 0 *scanline* 0
        *hs-stop* 0 *frame-done* 0 *frame-presented* 0 *exit-code* 0
        *unmapped-reads* 0 *unmapped-writes* 0 *dma-xfers* 0 *hle-calls* 0
        *apb-dma-active* 0 *cd-dma-active* 0
        *entry-pc* +hle-code-base+ *image-fmt* 0 *image-size* 0
        *bios-loaded* 0 *iso-loaded* 0)
  (stage-reset)
  (sched-reset)
  (spg290-reset *soc* (with-machine-model (hyperscanhw) (model-value :pal)))
  (rfid-reset *rfid*)
  ;; Reset S+core7 architected state
  (let ((cpu *cpu*))
    (declare (type isa.score::score cpu))
    (dotimes (i 32)
      (setf (aref (isa.score::score-r cpu) i)  0
            (aref (isa.score::score-cr cpu) i) 0
            (aref (isa.score::score-sr cpu) i) 0))
    (setf (isa.score::score-ceh cpu) 0
          (isa.score::score-cel cpu) 0
          (isa.score::score-pc cpu)  +reset-vec+
          (isa.score::score-npc cpu) +reset-vec+
          (isa.score::score-exc cpu) 0
          (isa.score::score-halted cpu) 0))
  (sched-in ev-scanline (hs-line-cycles))
  (sched-in ev-timer 1000)
  nil)

(defun hs-boot ()
  "Initialise S+core7 registers for the loaded entry point (HLE direct boot or LLE flash reset)."
  (let ((cpu *cpu*))
    (declare (type isa.score::score cpu))
    (setf (isa.score::score-pc cpu)  *entry-pc*
          (isa.score::score-npc cpu) *entry-pc*
          (isa.score::score-exc cpu) 0
          (isa.score::score-halted cpu) 0)
    (build-case
      (:lle
       ;; LLE flash boot starts with interrupts disabled (PSR.IE = 0) at reset vector
       (setf (aref (isa.score::score-cr cpu) 0) 0))
      (t
       ;; HLE direct HYPER.EXE boot initializes SP (r0), BP (r2), LR (r3), and PSR.IE=1
       (when (= *bios-loaded* 0)
         (setf (aref (isa.score::score-r cpu) 0) +hle-stack-top+
               (aref (isa.score::score-r cpu) 2) +hle-stack-top+
               (aref (isa.score::score-r cpu) 3) 0
               (aref (isa.score::score-cr cpu) 0) 1)))))
  nil)

(defun hs-deliver-irq (cpu)
  "Deliver highest-priority unmasked SPG290 INTC interrupt to S+core7 when PSR.IE = 1."
  (declare (type isa.score::score cpu))
  (let* ((psr (aref (isa.score::score-cr cpu) 0))
         (ic (spg-intc-dev *soc*)))
    (declare (type u32 psr) (type spg-intc ic))
    (when (and (logbitp 0 psr) (/= (sintc-irq-active-p ic) 0))
      (let ((vec (sintc-pending-vec ic)))
        (declare (type u32 vec))
        (when (/= vec +spg-irq-none+)
          ;; Save PC in EPC (CR5), cause in ECR (CR2), clear IE, wake from sleep
          (setf (aref (isa.score::score-cr cpu) 5) (isa.score::score-pc cpu)
                (aref (isa.score::score-cr cpu) 2) (logior #x10000 vec)
                (aref (isa.score::score-cr cpu) 0) (logand psr #xFFFFFFFE)
                (isa.score::score-halted cpu) 0
                (isa.score::score-pc cpu) (wrap 32 (+ +irq-vec-base+ (* vec 4))))))))
  nil)

(defun hs-handle-exception (cpu)
  "Handle S+core7 synchronous exception (syscall, trap, break, illegal)."
  (declare (type isa.score::score cpu))
  (let ((exc (isa.score::score-exc cpu)))
    (declare (type u32 exc))
    (when (/= exc 0)
      (setf (isa.score::score-exc cpu) 0)
      (build-case
        (:lle
         ;; LLE vectors synchronous exceptions through the exception handler at +IRQ-VEC-BASE+
         (let ((psr (aref (isa.score::score-cr cpu) 0)))
           (declare (type u32 psr))
           (setf (aref (isa.score::score-cr cpu) 0) (logand psr #xFFFFFFFE)
                 (isa.score::score-pc cpu) +irq-vec-base+)))
        (t
         ;; HLE mode: dispatch HYPER.EXE / homebrew syscalls (0x20000 | imm15)
         (if (= (logand exc #xFFFF0000) #x20000)
             (let ((num (logand exc #x7FFF))
                   (arg (aref (isa.score::score-r cpu) 4)))
               (declare (type u32 num arg))
               (setq *hle-calls* (wrap 64 (+ *hle-calls* 1)))
               (case num
                 ;; 0: exit(status)
                 (0 (setq *exit-code* arg *hs-stop* 2))
                 ;; 1: putchar(ch)
                 (1 (host-write-char (logand arg #xFF)))
                 ;; 2: read_pad(port) -> r4 packed buttons/axes
                 (2 (let ((port (logand arg 1))
                          (g (spg-gpio-dev *soc*)))
                      (declare (type u32 port) (type spg-gpio g))
                      (setf (aref (isa.score::score-r cpu) 4)
                            (logior (sgpio-pad-buttons g port)
                                    (ash (sgpio-pad-axes g port) 16)))))
                 ;; 3: rfid_info() -> r4 present, r5 UID lo32, r6 UID hi32
                 (3 (let ((u (rfid-uid *rfid*)))
                      (declare (type (simple-array u8 (8)) u))
                      (setf (aref (isa.score::score-r cpu) 4) (rfid-present *rfid*)
                            (aref (isa.score::score-r cpu) 5)
                            (logior (aref u 0) (ash (aref u 1) 8) (ash (aref u 2) 16) (ash (aref u 3) 24))
                            (aref (isa.score::score-r cpu) 6)
                            (logior (aref u 4) (ash (aref u 5) 8) (ash (aref u 6) 16) (ash (aref u 7) 24)))))
                 ;; 4: rfid_read_block(blk) -> r4 32-bit block word
                 (4 (let ((blk (logand arg 63))
                          (blks (rfid-blocks *rfid*)))
                      (declare (type u32 blk) (type (simple-array u8 (256)) blks))
                      (let ((o (* blk 4)))
                        (declare (type u32 o))
                        (setf (aref (isa.score::score-r cpu) 4)
                              (logior (aref blks o)
                                      (ash (aref blks (+ o 1)) 8)
                                      (ash (aref blks (+ o 2)) 16)
                                      (ash (aref blks (+ o 3)) 24))))))
                 (t nil)))
             (progn
               (say 0 "hyperscan: cpu exception " (hex exc 8)
                    " at pc=" (hex (isa.score::score-pc cpu) 8))
               (setq *hs-stop* 3)))))))
  nil)

(defun hs-step ()
  "Execute one S+core7 instruction (or advance while halted) and service IRQs/events."
  (when (= *hs-stop* 0)
    (let ((cpu *cpu*))
      (declare (type isa.score::score cpu))
      (hs-deliver-irq cpu)
      (if (/= (isa.score::score-halted cpu) 0)
          (setq *now* (+ *now* 4) *cycles* (+ *cycles* 4))
          (progn
            (isa.score::score-step cpu)
            (setq *insns* (+ *insns* 1)
                  *cycles* (+ *cycles* 1)
                  *now* (+ *now* 1))
            (hs-handle-exception cpu)))
      (when (and (= *hs-stop* 0) (>= *now* *next-event*))
        (run-events))))
  *hs-stop*)

(defun hs-run-frame ()
  "Run S+core7 and SPG290 peripherals until one TV frame (VBlank) completes."
  (run-until-frame-end (*hs-stop* *frame-done* *insns* *insn-limit* *frames* *frame-limit*)
    (hs-step))
  *hs-stop*)

(defun hs-run ()
  "Run frames until stopped or *FRAME-LIMIT* is reached."
  (run-frames (*hs-stop* *frames* *frame-limit*) (hs-run-frame))
  *hs-stop*)
