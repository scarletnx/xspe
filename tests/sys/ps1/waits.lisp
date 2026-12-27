;;;; waits.lisp - PS1 R3000A busy-wait proving (src/sys/ps1/waits.lisp): exact cycle/insn parity against --no-idle-skip.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ps1)

(defun load-words (base words)
  (let ((a base))
    (dolist (w words)
      (ram-write32 (logand a #x1FFFFF) w)
      (setq a (+ a 4)))))

(defun run-case (entry words insn-limit skip-on)
  (ps1-reset)
  (setq *hle-on* 0 *cpi* 0 *frame-limit* 0 *insn-limit* insn-limit *idle-skip* skip-on
        *idle-skips* 0 *idle-insns* 0 *ps1-wait-hint* 0)
  (setf (mips-pc *cpu*) entry (mips-npc *cpu*) (+ entry 4) (mips-nnpc *cpu*) (+ entry 8)
        (aref (mips-cop0 *cpu*) 12) 0)
  (load-words entry words)
  (ps1-run)
  (list *now* *insns* (mips-pc *cpu*)
        (aref (mips-gpr *cpu*) 9) (aref (mips-gpr *cpu*) 10) *i-stat* *vblanks*))

(defun check-case (label entry words insn-limit expect-skip)
  (let* ((ref (run-case entry words insn-limit 0))
         (got (run-case entry words insn-limit 1))
         (skipped (> *idle-insns* 0)))
    (unless (equal got ref)
      (error "FAIL ~A: got ~S want ~S" label got ref))
    (unless (eq skipped expect-skip)
      (error "FAIL ~A: skipped=~S (idle-insns=~D) want ~S" label skipped *idle-insns* expect-skip))
    (format t "ok ~A: exact parity (~:[no skip~;skipped~])~%" label expect-skip)))

;; 1. I_STAT VBlank poll loop (KSEG0, cached): polls 1F801070h bit 0 until VBlank arrives, then exits
(let* ((entry #x80010000)
       (words (mips-assemble :r3000a
                '((lui 8 #x1F80)
                  vblank (lw 10 #x1070 8) (sll 0 0 0) (andi 10 10 1)
                         (beq 10 0 vblank) (sll 0 0 0)
                  (ori 9 0 #x1234)
                  done (beq 0 0 done) (sll 0 0 0))
                entry)))
  (check-case "I_STAT VBlank poll (KSEG0)" entry words 400000 t))

;; 2. Uncached KSEG1 I_STAT poll loop (fixed 7-cycle uncached fetches)
(let* ((entry #xA0010000)
       (words (mips-assemble :r3000a
                '((lui 8 #x1F80)
                  vblank (lw 10 #x1070 8) (sll 0 0 0) (andi 10 10 1)
                         (beq 10 0 vblank) (sll 0 0 0)
                  (ori 9 0 #x5678)
                  done (beq 0 0 done) (sll 0 0 0))
                entry)))
  (check-case "I_STAT VBlank poll (KSEG1)" entry words 150000 t))

;; 3. GPUSTAT poll loop (stops cleanly at beam transition / busy clear)
(let* ((entry #x80010000)
       (words (mips-assemble :r3000a
                '((lui 8 #x1F80)
                  poll (lw 10 #x1814 8) (sll 0 0 0) (srl 10 10 31)
                       (beq 10 0 poll) (sll 0 0 0)
                  (ori 9 0 #xABCD)
                  done (beq 0 0 done) (sll 0 0 0))
                entry)))
  (check-case "GPUSTAT odd-line poll" entry words 50000 t))

;; 4. Timer 2 counter poll loop: counter advances every cycle, MUST NOT skip
(let* ((entry #x80010000)
       (words (mips-assemble :r3000a
                '((lui 8 #x1F80)
                  (sw 0 #x1124 8)
                  (sw 0 #x1120 8)
                  poll (lw 10 #x1120 8) (sll 0 0 0) (sltiu 9 10 200)
                       (bne 9 0 poll) (sll 0 0 0)
                  (ori 9 0 #x42))
                entry)))
  (check-case "Timer 2 counter poll (no skip)" entry words 1000 nil))

(format t "ps1_waits: all passed~%")
