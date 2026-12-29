;;;; ppcprobe.lisp - an indirect call of a PPU block with many targets, by the probe's first table (block.lisp, *REC-IBTC*).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A loop calls eight functions in turn, 8 KiB of code from each other. The call's exit has two link cells, so the probe
;;;; finds most of them: each has a place of its own in the table, a second run takes them all from there, and what a
;;;; dropped function and a reset leave in it is nothing. The registers are the interpreter's.
(in-package :rec)

;; the HLE hooks, stubbed (src/sys/ps3/lv2 defines the real ones)
(defun lv2-syscall (cpu) (declare (type ppu cpu) (ignore cpu)) nil)
(defun hle-trap (cpu index) (declare (type ppu cpu) (ignore cpu index)) nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +loop+ #x10000)
  (defconstant +fns+ #x20000)
  (defconstant +apart+ #x2000)
  (defconstant +stop+ #x3FFF0)
  (defconstant +nfns+ 8))

(defparameter *a* (make-ppu))
(defparameter *b* (make-ppu))

(defmacro write-guest ()
  (flet ((words (at insns)
           (loop for w across (coerce (ppu-assemble insns at) 'vector) for k from 0
                 collect `(mem-write 32 ,(+ at (* 4 k)) ,w))))
    `(progn
       ;; r7 the first function, r5 the calls to do, r4 those done, r26 where the run ends
       ,@(words +loop+ '((mflr 26) (li 4 0)
                         again
                         (rlwinm 6 4 13 16 18) (add 6 6 7) (mtctr 6) (bctrl)
                         (addi 4 4 1) (cmpw 4 5) (blt again)
                         (mtlr 26) (blr)))
       ,@(loop for k below +nfns+
               append (words (+ +fns+ (* k +apart+)) `((mulli 3 3 3) (addi 3 3 ,k) (blr)))))))

(defun start (cpu calls)
  (declare (type ppu cpu) (type u32 calls))
  (dotimes (i 32) (setf (aref (ppu-gpr cpu) i) 0))
  (setf (aref (ppu-gpr cpu) 7) +fns+ (aref (ppu-gpr cpu) 5) calls
        (ppu-vscr cpu) #x10000            ; as the OS starts a thread: the keys are the addresses alone (REC-KEY-IN-MODE)
        (ppu-lr cpu) +stop+ (ppu-pc cpu) +loop+ (ppu-npc cpu) +loop+)
  nil)

;; A run that has a place to stop at takes no links (REC-CHAIN-ROOM), so these run on to the word 0 at +stop+, which is no
;; instruction: its exception ends the run there.
(defun run-blocks (turn)
  "*b*, TURN instructions a run, until it stands at +stop+"
  (declare (type u32 turn))
  (loop
    (when (/= (ppu-exc *b*) 0) (return))
    (rec-run *b* #xFFFFFFFFFFFFFFFF turn))
  (unless (= (ppu-pc *b*) +stop+) (host-write-string "an exception before the end; "))
  (setf (ppu-exc *b*) 0)
  nil)

(defun run-case (label calls)
  "CALLS calls by the interpreter and by blocks; what they leave, and what the probe did"
  (declare (type u32 calls))
  (start *a* calls)
  (start *b* calls)
  (loop (when (or (= (ppu-pc *a*) +stop+) (/= (ppu-exc *a*) 0)) (return)) (ppu-step *a*))
  (let ((e0 (host-rec-count +rec-count-entered+)) (p0 (host-rec-count +rec-count-probed+)) (same t))
    (declare (type u64 e0 p0))
    (run-blocks 100000)
    (dotimes (i 32) (unless (= (aref (ppu-gpr *a*) i) (aref (ppu-gpr *b*) i)) (setq same nil)))
    (host-write-string label)
    (host-write-string ": r3 ") (host-write-hex (aref (ppu-gpr *b*) 3) 16)
    (host-write-string (if same " same" " DIFF"))
    (host-write-string ", entered ") (host-write-udec (- (host-rec-count +rec-count-entered+) e0))
    (host-write-string ", probed ") (host-write-udec (- (host-rec-count +rec-count-probed+) p0))
    (host-write-string ", targets in the table ") (host-write-udec (rec-ibtc-entries))
    (host-newline))
  nil)

(define-entry main "main" ()
  (rec-reset)
  (write-guest)
  (mem-write 32 +stop+ 0)
  (run-case "cold" 64)
  (run-case "warm" 64)
  (rec-stop-world)
  (rec-lock)
  (rec-drop (+ +fns+ (* 5 +apart+)))
  (rec-unlink-dropped)
  (host-rec-unlock)
  (rec-resume-world)
  (host-write-string "one function dropped: targets in the table ") (host-write-udec (rec-ibtc-entries)) (host-newline)
  (run-case "again" 64)
  (rec-reset)
  (host-write-string "a reset: targets in the table ") (host-write-udec (rec-ibtc-entries)) (host-newline)
  (run-case "after it" 64)
  0)

#-ctil (main)
