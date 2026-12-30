;;;; adsp_rec_main.lisp - nx_adsp_rec's other half, the kit's first recompiler: an A57's blocks in the same region.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after the second recompiler's files, where the package REC is the first one's again.

(in-package :rec)

(defconstant +org+ #x80200000)
(defvar *a57* (make-a64))

(defun a57-sum (n)
  "a loop of the A57's that adds N to 1: x0 := the sum, by blocks"
  (declare (type u32 n))
  (let ((c *a57*))
    (a64-reset c)
    (setf (a64-pc c) +org+ (a64-npc c) +org+ (aref (a64-x c) 0) 0 (aref (a64-x c) 1) n)
    (rec-run c (+ +org+ 12) 100000)
    (aref (a64-x c) 0)))

(defun sys.nx.adsp::cores-turn () (a57-sum 2) nil)

(define-entry main "main" ()
  (host-wmem-reserve 39)
  (sys.nx.soc:soc-reset)
  (wmem-write 32 +org+ #x8B010000 :le)         ; add x0,x0,x1
  (wmem-write 32 (+ +org+ 4) #xF1000421 :le)   ; subs x1,x1,#1
  (wmem-write 32 (+ +org+ 8) #x54FFFFC1 :le)   ; b.ne
  (host-write-string "an A57's sum before: ") (host-write-udec (a57-sum 100)) (host-newline)
  (sys.nx.adsp::adsp-rec-test)
  (host-write-string "and after: ") (host-write-udec (a57-sum 1000)) (host-newline)
  (host-write-string "the A57's recompiler emptied the region for the ADSP's: ")
  (host-write-udec (if (> *rec-resets-region* 0) 1 0)) (host-newline)
  nil)
