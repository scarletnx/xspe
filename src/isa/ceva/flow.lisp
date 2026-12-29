;;;; flow.lisp - CEVA XpertTeak branches, calls, returns, repeat, and block-repeat instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ceva)

(defun ceva-block-repeat (cpu lc end-addr)
  (declare (type ceva cpu) (type (unsigned-byte 16) lc) (type (unsigned-byte 32) end-addr))
  (let ((bcn (logand (ceva-bcn cpu) 3)))
    (setf (aref (ceva-bkrep-start cpu) bcn) (ceva-npc cpu)
          (aref (ceva-bkrep-end cpu) bcn) (logand end-addr #x3FFFF)
          (aref (ceva-bkrep-cnt cpu) bcn) lc
          (ceva-lp cpu) 1
          (ceva-bcn cpu) (+ bcn 1))))

(defun ceva-block-break (cpu)
  (declare (type ceva cpu))
  (let ((bcn (ceva-bcn cpu)))
    (when (> bcn 0)
      (let ((n (- bcn 1)))
        (setf (ceva-bcn cpu) n)
        (when (= n 0) (setf (ceva-lp cpu) 0))))))

(defceva nop (:asm) 
  (progn))

(defceva trap (:asm) 
  (setf (ceva-stop cpu) 1))

(defceva bkrep (:asm imm8 word2) 
  (ceva-block-repeat cpu imm8 (logior word2 (logand (ceva-npc cpu) #x30000))))

(defceva bkrep_1 (:asm register word2 address18_2) 
  (ceva-block-repeat cpu (ceva-read-reg5-raw cpu register) (logior word2 (ash address18_2 16))))

(defceva bkrep_r6 (:asm word2 address18_2) 
  (ceva-block-repeat cpu (aref (ceva-r cpu) 6) (logior word2 (ash address18_2 16))))

(defceva br (:asm word2 address18_2 cond) 
  (when (ceva-cond-p cpu cond) (setf (ceva-npc cpu) (logior word2 (ash address18_2 16)))))

(defceva brr (:asm reladdr7 cond) 
  (when (ceva-cond-p cpu cond) (if (= reladdr7 #x7F) (setf (ceva-stop cpu) 1) (setf (ceva-npc cpu) (logand (+ (ceva-npc cpu) (ceva-sext7-18 reladdr7)) #x3FFFF)))))

(defceva break (:asm) 
  (ceva-block-break cpu))

(defceva call (:asm word2 address18_2 cond) 
  (when (ceva-cond-p cpu cond) (ceva-push-pc cpu (ceva-npc cpu)) (setf (ceva-npc cpu) (logior word2 (ash address18_2 16)))))

(defceva calla (:asm axl) 
  (progn (ceva-push-pc cpu (ceva-npc cpu)) (setf (ceva-npc cpu) (logior (logand (ceva-get-ax cpu axl) #xFFFF) (ash (ceva-pcmhi cpu) 16)))))

(defceva calla_1 (:asm ax) 
  (progn (ceva-push-pc cpu (ceva-npc cpu)) (setf (ceva-npc cpu) (logand (ceva-get-ax cpu ax) #x3FFFF))))

(defceva callr (:asm reladdr7 cond) 
  (when (ceva-cond-p cpu cond) (ceva-push-pc cpu (ceva-npc cpu)) (setf (ceva-npc cpu) (logand (+ (ceva-npc cpu) (ceva-sext7-18 reladdr7)) #x3FFFF))))

(defceva ret (:asm cond) 
  (when (ceva-cond-p cpu cond) (setf (ceva-npc cpu) (ceva-pop-pc cpu))))

(defceva reti (:asm cond) 
  (when (ceva-cond-p cpu cond) (setf (ceva-npc cpu) (ceva-pop-pc cpu)) (ceva-set-st0-bit cpu 1 1)))

(defceva retic (:asm cond) 
  (when (ceva-cond-p cpu cond) (setf (ceva-npc cpu) (ceva-pop-pc cpu)) (ceva-set-st0-bit cpu 1 1) (ceva-context-restore cpu)))

(defceva rets (:asm imm8) 
  (progn (setf (ceva-npc cpu) (ceva-pop-pc cpu)) (setf (ceva-sp cpu) (logand (+ (ceva-sp cpu) imm8) #xFFFF))))

(defceva rep (:asm imm8) 
  (setf (ceva-repc cpu) imm8 (ceva-rep cpu) 1))

(defceva rep_1 (:asm register) 
  (setf (ceva-repc cpu) (ceva-read-reg5-raw cpu register) (ceva-rep cpu) 1))

(defceva rep_r6 (:asm) 
  (setf (ceva-repc cpu) (aref (ceva-r cpu) 6) (ceva-rep cpu) 1))

(defceva dint (:asm) 
  (ceva-set-st0-bit cpu 1 0))

(defceva eint (:asm) 
  (ceva-set-st0-bit cpu 1 1))

;;; ---------------------------------------------------------------------------
;;; Saving and restoring the block repeat stack
;;; ---------------------------------------------------------------------------

;; The frame in memory, from the lowest address: flags (lp in bit 15, start bits 16..17 in 0..1, end bits
;; 16..17 in 8..9), end, start, count.  It is the outermost loop that moves.

(defun ceva-bkrep-restore (cpu a)
  "Read one frame upward from address A and put it under the loops in flight; return the address after it."
  (declare (type ceva cpu) (type (unsigned-byte 16) a))
  (if (and (/= (ceva-lp cpu) 0) (> (ceva-bcn cpu) 3))
      ;; all four frames in use: what the hardware does then is not known
      (progn (setf (ceva-exc cpu) 3) a)
      (progn
        (when (/= (ceva-lp cpu) 0)
          (let ((k (ceva-bcn cpu)))
            (loop while (> k 0)
                  do (setf (aref (ceva-bkrep-start cpu) k) (aref (ceva-bkrep-start cpu) (- k 1))
                           (aref (ceva-bkrep-end cpu) k) (aref (ceva-bkrep-end cpu) (- k 1))
                           (aref (ceva-bkrep-cnt cpu) k) (aref (ceva-bkrep-cnt cpu) (- k 1)))
                     (setq k (- k 1))))
          (setf (ceva-bcn cpu) (+ (ceva-bcn cpu) 1)))
        (let ((flag (ceva-dmem-read cpu a)))
          (when (and (= (ceva-lp cpu) 0) (/= (logand flag #x8000) 0))
            (setf (ceva-lp cpu) 1 (ceva-bcn cpu) 1))
          (setf (aref (ceva-bkrep-end cpu) 0)
                (logior (ceva-dmem-read cpu (+ a 1)) (ash (logand (ash flag -8) 3) 16))
                (aref (ceva-bkrep-start cpu) 0)
                (logior (ceva-dmem-read cpu (+ a 2)) (ash (logand flag 3) 16))
                (aref (ceva-bkrep-cnt cpu) 0) (ceva-dmem-read cpu (+ a 3))))
        (logand (+ a 4) #xFFFF))))

(defun ceva-bkrep-store (cpu a)
  "Write the outermost frame downward from address A and drop it; return the new address."
  (declare (type ceva cpu) (type (unsigned-byte 16) a))
  (let ((start (aref (ceva-bkrep-start cpu) 0))
        (end (aref (ceva-bkrep-end cpu) 0)))
    (ceva-dmem-write cpu (logand (+ a #xFFFF) #xFFFF) (aref (ceva-bkrep-cnt cpu) 0))
    (ceva-dmem-write cpu (logand (+ a #xFFFE) #xFFFF) (logand start #xFFFF))
    (ceva-dmem-write cpu (logand (+ a #xFFFD) #xFFFF) (logand end #xFFFF))
    (ceva-dmem-write cpu (logand (+ a #xFFFC) #xFFFF) (logior (ash (ceva-lp cpu) 15) (ash start -16) (ash (ash end -16) 8))))
  (when (/= (ceva-lp cpu) 0)
    (let ((n (ceva-bcn cpu)))
      (loop for k from 1 below n
            do (setf (aref (ceva-bkrep-start cpu) (- k 1)) (aref (ceva-bkrep-start cpu) k)
                     (aref (ceva-bkrep-end cpu) (- k 1)) (aref (ceva-bkrep-end cpu) k)
                     (aref (ceva-bkrep-cnt cpu) (- k 1)) (aref (ceva-bkrep-cnt cpu) k)))
      (setf (ceva-bcn cpu) (- n 1))
      (when (= (ceva-bcn cpu) 0) (setf (ceva-lp cpu) 0))))
  (logand (+ a #xFFFC) #xFFFF))

(defceva bkreprst (:asm arrn2)
  (let ((u (ceva-arrn-unit cpu arrn2)))
    (setf (aref (ceva-r cpu) u) (ceva-bkrep-restore cpu (aref (ceva-r cpu) u)))))

(defceva bkreprst_memsp (:asm)
  (setf (ceva-sp cpu) (ceva-bkrep-restore cpu (ceva-sp cpu))))

(defceva bkrepsto (:asm arrn2)
  (let ((u (ceva-arrn-unit cpu arrn2)))
    (setf (aref (ceva-r cpu) u) (ceva-bkrep-store cpu (aref (ceva-r cpu) u)))))

(defceva bkrepsto_memsp (:asm)
  (setf (ceva-sp cpu) (ceva-bkrep-store cpu (ceva-sp cpu))))
