;;;; bits.lisp - H8/300 family bit manipulation instructions (register, @ERd, @aa:8, and H8S @aa:16/@aa:32).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.h8300)

(defmacro def-h8-bitop-rw (prefix doc &body body)
  "define RMW register (.i3.rd8), indirect (.i3.ind) and abs8 (.i3.a8) bitop forms"
  (flet ((sym (s) (intern (concatenate 'string (symbol-name prefix) s) :isa.h8300)))
    `(progn
       (defh8 ,(sym ".I3.RD8") (:doc ,doc)
         (let* ((bit (logand imm 7)) (val (mcall r8 rd)))
           (mcall set-r8 rd (wrap 8 (progn ,@body)))))
       (defh8 ,(sym ".I3.IND") (:doc ,doc)
         (let* ((bit (logand imm 7)) (ea (mcall rp rd)) (val (mcall rd8 ea)))
           (mcall wr8 ea (wrap 8 (progn ,@body)))))
       (defh8 ,(sym ".I3.A8") (:doc ,doc)
         (let* ((bit (logand imm 7)) (ea (mcall abs8-addr abs)) (val (mcall rd8 ea)))
           (mcall wr8 ea (wrap 8 (progn ,@body))))))))

(defmacro def-h8-bitop-rw-reg (prefix doc &body body)
  "define RMW register-bit-number (.rs8.rd8, .rs8.ind, .rs8.a8) bitop forms"
  (flet ((sym (s) (intern (concatenate 'string (symbol-name prefix) s) :isa.h8300)))
    `(progn
       (defh8 ,(sym ".RS8.RD8") (:doc ,doc)
         (let* ((bit (logand (mcall r8 rs) 7)) (val (mcall r8 rd)))
           (mcall set-r8 rd (wrap 8 (progn ,@body)))))
       (defh8 ,(sym ".RS8.IND") (:doc ,doc)
         (let* ((bit (logand (mcall r8 rs) 7)) (ea (mcall rp rd)) (val (mcall rd8 ea)))
           (mcall wr8 ea (wrap 8 (progn ,@body)))))
       (defh8 ,(sym ".RS8.A8") (:doc ,doc)
         (let* ((bit (logand (mcall r8 rs) 7)) (ea (mcall abs8-addr abs)) (val (mcall rd8 ea)))
           (mcall wr8 ea (wrap 8 (progn ,@body))))))))

(defmacro def-h8-bitop-r (prefix doc &body body)
  "define read-only register (.i3.rd8), indirect (.i3.ind) and abs8 (.i3.a8) bitop forms"
  (flet ((sym (s) (intern (concatenate 'string (symbol-name prefix) s) :isa.h8300)))
    `(progn
       (defh8 ,(sym ".I3.RD8") (:doc ,doc)
         (let* ((bit (logand imm 7)) (val (mcall r8 rd))) ,@body))
       (defh8 ,(sym ".I3.IND") (:doc ,doc)
         (let* ((bit (logand imm 7)) (val (mcall rd8 (mcall rp rd)))) ,@body))
       (defh8 ,(sym ".I3.A8") (:doc ,doc)
         (let* ((bit (logand imm 7)) (val (mcall rd8 (mcall abs8-addr abs)))) ,@body)))))

(defmacro def-h8-bitop-r-reg (prefix doc &body body)
  "define read-only register-bit-number (.rs8.rd8, .rs8.ind, .rs8.a8) bitop forms"
  (flet ((sym (s) (intern (concatenate 'string (symbol-name prefix) s) :isa.h8300)))
    `(progn
       (defh8 ,(sym ".RS8.RD8") (:doc ,doc)
         (let* ((bit (logand (mcall r8 rs) 7)) (val (mcall r8 rd))) ,@body))
       (defh8 ,(sym ".RS8.IND") (:doc ,doc)
         (let* ((bit (logand (mcall r8 rs) 7)) (val (mcall rd8 (mcall rp rd)))) ,@body))
       (defh8 ,(sym ".RS8.A8") (:doc ,doc)
         (let* ((bit (logand (mcall r8 rs) 7)) (val (mcall rd8 (mcall abs8-addr abs)))) ,@body)))))

;; RMW bit operations: BSET, BNOT, BCLR, BST, BIST
(def-h8-bitop-rw bset "BSET #imm:3, dst" (logior val (ash 1 bit)))
(def-h8-bitop-rw-reg bset "BSET Rs, dst" (logior val (ash 1 bit)))
(def-h8-bitop-rw bnot "BNOT #imm:3, dst" (logxor val (ash 1 bit)))
(def-h8-bitop-rw-reg bnot "BNOT Rs, dst" (logxor val (ash 1 bit)))
(def-h8-bitop-rw bclr "BCLR #imm:3, dst" (logand val (wrap 8 (lognot (ash 1 bit)))))
(def-h8-bitop-rw-reg bclr "BCLR Rs, dst" (logand val (wrap 8 (lognot (ash 1 bit)))))

(def-h8-bitop-rw bst "BST #imm:3, dst"
  (if (= (reg-field ccr c) 1) (logior val (ash 1 bit)) (logand val (wrap 8 (lognot (ash 1 bit))))))
(def-h8-bitop-rw bist "BIST #imm:3, dst"
  (if (= (reg-field ccr c) 0) (logior val (ash 1 bit)) (logand val (wrap 8 (lognot (ash 1 bit))))))

;; Read-only bit operations: BTST, BLD, BILD, BAND, BIAND, BOR, BIOR, BXOR, BIXOR
(def-h8-bitop-r btst "BTST #imm:3, src"
  (set-reg-field ccr z (if (= (logand (ash val (- bit)) 1) 0) 1 0)))
(def-h8-bitop-r-reg btst "BTST Rs, src"
  (set-reg-field ccr z (if (= (logand (ash val (- bit)) 1) 0) 1 0)))

(def-h8-bitop-r bld "BLD #imm:3, src" (set-reg-field ccr c (logand (ash val (- bit)) 1)))
(def-h8-bitop-r bild "BILD #imm:3, src" (set-reg-field ccr c (logxor (logand (ash val (- bit)) 1) 1)))
(def-h8-bitop-r band "BAND #imm:3, src" (set-reg-field ccr c (logand (reg-field ccr c) (logand (ash val (- bit)) 1))))
(def-h8-bitop-r biand "BIAND #imm:3, src" (set-reg-field ccr c (logand (reg-field ccr c) (logxor (logand (ash val (- bit)) 1) 1))))
(def-h8-bitop-r bor "BOR #imm:3, src" (set-reg-field ccr c (logior (reg-field ccr c) (logand (ash val (- bit)) 1))))
(def-h8-bitop-r bior "BIOR #imm:3, src" (set-reg-field ccr c (logior (reg-field ccr c) (logxor (logand (ash val (- bit)) 1) 1))))
(def-h8-bitop-r bxor "BXOR #imm:3, src" (set-reg-field ccr c (logxor (reg-field ccr c) (logand (ash val (- bit)) 1))))
(def-h8-bitop-r bixor "BIXOR #imm:3, src" (set-reg-field ccr c (logxor (reg-field ccr c) (logxor (logand (ash val (- bit)) 1) 1))))

;;; ---- H8S @aa:16 and @aa:32 bit-operation prefixes (6A10, 6A18, 6A30, 6A38)

(defh8fn exec-bitop-r ((ea (unsigned-byte 32)) (opw (unsigned-byte 16)))
  (let* ((val (mcall rd8 ea))
         (hi (ash opw -8))
         (n2 (logand (ash opw -4) #xF))
         (inv (ash n2 -3))
         (imm (logand n2 7)))
    (cond
      ((= hi #x73) (set-reg-field ccr z (if (= (logand (ash val (- imm)) 1) 0) 1 0)))
      ((= hi #x63)
       (let ((b (logand (mcall r8 n2) 7)))
         (set-reg-field ccr z (if (= (logand (ash val (- b)) 1) 0) 1 0))))
      ((= hi #x77) (set-reg-field ccr c (logxor (logand (ash val (- imm)) 1) inv)))
      ((= hi #x76) (set-reg-field ccr c (logand (reg-field ccr c) (logxor (logand (ash val (- imm)) 1) inv))))
      ((= hi #x74) (set-reg-field ccr c (logior (reg-field ccr c) (logxor (logand (ash val (- imm)) 1) inv))))
      ((= hi #x75) (set-reg-field ccr c (logxor (reg-field ccr c) (logxor (logand (ash val (- imm)) 1) inv))))
      (t (raise :illegal)))
    0))

(defh8fn exec-bitop-rw ((ea (unsigned-byte 32)) (opw (unsigned-byte 16)))
  (let* ((val (mcall rd8 ea))
         (hi (ash opw -8))
         (n2 (logand (ash opw -4) #xF))
         (inv (ash n2 -3))
         (imm (logand n2 7))
         (res val))
    (cond
      ((= hi #x70) (setq res (logior val (ash 1 imm))))
      ((= hi #x60) (setq res (logior val (ash 1 (logand (mcall r8 n2) 7)))))
      ((= hi #x71) (setq res (logxor val (ash 1 imm))))
      ((= hi #x61) (setq res (logxor val (ash 1 (logand (mcall r8 n2) 7)))))
      ((= hi #x72) (setq res (logand val (wrap 8 (lognot (ash 1 imm))))))
      ((= hi #x62) (setq res (logand val (wrap 8 (lognot (ash 1 (logand (mcall r8 n2) 7)))))))
      ((= hi #x67)
       (let ((cbit (logxor (reg-field ccr c) inv)))
         (setq res (if (= cbit 1) (logior val (ash 1 imm)) (logand val (wrap 8 (lognot (ash 1 imm))))))))
      (t (raise :illegal)))
    (mcall wr8 ea res)
    0))

(defh8 bitop.a16.r (:doc "H8S read-only bitop on @aa:16")
  (let* ((ea (mcall abs16-addr (mcall fetch16))) (opw (mcall fetch16)))
    (mcall exec-bitop-r ea opw)))
(defh8 bitop.a16.rw (:doc "H8S read-modify-write bitop on @aa:16")
  (let* ((ea (mcall abs16-addr (mcall fetch16))) (opw (mcall fetch16)))
    (mcall exec-bitop-rw ea opw)))
(defh8 bitop.a32.r (:doc "H8S read-only bitop on @aa:32")
  (let* ((ea (addr-mask (mcall fetch32))) (opw (mcall fetch16)))
    (mcall exec-bitop-r ea opw)))
(defh8 bitop.a32.rw (:doc "H8S read-modify-write bitop on @aa:32")
  (let* ((ea (addr-mask (mcall fetch32))) (opw (mcall fetch16)))
    (mcall exec-bitop-rw ea opw)))
