;;;; aesstep.lisp - the steps of AES ([FIPS197]): one round on the four columns of a block (core/step.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The state is four words, a column each, its row 0 in the low byte. The hosts cut the work differently: x86 adds a
;;;; round's key behind the round (AESENC, AESENCLAST), A64 before SubBytes (AESE) and has MixColumns alone (AESMC). Both
;;;; cuts stand here, and AES-ROUNDS takes the one that the build found; without any, the first, whose text is the tables.
;;;; Decryption is the equivalent inverse cipher ([FIPS197] 5.3.5), whose keys have InvMixColumns in them.

(in-package :core)

;; one round of a column at once: the bytes that S-box and MixColumns make of a byte in row R, as a word, for the four rows;
;; and for InvSubBytes and InvMixColumns
(defmacro aes-column-tables (box &rest names)
  `(progn
     (declaim (type (simple-array (unsigned-byte 32) (256)) ,@(mapcar #'first names)))
     ,@(loop for (name . factors) in names
             collect `(defvar ,name
                        (let ((v (make-array 256 :element-type '(unsigned-byte 32))))
                          (dotimes (i 256 v)
                            (setf (aref v i) (logior ,@(loop for f in factors for k from 0 by 8
                                                             collect `(ash (aes-gf-mul (aref ,box i) ,f) ,k))))))))))
(aes-column-tables *aes-sbox* (*aes-te0* 2 1 1 3) (*aes-te1* 3 2 1 1) (*aes-te2* 1 3 2 1) (*aes-te3* 1 1 3 2))
(aes-column-tables *aes-inv-sbox* (*aes-td0* 14 9 13 11) (*aes-td1* 11 14 9 13) (*aes-td2* 13 11 14 9) (*aes-td3* 9 13 11 14))

;; a column of the result: row R's byte of the column that ShiftRows brings there, through a table for each row
(defmacro aes-column (tables c0 c1 c2 c3)
  (flet ((row (c k) `(logand (ash ,c ,(- (* 8 k))) #xFF)))
    `(logxor ,@(loop for c in (list c0 c1 c2 c3) for k from 0
                     collect (ecase tables
                               (:round `(aref ,(nth k '(*aes-te0* *aes-te1* *aes-te2* *aes-te3*)) ,(row c k)))
                               (:unround `(aref ,(nth k '(*aes-td0* *aes-td1* *aes-td2* *aes-td3*)) ,(row c k)))
                               (:sub `(ash (the (unsigned-byte 32) (aref *aes-sbox* ,(row c k))) ,(* 8 k)))
                               (:unsub `(ash (the (unsigned-byte 32) (aref *aes-inv-sbox* ,(row c k))) ,(* 8 k))))))))

(defmacro define-aes-steps (tables last-tables order (round last key-sub mix))
  "a direction of the cipher, ORDER the columns that the rows of result column 0 come from"
  (let ((s '(s0 s1 s2 s3)) (k '(k0 k1 k2 k3)))
    (flet ((columns (tables s) (loop for c below 4 collect `(aes-column ,tables ,@(loop for o in order collect (nth (mod (+ c o) 4) s))))))
      `(progn
         ;; x86's cut: SubBytes, ShiftRows, MixColumns, then the key; the last round has no MixColumns
         (define-step ,round (32 ,s ,k) (values ,@(loop for c in (columns tables s) for x in k collect `(logxor ,c ,x))))
         (define-step ,last (32 ,s ,k) (values ,@(loop for c in (columns last-tables s) for x in k collect `(logxor ,c ,x))))
         ;; A64's: the key, then SubBytes and ShiftRows; and MixColumns alone
         (define-step ,key-sub (32 ,s ,k)
           (let ,(loop for a in s for b in k collect `(,a (logxor ,a ,b)))
             (declare (type (unsigned-byte 32) ,@s))
             (values ,@(columns last-tables s))))
         (define-step ,mix (32 ,s)
           (values ,@(loop for a in s
                           collect `(logxor ,@(loop for r below 4
                                                    collect `(aref ,(nth r (if (eq tables :round) '(*aes-te0* *aes-te1* *aes-te2* *aes-te3*)
                                                                               '(*aes-td0* *aes-td1* *aes-td2* *aes-td3*)))
                                                                   (aref ,(if (eq tables :round) '*aes-inv-sbox* '*aes-sbox*)
                                                                         (logand (ash ,a ,(* -8 r)) #xFF))))))))))))
(define-aes-steps :round :sub (0 1 2 3) (aes-round aes-last aes-key-sub aes-mix))
(define-aes-steps :unround :unsub (0 3 2 1) (aes-unround aes-unlast aes-key-unsub aes-unmix))

;; the BLOCKS, each a list of the variables of its four columns, through the NR rounds of the key schedule RK, words; INVERSE
;; with the keys of the equivalent inverse cipher. Each round is begun on all blocks before the next: an instruction's
;; result takes a few cycles, in which others start
(eval-when (:compile-toplevel :load-toplevel :execute) (export 'aes-rounds))
(define-step-macro aes-rounds (blocks rk nr &optional inverse)
  (destructuring-bind (round last key-sub mix)
      (if inverse '(aes-unround aes-unlast aes-key-unsub aes-unmix) '(aes-round aes-last aes-key-sub aes-mix))
    (let ((k (loop repeat 4 collect (gensym "K"))) (r (gensym "R")))
      (labels ((key () `(setq ,@(loop for v in k for i from 0 append `(,v (aref ,rk (+ (* 4 ,r) ,i))))))
               (all (&rest steps)
                 (loop for b in blocks
                       append (loop for (s . more) in steps collect `(multiple-value-setq ,b (,s ,@b ,@more)))))
               (add () (loop for b in blocks collect `(setq ,@(loop for v in b for x in k append `(,v (logxor ,v ,x)))))))
        `(let (,@(mapcar (lambda (v) (list v 0)) k) (,r 0))
           (declare (type (unsigned-byte 32) ,@k ,r))
           (if-step ,key-sub
             (progn
               (loop while (< (+ ,r 1) ,nr) do
                 ,(key) ,@(all (cons key-sub k) (list mix)) (setq ,r (+ ,r 1)))
               ,(key) ,@(all (cons key-sub k)) (setq ,r (+ ,r 1))
               ,(key) ,@(add))
             (progn
               ,(key) ,@(add) (setq ,r (+ ,r 1))
               (loop while (< ,r ,nr) do
                 ,(key) ,@(all (cons round k)) (setq ,r (+ ,r 1)))
               ,(key) ,@(all (cons last k)))))))))
