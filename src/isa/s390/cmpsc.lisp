;;;; cmpsc.lisp - COMPRESSION CALL: static-dictionary Ziv-Lempel compression and expansion.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [ZPOP] 7-185 to 7-196 and appendix D (the dictionaries). R0 has the symbol's size, the direction, the format of
;;;; the sibling descriptors and the symbol translation; R1 the dictionary, the offset of the translation table and
;;;; the number of the first bit in the compressed data.
;;;;
;;;; Order preservation, entropy encoding and zero padding are facilities of their own that this CPU does not have
;;;; (STFLE bits off): their bits of R0 are ignored, as the manual says of a CPU without them. Where it leaves a
;;;; choice to the model, here: every child found is examined, whatever its examine-child bit; after a child whose
;;;; further characters do not match, the search goes on with the next one; ACT and D of an alphabet entry count as
;;;; zero; a count beyond its range is a data exception.

(in-package :isa.s390)

(defmacro cmpsc-byte (e k) "byte K of the doubleword entry E, 0 the leftmost" `(wrap 8 (ash ,e (- (* 8 ,k) 56))))

;; entry C of the compression dictionary, a child whose first character matched: its other characters (up to 4, one
;; when it has several children) against the operand from character POS on -> 1 when all are there, NEW then the
;; position after them
(defmacro cmpsc-try (c pos)
  `(let* ((e (with-ar 1 (mem 64 (ea+ dict (* 8 ,c))))) (cct (bit-field e 61 3))
          (act (if (< cct 2) (bit-field e 53 3) (bit-at e 53))) (ok 1))
     (declare (type (unsigned-byte 64) e))
     (when (> act 4) (data-exception 0))
     (when (> act (- l2 ,pos)) (setq ok 0))
     (dotimes (k act)
       (when (and (= ok 1) (/= (with-ar r2 (mem 8 (ea+ a2 (+ ,pos k)))) (cmpsc-byte e (+ 3 k)))) (setq ok 0)))
     (when (= ok 1) (setq found 1 entry e sym ,c new (+ ,pos act)))
     ok))

(defmacro cmpsc-compress ()
  '(loop while (= cc 4) do
     (cond ((= l2 0) (setq cc 0))
           ((< (- (* 8 (min l1 64)) cbn) size) (setq cc 1))
           ((>= total +unit+) (setq cc 3))
           (t
            (let* ((sym (with-ar r2 (mem 8 a2))) (entry (with-ar 1 (mem 64 (ea+ dict (* 8 sym))))) (new 1) (more 1) (alpha 1))
              (declare (type (unsigned-byte 64) entry) (type (unsigned-byte 32) sym new))
              (loop while (= more 1) do
                (let* ((cct (bit-field entry 61 3)) (cptr (bit-field entry 40 13)) (pos new) (found 0)
                       (d (if (= alpha 1) 0 (if (= cct 1) (bit-field entry 53 3) (bit-at entry 53))))
                       (kids (- 5 d)))         ; the child characters there is room for
                  (declare (type (unsigned-byte 32) pos) (type (unsigned-byte 8) d kids found cct))
                  (when (and (> cct 0) (< pos l2))
                    (when (or (and (= cct 1) (> d 4)) (and (> cct 1) (> cct (+ kids 1)))) (data-exception 0))
                    (let ((c (with-ar r2 (mem 8 (ea+ a2 pos)))))
                      (dotimes (k (min cct kids))
                        (when (and (= found 0) (= (cmpsc-byte entry (+ 3 d k)) c))
                          (cmpsc-child (+ cptr k))))
                      ;; the count one above the room: a sibling descriptor follows the last of them
                      (when (> cct kids)
                        (let ((sd (+ cptr kids)) (again 1) (seen kids))
                          (declare (type (unsigned-byte 32) sd seen))
                          (loop while (and (= found 0) (= again 1)) do
                            (when (> seen 260) (data-exception 0))
                            (let* ((s (with-ar 1 (mem 64 (ea+ dict (* 8 sd)))))
                                   (s2 (if (= f1 1) (with-ar 1 (mem 64 (ea+ dict (+ (ash 8 size) (* 8 sd))))) 0))
                                   (sct (if (= f1 1) (bit-field s 60 4) (bit-field s 61 3)))
                                   (full (if (= f1 1) 14 7)) (n 0))
                              (declare (type (unsigned-byte 64) s s2) (type (unsigned-byte 8) sct full n))
                              (when (and (= f1 1) (= sct 0)) (data-exception 0))
                              (setq again (if (= sct (if (= f1 1) 15 0)) 1 0))
                              (setq n (if (= again 1) full sct))
                              (dotimes (k n)
                                (when (and (= found 0)
                                           (= c (cond ((= f1 0) (cmpsc-byte s (+ 1 k)))
                                                      ((< k 6) (cmpsc-byte s (+ 2 k)))
                                                      (t (cmpsc-byte s2 (- k 6))))))
                                  (cmpsc-child (+ sd 1 k))))
                              (setq sd (+ sd 1 full) seen (+ seen full))))))))
                  (setq alpha 0 more found)))
              ;; the symbol's bits from bit CBN of the first operand on; the bits beside them stay
              (let* ((out (if (= translate 1) (with-ar 1 (mem 16 (ea+ dict (+ offset (* 2 sym))))) sym))
                     (n (ash (+ cbn size 7) -3)) (sh (- (* 8 n) cbn size)) (old 0))
                (declare (type (unsigned-byte 32) old out) (type (unsigned-byte 8) n sh))
                (with-ar r1
                  (dotimes (k n) (setq old (wrap 32 (logior (ash old 8) (mem 8 (ea+ a1 k))))))
                  (setq old (logior (logand old (logxor #xFFFFFFFF (wrap 32 (ash (- (ash 1 size) 1) sh))))
                                    (wrap 32 (ash (logand out (- (ash 1 size) 1)) sh))))
                  (dotimes (k n) (set-mem 8 (ea+ a1 k) (wrap 8 (ash old (- (* 8 (- (- n 1) k))))))))
                (cmpsc-advance a1 l1))
              (step+ a2 new) (decf l2 new) (incf total new))))))

(defmacro cmpsc-child (c)
  `(let ((child ,c)) (cmpsc-try child (+ pos 1)) nil))
(defmacro cmpsc-advance (a l)
  "one symbol of the compressed operand done: the whole bytes into its address A and length L, the rest into CBN"
  `(let* ((bits (+ cbn size)) (whole (ash bits -3)))
     (step+ ,a whole) (decf ,l whole) (setq cbn (logand bits 7))))

(defmacro cmpsc-expand ()
  '(loop while (= cc 4) do
     (cond ((< (- (* 8 (min l2 64)) cbn) size) (setq cc 0))
           ((= l1 0) (setq cc 1))
           ((>= total +unit+) (setq cc 3))
           (t
            (let* ((n (ash (+ cbn size 7) -3)) (sh (- (* 8 n) cbn size)) (w 0) (sym 0) (len 1))
              (declare (type (unsigned-byte 32) w sym len) (type (unsigned-byte 8) n sh))
              (with-ar r2 (dotimes (k n) (setq w (wrap 32 (logior (ash w 8) (mem 8 (ea+ a2 k)))))))
              (setq sym (logand (ash w (- sh)) (- (ash 1 size) 1)))
              (if (< sym 256)
                  (with-ar r1 (set-mem 8 a1 sym))
                  (let* ((e (with-ar 1 (mem 64 (ea+ dict (* 8 sym))))) (psl (bit-field e 61 3)) (steps 0))
                    (declare (type (unsigned-byte 64) e) (type (unsigned-byte 32) steps))
                    (setq len (if (= psl 0) (bit-field e 56 3) (+ psl (wrap 8 e))))
                    (when (or (= len 0) (> psl 5)) (data-exception 0))
                    (if (< l1 len)
                        (setq cc 1)
                        (progn
                          ;; each preceded entry gives its characters at its offset, the unpreceded one at the end
                          ;; of the chain its own at the beginning
                          (loop while (> psl 0) do
                            (with-ar r1 (dotimes (k psl) (set-mem 8 (ea+ a1 (+ (wrap 8 e) k)) (cmpsc-byte e (+ 2 k)))))
                            (incf steps)
                            (setq e (with-ar 1 (mem 64 (ea+ dict (* 8 (bit-field e 48 13))))) psl (bit-field e 61 3))
                            (when (or (> psl 5) (> steps 260)) (data-exception 0)))
                          (when (= (bit-field e 56 3) 0) (data-exception 0))
                          (with-ar r1 (dotimes (k (bit-field e 56 3)) (set-mem 8 (ea+ a1 k) (cmpsc-byte e (+ 1 k)))))))))
              (when (= cc 4)
                (step+ a1 len) (decf l1 len) (incf total len)
                (cmpsc-advance a2 l2)
                ;; an expansion that fills the first operand ends it, but the end of both is condition code 0
                (when (and (= l1 0) (>= (- (* 8 (min l2 64)) cbn) size)) (setq cc 1))))))))

(defs390 cmpsc (:since :esa390) (:doc "Compression Call")
  (even-pairs)
  (a64 ((cdss (bit-field (g64 0) 12 4)) (size (+ cdss 8)) (f1 (bit-at (g64 0) 9)) (expand (bit-at (g64 0) 8))
        (translate (bit-at (g64 0) 16)) (dict (logand (la-of 1) #xFFFFFFFFFFFFF000))
        (offset (ash (bit-field (g64 1) 3 9) 7)) (cbn (logand (g64 1) 7))
        (a1 (la-of r1)) (l1 (len-of (odd r1))) (a2 (la-of r2)) (l2 (len-of (odd r2))) (total 0) (cc 4))
    (declare (ignorable f1 translate offset))
    (when (or (= cdss 0) (> cdss 5)) (raise :specification))
    (if (= expand 1) (cmpsc-expand) (cmpsc-compress))
    (set-la r1 a1) (set-len (odd r1) l1)
    (set-la r2 a2) (set-len (odd r2) l2)
    (set-g64 1 (logior (logand (g64 1) #xFFFFFFFFFFFFFFF8) cbn))
    (set-cc cc)))
