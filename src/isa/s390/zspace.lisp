;;;; zspace.lisp - moves between address spaces and with keys of their own: MVCP, MVCS, MVCK, MVCSK, MVCDK, MVCOS, MVPG.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Source: [ZPOP] 10-64 to 10-76. The operands are translated here (zdat.lisp) by the space and with the access key that
;;;; the instruction names, whatever the machine does with the operands of the other instructions. Both operands are
;;;; checked for their whole length before a byte moves; the bytes move left to right, one at a time, by absolute address.
;;;;
;;;; The storage-key-removal facility is not installed. MOVE PAGE has the move-page-and-set-key facility in
;;;; z/Architecture. When both its operands are at fault, the second one's exception or condition code 2 is taken.
;;;; Expanded storage (PAGE IN, PAGE OUT) is a facility that this CPU does not have: an operation exception (10-76).

(in-package :isa.s390)

(defun z-move (cpu sp1 asce1 a1 key1 sp2 asce2 a2 key2 n z)
  "move N bytes, 0 to 4096, to A1 of the space SP1 with key KEY1 from A2 of SP2 with KEY2; nothing moves when the
   exception of an operand is set"
  (declare (type s390 cpu) (type (unsigned-byte 3) sp1 sp2) (type (unsigned-byte 64) asce1 a1 asce2 a2)
           (type (unsigned-byte 4) key1 key2) (type (unsigned-byte 16) n) (type (unsigned-byte 1) z))
  (let ((l1 (- 4096 (logand a1 4095))) (l2 (- 4096 (logand a2 4095))) (p1 0) (q1 0) (p2 0) (q2 0))
    (declare (type (unsigned-byte 16) l1 l2) (type (unsigned-byte 64) p1 q1 p2 q2))
    (when (= n 0) (return-from z-move nil))
    (setq p2 (z-access cpu sp2 asce2 a2 +acc-fetch+ key2 z))
    (when (= p2 +z-no+) (return-from z-move nil))
    (when (> n l2)
      (setq q2 (z-access cpu sp2 asce2 (s390-mask-addr cpu (wrap 64 (+ a2 l2))) +acc-fetch+ key2 z))
      (when (= q2 +z-no+) (return-from z-move nil)))
    (setq p1 (z-access cpu sp1 asce1 a1 +acc-store+ key1 z))
    (when (= p1 +z-no+) (return-from z-move nil))
    (when (> n l1)
      (setq q1 (z-access cpu sp1 asce1 (s390-mask-addr cpu (wrap 64 (+ a1 l1))) +acc-store+ key1 z))
      (when (= q1 +z-no+) (return-from z-move nil)))
    (dotimes (i n)
      (z-abs-write cpu (if (< i l1) (+ p1 i) (+ q1 (- i l1))) 8
                   (z-abs-read cpu (if (< i l2) (+ p2 i) (+ q2 (- i l2))) 8))))
  nil)

(defmacro specified-key (g) "bits 56-59 of G as an access key, which a problem program's PSW-key mask must allow"
  `(let ((k (bit-field ,g 4 4)))
     (when (and (= (psw-bit 15) 1) (= (bit-at (reg cr 3) (- 31 k)) 0)) (raise :privileged))
     k))
(defmacro true-length (r) `(if (= (s390-amode cpu) 64) (g64 ,r) (logand (g64 ,r) #xFFFFFFFF)))
(defmacro move-current (a1 ar1 key1 a2 ar2 key2 n)
  "a move within the program's own space, its access registers AR1 and AR2"
  `(let* ((sp (z-space cpu)) (c2 (z-current-asce sp ,ar2 0 ,a2)) (c1 (z-current-asce sp ,ar1 1 ,a1)))
     (z-move cpu sp c1 ,a1 ,key1 sp c2 ,a2 ,key2 ,n (z-mode))
     (x-exit)))

(defmacro def-move-space (name doc to-primary)
  `(defs390 ,name (:since :s370xa) (:doc ,doc)
     (when (or (= (psw-bit 5) 0) (= (cr32-bit 0 5) 0) (= (z-space cpu) +sp-ar+) (= (z-space cpu) +sp-home+))
       (raise :special-operation))
     (let* ((k (specified-key (g64 r2))) (len (true-length r1)) (a1 (ea-bd b1 d1)) (a2 (ea-bd b2 d2)) (pk (z-psw-key))
            (n (if (> len 256) 256 (logand len 511))))
       ,(if to-primary
            '(z-move cpu +sp-primary+ (reg cr 1) a1 pk +sp-secondary+ (reg cr 7) a2 k n (z-mode))
            '(z-move cpu +sp-secondary+ (reg cr 7) a1 k +sp-primary+ (reg cr 1) a2 pk n (z-mode)))
       (x-exit)
       (set-cc (if (> len 256) 3 0)))))
(def-move-space mvcp "Move to Primary" t)
(def-move-space mvcs "Move to Secondary" nil)

(defs390 mvck (:since :s370xa) (:doc "Move with Key: the source's")
  (let* ((k (specified-key (g64 r2))) (len (true-length r1)) (a1 (ea-bd b1 d1)) (a2 (ea-bd b2 d2))
         (n (if (> len 256) 256 (logand len 511))))
    (when (/= n 0) (move-current a1 b1 (z-psw-key) a2 b2 k n))
    (set-cc (if (> len 256) 3 0))))
(defs390 mvcsk (:since :esa390) (:doc "Move with Source Key")
  (let ((k (specified-key (g64 1))) (a1 (ea-bd b1 d1)) (a2 (ea-bd b2 d2)))
    (move-current a1 b1 (z-psw-key) a2 b2 k (+ (logand (g64 0) 255) 1))))
(defs390 mvcdk (:since :esa390) (:doc "Move with Destination Key")
  (let ((k (specified-key (g64 1))) (a1 (ea-bd b1 d1)) (a2 (ea-bd b2 d2)))
    (move-current a1 b1 k a2 b2 (z-psw-key) (+ (logand (g64 0) 255) 1))))

(defs390 mvcos (:since :zarch) (:doc "Move with Optional Specifications: GR0 has the space and the key of each operand")
  ;; an operand-access control: bits 0-3 the key, 8-9 the space, 14 the key's validity, 15 the space's
  (let* ((c1 (bit-field (g64 0) 16 16)) (c2 (logand (g64 0) #xFFFF)) (len (g64 r1)) (own (z-space cpu)) (pk (z-psw-key))
         (s1 (if (= (bit-at c1 0) 1) (bit-field c1 6 2) (logand own 3))) (s2 (if (= (bit-at c2 0) 1) (bit-field c2 6 2) (logand own 3)))
         (k1 (if (= (bit-at c1 1) 1) (bit-field c1 12 4) pk)) (k2 (if (= (bit-at c2 1) 1) (bit-field c2 12 4) pk))
         (a1 (ea-bd b1 d1)) (a2 (ea-bd b2 d2)))
    (setq len (true-length r1))
    (when (or (= (psw-bit 5) 0)
              (and (= (logand c1 #xC1) #xC1) (= (psw-bit 15) 1))
              (and (= (cr32-bit 0 5) 0) (or (= s1 +sp-secondary+) (= s2 +sp-secondary+))))
      (raise :special-operation))
    (when (and (= (psw-bit 15) 1)
               (or (= (bit-at (reg cr 3) (- 31 k1)) 0) (= (bit-at (reg cr 3) (- 31 k2)) 0)))
      (raise :privileged))
    (when (/= len 0)
      (let* ((d2 (z-current-asce s2 b2 0 a2)) (d1 (z-current-asce s1 b1 1 a1)))
        (z-move cpu s1 d1 a1 k1 s2 d2 a2 k2 (if (> len 4096) 4096 (logand len 8191)) 1)
        (x-exit)))
    (set-cc (if (> len 4096) 3 0))))

(defmacro move-page-fault () "the exception stands; a translation's identification says that MOVE PAGE had it ([ZPOP] 3-78)"
  '(progn (when (or (= (s390-exc cpu) +exc-page+) (= (s390-exc cpu) +exc-segment+) (>= (s390-exc cpu) +exc-region-first+))
            (setf (s390-teid cpu) (logior (s390-teid cpu) 4)))
          (return-from s390-sem 0)))
(defs390 mvpg (:since :esa390) (:doc "Move Page: CC 1 and 2 an invalid page of operand 1 and 2, when GR0 bit 55 asks for them")
  (let* ((g (g64 0)) (kfc (bit-field g 10 3)) (cco (bit-at g 8)) (pk (z-psw-key)) (sp (z-space cpu))
         (a1 (logand (s390-mask-addr cpu (g64 r1)) #xFFFFFFFFFFFFF000)) (a2 (logand (s390-mask-addr cpu (g64 r2)) #xFFFFFFFFFFFFF000))
         (key (bit-field g 4 4)))
    (when (or (/= (bit-field g 13 3) 0) (= kfc 3) (> kfc (feature-case (:g64 5) (t 2)))) (raise :specification))
    (when (= (psw-bit 15) 1)
      (when (>= kfc 4) (raise :privileged))
      (when (and (/= kfc 0) (= (bit-at (reg cr 3) (- 31 key)) 0)) (raise :privileged)))
    (setf (s390-oaid cpu) (logior (ash r1 4) r2))
    (let* ((c2 (z-current-asce sp r2 0 a2)) (p2 (z-access cpu sp c2 a2 +acc-fetch+ (if (= kfc 2) key pk) (z-mode))) (p1 0) (c1 0))
      (declare (type (unsigned-byte 64) p1 p2 c1))
      (when (/= (s390-exc cpu) 0)
        (when (and (= (s390-exc cpu) +exc-page+) (= cco 1)) (setf (s390-exc cpu) 0) (set-cc 2) (return-from s390-sem 0))
        (move-page-fault))
      (setq c1 (z-current-asce sp r1 1 a1) p1 (z-access cpu sp c1 a1 +acc-store+ (if (= kfc 1) key (if (>= kfc 4) 0 pk)) (z-mode)))
      (when (/= (s390-exc cpu) 0)
        (when (and (= (s390-exc cpu) +exc-page+) (= cco 1)) (setf (s390-exc cpu) 0) (set-cc 1) (return-from s390-sem 0))
        (move-page-fault))
      (dotimes (i 512) (z-abs-write cpu (+ p1 (* 8 i)) 64 (z-abs-read cpu (+ p2 (* 8 i)) 64)))
      (cond ((= kfc 4) (z-set-key p1 (logand g #xFE)))
            ((= kfc 5) (z-set-key p1 (logior (logand (z-key p2) #xF8) (logand g 6)))))
      (set-cc 0))))

(defmacro def-expanded-storage (name doc)
  `(defs390 ,name (:since :s370xa) (:doc ,doc) (raise :illegal)))
(def-expanded-storage pgin "Page In: no expanded storage, an operation exception")
(def-expanded-storage pgout "Page Out: no expanded storage, an operation exception")
