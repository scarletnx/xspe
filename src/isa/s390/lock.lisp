;;;; lock.lisp - interlocked updates of several operands: COMPARE AND SWAP AND STORE, PERFORM LOCKED OPERATION; guarded storage.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [ZPOP] 7-161 to 7-164 (CSST), 7-379 to 7-400 with figure 7-380 (PLO), 4-66 to 4-71 (guarded storage).
;;;; [QEMU] do_csst was read as the second source for CSST.

(in-package :isa.s390)

(defmacro mem= (a b n) "1 when the N bytes at A and at B are the same; N is 4, 8, 16 or 32"
  `(let ((same 1))
     (if (= ,n 4)
         (when (/= (mem 32 ,a) (mem 32 ,b)) (setq same 0))
         (dotimes (k (ash ,n -3))
           (when (/= (mem 64 (ea+ ,a (* 8 k))) (mem 64 (ea+ ,b (* 8 k)))) (setq same 0))))
     same))
(defmacro mem-copy (to from n)
  `(if (= ,n 4)
       (set-mem 32 ,to (mem 32 ,from))
       (dotimes (k (ash ,n -3)) (set-mem 64 (ea+ ,to (* 8 k)) (mem 64 (ea+ ,from (* 8 k)))))))

;; the field r1 is the architecture's R3; the parameter list, on a quadword, has the replacement at 0, the value to
;; store at 16
(defs390 csst (:since :zarch) (:doc "Compare and Swap and Store")
  (let* ((fc (wrap 8 (g64 0))) (sc (bit-field (g64 0) 8 8))
         (a1 (ea-bd b1 d1)) (a2 (ea-bd b2 d2)) (pl (logand (la-of 1) #xFFFFFFFFFFFFFFF0)))
    (declare (type (unsigned-byte 64) a1 a2 pl) (type (unsigned-byte 8) fc sc))
    (when (or (> fc 2) (> sc 4) (and (= fc 2) (= (logand r1 1) 1))) (raise :specification))
    (align-or-spec a1 (- (ash 4 fc) 1))
    (align-or-spec a2 (- (ash 1 sc) 1))
    (let* ((hi (if (= fc 0) (mem 32 a1) (mem 64 a1)))
           (lo (if (= fc 2) (mem 64 (ea+ a1 8)) 0))
           (same (cond ((= fc 0) (= hi (g32 r1))) ((= fc 1) (= hi (g64 r1)))
                       (t (and (= hi (g64 r1)) (= lo (g64 (odd r1))))))))
      (declare (type (unsigned-byte 64) hi lo))
      (if same
          (let ((st0 (with-ar 1 (mem 64 (ea+ pl 16)))) (st1 (with-ar 1 (mem 64 (ea+ pl 24)))))
            (with-ar 1 (probe-fetch pl (ash 4 fc)))
            (let ((v0 (with-ar 1 (mem 64 pl)))
                  (v1 (if (= fc 2) (with-ar 1 (mem 64 (ea+ pl 8))) 0)))
              (with-ar b2 (try-store a2))
              (if (= fc 0)
                  (set-mem 32 a1 (wrap 32 (ash v0 -32)))
                  (progn (set-mem 64 a1 v0)
                         (when (= fc 2) (set-mem 64 (ea+ a1 8) v1)))))
            (with-ar b2
              (cond ((= sc 0) (set-mem 8 a2 (bit-field st0 56 8)))
                    ((= sc 1) (set-mem 16 a2 (bit-field st0 48 16)))
                    ((= sc 2) (set-mem 32 a2 (bit-field st0 32 32)))
                    (t (set-mem 64 a2 st0)
                       (when (= sc 4) (set-mem 64 (ea+ a2 8) st1)))))
            (set-cc 0))
          (progn
            (cond ((= fc 0) (set-g32 r1 hi))
                  (t (set-g64 r1 hi) (when (= fc 2) (set-g64 (odd r1) lo))))
            (set-cc 1))))))

;;; ---- Perform Locked Operation -----------------------------------------------
;;;
;;; Function codes 0-23: six operations (compare and load, compare and swap, double compare and swap, compare and
;;; swap and store, ... and double store, ... and triple store) by four kinds of operand: 4 bytes in registers, 8 in
;;; the parameter list, 8 in registers, 16 in the list; 24-29 are the same six with 32 bytes in the list. 30-61 (the
;;; PLO-extension facility) have every address in the list. Offsets in the list are figure 7-380's.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun plo-pick (kind offsets)
    "the offset for KIND 0 to 4 out of the five OFFSETS"
    `(cond ,@(loop for o in offsets for i from 0
                   collect (list (if (= i 4) t `(= ,kind ,i)) o)))))

;; one of the operations 0 to 5 of KIND; -> the condition code
(defmacro plo-classic (op kind)
  `(let* ((size (cond ((= ,kind 0) 4) ((= ,kind 3) 16) ((= ,kind 4) 32) (t 8)))
          (inreg (or (= ,kind 0) (= ,kind 2)))
          (a2 (ea-bd b1 d1)) (a4 (ea-bd b2 d2)) (pl a4) (cc 0)
          (hi (if (= ,kind 0) (g32 r1) (g64 r1)))
          (cmp (ea+ pl ,(plo-pick kind '(0 8 0 0 0)))))
     (declare (type (unsigned-byte 64) a2 a4 pl hi cmp) (type (unsigned-byte 8) size cc))
     (when (and inreg (or (and (>= ,op 1) (= (logand r1 1) 1)) (and (= ,op 2) (= (logand r2 1) 1))))
       (raise :specification))
     (when (or (not inreg) (>= ,op 4)) (align-or-spec pl 7))
     (align-or-spec a2 (- size 1))
     ;; the fourth operand: D4(B4) with operands in registers and no more than four of them, else in the list
     (when (and (/= ,op 1) (or (not inreg) (>= ,op 4))) (setq a4 (s390-mask-addr cpu (with-ar b2 (mem 64 (ea+ pl 72))))))
     (when (/= ,op 1) (align-or-spec a4 (- size 1)))
     (if inreg
         (let ((cur (if (= ,kind 0) (mem 32 a2) (mem 64 a2))))
           (when (/= cur hi)
             (if (= ,kind 0) (set-g32 r1 cur) (set-g64 r1 cur))
             (setq cc 1)))
         (let ((same 1))
           (dotimes (k (ash size -3))
             (when (/= (mem 64 (ea+ a2 (* 8 k))) (with-ar b2 (mem 64 (ea+ cmp (* 8 k)))))
               (setq same 0)))
           (when (= same 0)
             (with-ar b2 (probe-store cmp size))
             (dotimes (k (ash size -3))
               (let ((w (mem 64 (ea+ a2 (* 8 k)))))
                 (with-ar b2 (set-mem 64 (ea+ cmp (* 8 k)) w))))
             (setq cc 1))))
     ;; the second comparison of the double form
     (when (and (= cc 0) (= ,op 2))
       (if inreg
           (let ((cur (with-ar b2 (if (= ,kind 0) (mem 32 a4) (mem 64 a4)))) (want (if (= ,kind 0) (g32 r2) (g64 r2))))
             (when (/= cur want)
               (if (= ,kind 0) (set-g32 r2 cur) (set-g64 r2 cur))
               (setq cc 2)))
           (let ((cmp3 (ea+ pl ,(plo-pick kind '(0 40 0 32 80)))))
             (with-ar b2 (when (= (mem= a4 cmp3 size) 0) (mem-copy cmp3 a4 size) (setq cc 2))))))
     (when (= cc 0)
       ;; every address is looked at before the first store
       (let* ((a6 (if (>= ,op 4) (s390-mask-addr cpu (with-ar b2 (mem 64 (ea+ pl 104)))) 0))
              (a8 (if (= ,op 5) (s390-mask-addr cpu (with-ar b2 (mem 64 (ea+ pl 136)))) 0)))
         (declare (type (unsigned-byte 64) a6 a8))
         (align-or-spec a6 (- size 1))
         (align-or-spec a8 (- size 1))
         (with-ar b2
           (cond ((= ,op 0)
                  (cond ((= ,kind 0) (set-g32 r2 (mem 32 a4)))
                        ((= ,kind 2) (set-g64 r2 (mem 64 a4)))
                        (t (mem-copy (ea+ pl ,(plo-pick kind '(0 40 0 32 32))) a4 size))))
                 ((= ,op 1) nil)
                 ((= ,op 2)
                  (cond ((= ,kind 0) (set-mem 32 a4 (g32 (odd r2))))
                        ((= ,kind 2) (set-mem 64 a4 (g64 (odd r2))))
                        (t (mem-copy a4 (ea+ pl ,(plo-pick kind '(0 56 0 48 112))) size))))
                 ((and (= ,op 3) (= ,kind 0)) (set-mem 32 a4 (g32 r2)))
                 ((and (= ,op 3) (= ,kind 2)) (set-mem 64 a4 (g64 r2)))
                 ((= ,op 3) (mem-copy a4 (ea+ pl ,(plo-pick kind '(0 56 0 48 80))) size))
                 ((= ,op 4)
                  (mem-copy a4 (ea+ pl ,(plo-pick kind '(60 56 56 48 112))) size)
                  (mem-copy a6 (ea+ pl ,(plo-pick kind '(92 88 88 80 144))) size))
                 (t
                  (mem-copy a4 (ea+ pl ,(plo-pick kind '(60 56 56 48 144))) size)
                  (mem-copy a6 (ea+ pl ,(plo-pick kind '(92 88 88 80 176))) size)
                  (mem-copy a8 (ea+ pl ,(plo-pick kind '(124 120 120 112 208))) size))))
         (when (>= ,op 1)
           (cond ((= ,kind 0) (set-mem 32 a2 (g32 (odd r1))))
                 ((= ,kind 2) (set-mem 64 a2 (g64 (odd r1))))
                 (t (let ((from (ea+ pl ,(plo-pick kind '(0 24 0 16 32)))))
                      (dotimes (k (ash size -3))
                        (let ((w (with-ar b2 (mem 64 (ea+ from (* 8 k))))))
                          (set-mem 64 (ea+ a2 (* 8 k)) w)))))))))
     (set-cc cc)))

;; function codes 30-61: COUNT operands of SIZE bytes, addresses at 8n; the comparison values, or the data, from 64
(defmacro plo-list (what count size)
  "WHAT 0 compare all and swap all, 1 load, 2 store"
  `(with-ar b2
     (let* ((pl (ea-bd b2 d2)) (gap (max 8 ,size)) (bad 0))
       (declare (type (unsigned-byte 64) pl) (type (unsigned-byte 8) gap bad))
       (align-or-spec pl 7)
       (dotimes (i ,count)
         (let ((a (s390-mask-addr cpu (mem 64 (ea+ pl (* 8 i)))))) (align-or-spec a (- ,size 1))))
       (when (= ,what 0)
         (dotimes (i ,count)
           (when (= bad 0)
             (let ((a (s390-mask-addr cpu (mem 64 (ea+ pl (* 8 i))))) (v (ea+ pl (+ 64 (* i gap)))))
               (when (= (mem= a v ,size) 0) (mem-copy v a ,size) (setq bad (+ i 1)))))))
       (if (/= bad 0)
           (progn (set-mem 8 (ea+ pl 48) bad) (set-cc 2))
           (progn
             ;; the first operand's store is the last one
             (dotimes (j ,count)
               (let* ((i (if (= (+ j 1) ,count) 0 (+ j 1)))
                      (a (s390-mask-addr cpu (mem 64 (ea+ pl (* 8 i))))) (v (ea+ pl (+ 64 (* i gap)))))
                 (cond ((= ,what 1) (mem-copy v a ,size))
                       ((= ,what 2) (mem-copy a v ,size))
                       (t (mem-copy a (ea+ pl (+ 64 (* (+ i ,count) gap))) ,size)))))
             (when (= ,what 0) (set-cc 0)))))))

(defmacro plo-valid (body)
  "BODY for a function code FC that is no test; the word of R0 checked and the test bit answered"
  `(let ((fc (wrap 8 (g64 0))))
     (when (/= (bit-field (g64 0) 9 23) 0) (raise :specification))
     (let ((valid ,(first body)))
       (if (= (bit-at (g64 0) 8) 1)
           (set-cc (if valid 0 3))
           (progn (unless valid (raise :specification)) ,@(rest body))))))

(defs390 plo (:since :esa390) (:until :esa390) (:doc "Perform Locked Operation")
  ;; the 8-byte operands in registers and the 16-byte ones are z/Architecture's
  (plo-valid ((and (<= fc 21) (< (logand fc 3) 2))
              (let ((op (ash fc -2)) (kind (logand fc 3))) (plo-classic op kind)))))

(defs390 plo (:since :zarch) (:doc "Perform Locked Operation")
  (plo-valid ((<= fc 61)
              (cond ((< fc 24) (let ((op (ash fc -2)) (kind (logand fc 3))) (plo-classic op kind)))
                    ((< fc 30) (let ((op (- fc 24)) (kind 4)) (plo-classic op kind)))
                    (t (let* ((what (cond ((< fc 38) 0) ((< fc 49) 1) (t 2)))
                              (count (cond ((< fc 38) (+ 3 (ash (- fc 30) -2)))
                                           ((or (= fc 38) (= fc 49)) 1)
                                           ((< fc 41) 2)
                                           ((< fc 49) (+ 3 (ash (- fc 41) -2)))
                                           (t (+ 2 (ash (- fc 50) -2)))))
                              (size (cond ((< fc 38) (ash 4 (logand (- fc 30) 3)))
                                          ((or (= fc 38) (= fc 40) (= fc 49)) 32)
                                          ((= fc 39) 16)
                                          ((< fc 49) (ash 4 (logand (- fc 41) 3)))
                                          (t (ash 4 (logand (- fc 50) 3))))))
                         (declare (type (unsigned-byte 8) what count size))
                         (plo-list what count size)))))))

;;; ---- Guarded storage --------------------------------------------------------

(defmacro gs-enabled () "the guarded-storage-facility-enablement control, bit 59 of CR2" '(= (bit-at (reg cr 2) 4) 1))

(defs390 lgsc (:since :zarch) (:doc "Load Guarded Storage Controls")
  (let ((a (ea-xby x2 b1 dl dh)))
    (unless (gs-enabled) (raise :special-operation))
    (let ((d (mem 64 (ea+ a 8))) (m (mem 64 (ea+ a 16))) (p (mem 64 (ea+ a 24))))
      (setf (s390-gsd cpu) d (s390-gssm cpu) m (s390-gsepla cpu) p))))
(defs390 stgsc (:since :zarch) (:doc "Store Guarded Storage Controls")
  (let ((a (ea-xby x2 b1 dl dh)))
    (unless (gs-enabled) (raise :special-operation))
    (probe-store a 32)
    (set-mem 64 a 0)
    (set-mem 64 (ea+ a 8) (s390-gsd cpu))
    (set-mem 64 (ea+ a 16) (s390-gssm cpu))
    (set-mem 64 (ea+ a 24) (s390-gsepla cpu))))

(defmacro guarded-load (v a cause)
  "R1 takes the address V fetched from A, unless V is in a guarded section: then the event's parameter list is stored
   and control goes to its handler, R1 as it was"
  `(let* ((v ,v) (gsd (s390-gsd cpu)) (gsc (logand gsd 63)))
     (declare (type (unsigned-byte 64) v gsd) (type (unsigned-byte 6) gsc))
     ;; a characteristic outside 25 to 56 is unpredictable: no section is guarded here
     (if (and (gs-enabled) (>= gsc 25) (<= gsc 56)
              (= (ash v (- gsc)) (ash gsd (- gsc)))
              (= (logand (ash (s390-gssm cpu) (- (logand (ash v (- 6 gsc)) 63) 63)) 1) 1))
         (let ((pl (s390-mask-addr cpu (s390-gsepla cpu))) (ia (insn-pc)))
           (declare (type (unsigned-byte 64) pl ia))
           ;; the addressing mode, the cause (bit 7: LLGFSG), the DAT bit with the address-space control
           (with-ar 0
             (probe-store pl 48)
             (set-mem 8 (ea+ pl 1) (cond ((= (s390-amode cpu) 64) 3) ((= (s390-amode cpu) 31) 1) (t 0)))
             (set-mem 8 (ea+ pl 2) ,cause)
             (set-mem 8 (ea+ pl 3) (logior (ash (bit-at (s390-psw-hi cpu) 58) 6)
                                           (ash (bit-field (s390-psw-hi cpu) 46 2) 4)))
             (set-mem 8 pl 0)
             (set-mem 32 (ea+ pl 4) 0)
             (set-mem 64 (ea+ pl 16) ia)
             (set-mem 64 (ea+ pl 24) ,a)
             (set-mem 64 (ea+ pl 32) v)
             (set-mem 64 (ea+ pl 40) ia)
             (branch-to (s390-mask-addr cpu (mem 64 (ea+ pl 8))))))
         (set-g64 r1 v))))

(defs390 lgg (:since :zarch) (:doc "Load Guarded (64)")
  (let ((a (ea-xby x2 b1 dl dh)))
    (align-or-spec a 7)
    (guarded-load (s390-mask-addr cpu (mem 64 a)) a 0)))
(defs390 llgfsg (:since :zarch) (:doc "Load Logical and Shift Guarded (64<-32)")
  (let ((a (ea-xby x2 b1 dl dh)))
    (align-or-spec a 3)
    ;; shifted by the designation's GLS field, by nothing when the facility is not enabled
    (guarded-load (s390-mask-addr cpu (wrap 64 (ash (mem 32 a) (if (gs-enabled) (bit-field (s390-gsd cpu) 8 3) 0)))) a 1)))
