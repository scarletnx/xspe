;;;; zint.lisp - the interruptions of ESA/390 and z/Architecture: what is stored, which PSW is loaded.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Locations and codes by hand from [ZPOP] 3-74 to 3-79, 6-2 to 6-16 and [ESAPOP] 3-42 to 3-47. NEXT runs T1 and then
;;;; takes the interruption.

(in-package :isa.s390)

(defun w64 (a &rest v) (dolist (x v) (s390-store 64 a x) (incf a 8)))
(defun w32 (a &rest v) (dolist (x v) (s390-store 32 a x) (incf a 4)))
(w64 #x1B0 #x0000000180000000 #x3100 #x0000000180000000 #x3200 #x0000000180000000 #x3300 0 0 #x0000000180000000 #x3500)
(w64 #x1A0 #x0000000180000000 #x3000)
;; ESA/390's new PSWs: external, SVC, program, I/O
(w64 88 #x0008000080003100 #x0008000080003200 #x0008000080003300)
(w64 120 #x0008000080003500)

(defun check (name cpu want)
  (dolist (w want)
    (let ((got (t1-item cpu w)) (v (car (last w))))
      (unless (eql got v) (incf *t1-fails*) (format t "FAIL ~A ~S: got ~X want ~X~%" name (butlast w) got v)))))
(defun next (name form state want &key (model :zarch) exc (steps 1))
  (let ((cpu (t1 name form state (if exc `((:exc ,exc)) nil) :model model :steps steps)))
    (z-program-interrupt cpu (if (eq model :zarch) 1 0))
    (check name cpu want)))

;; suppression: the address after; the DXC at 147
(next 'data '(ap :l1 0 :l2 0 :b1 4 :d1 0 :b2 4 :d2 0) '((:g 4 #x7000) (:m 8 #x7000 0) (:cc 2) (:m 32 144 #xFFFFFFFF))
      '((:pc #x3300) (:exc 0) (:am 64) (:cc 0) (:psw #x0000000180000000) (:m 32 140 #x00060007) (:m 32 144 0)
        (:m 64 #x150 #x0000200180000000) (:m 64 #x158 #x1006)) :exc 7)
(next 'data-bfp '(ddbr :r1 1 :r2 2) '((:fpc #x40000000) (:f 1 #x3FF0000000000000) (:f 2 0))
      '((:m 32 140 #x00040007) (:m 32 144 #x40) (:m 64 #x158 #x1004)) :exc 7)
(next 'operation '(tbeginc :b1 0 :d1 0 :i2 0) () '((:m 32 140 #x00060001) (:m 64 #x158 #x1006)) :exc 1)
(next 'svc '(svc :i2 42) () '((:pc #x3200) (:m 32 136 #x0002002A) (:m 64 #x140 #x0000000180000000) (:m 64 #x148 #x1002)) :exc #x100)
(next 'monitor '(mc :b1 0 :d1 #x123 :i2 5) '((:cr 8 #x0400)) '((:m 32 140 #x00040040) (:m 32 148 #x00050000) (:m 64 176 #x123) (:m 64 #x158 #x1004)) :exc #x40)

;; nullification: the instruction's own address. The secondary space of the page tests: page 1 at 50000, page 3 invalid
(w64 #x40000 #x42000)
(w64 #x42000 #x400 #x50000 #x60000 #x400 #x50200)
(next 'page '(mvcp :r1 2 :r2 3 :b1 4 :d1 0 :b2 5 :d2 0)
      '((:psw #x0400000000000000) (:cr 0 #x04060000) (:cr 1 #x20) (:cr 7 #x40000) (:g 2 1) (:g 4 #x7000) (:g 5 #x3123))
      '((:m 32 140 #x00060011) (:m 64 168 #x3802) (:m 64 #x150 #x0400000180000000) (:m 64 #x158 #x1000)) :exc #x11)
(next 'mvpg '(mvpg :r1 4 :r2 5)
      '((:psw #x0400800000000000) (:cr 0 #x60000) (:cr 7 #x40000) (:g 4 #x3000) (:g 5 #x2000) (:m 8 162 0))
      '((:m 32 140 #x00040011) (:m 64 168 #x3406) (:m 8 162 #x45) (:m 64 #x158 #x1000)) :exc #x11)
;; protection is suppressed: DAT protection, the TEID's bit 61
(next 'protection '(mvcs :r1 2 :r2 3 :b1 4 :d1 0 :b2 5 :d2 0)
      '((:psw #x0400000000000000) (:cr 0 #x04060000) (:cr 1 #x20) (:cr 7 #x40000) (:g 2 1) (:g 4 #x4000) (:g 5 #x7000))
      '((:m 32 140 #x00060004) (:m 64 168 #x4406) (:m 64 #x158 #x1006)) :exc 4)
; LX translation: its number in the TEID's right word alone
(next 'lx '(pc :b1 2 :d1 0)
      '((:psw #x0400000000000000) (:cr 1 #x20) (:cr 5 #x20000) (:cr 14 #x80000) (:g 2 #x100) (:m 32 #x20018 #x80021000)
        (:m 32 #x21004 #x80000000) (:m 64 168 #xABCDEF0011223344))
      '((:m 32 140 #x00040022) (:m 64 168 #xABCDEF0000000100) (:m 64 #x158 #x1000)) :exc #x22)
;; a new PSW with bit 0 one: the specification exception is the next interruption, with a length code of 0
(let ((cpu (t1 'invalid '(svc :i2 1) '((:m 64 #x1C0 #x8000000180000000)) '((:exc #x100)))))
  (z-program-interrupt cpu 1)
  (check 'invalid cpu '((:exc 6) (:pc #x3200) (:ilc 0)))
  (z-program-interrupt cpu 1)
  (check 'invalid-2 cpu '((:exc 0) (:pc #x3300) (:m 32 140 #x00000006) (:m 64 #x150 #x8000000180000000) (:m 64 #x158 #x3200))))

;; ESA/390: the short PSWs, the DXC and the page address at 144
(next 'esa-svc '(svc :i2 42) '((:psw #x0008000000000000)) '((:pc #x3200) (:m 32 136 #x0002002A) (:m 64 32 #x0008000080001002)) :exc #x100 :model :esa390)
(next 'esa-data '(ddbr :r1 1 :r2 2) '((:psw #x0008000000000000) (:fpc #x40000000) (:f 1 #x3FF0000000000000) (:f 2 0))
      '((:pc #x3300) (:am 31) (:m 32 140 #x00040007) (:m 32 144 #x40) (:m 64 40 #x0008000080001004)) :exc 7 :model :esa390)
(w32 #x30000 #x31000)                                                          ; a segment table; page 2 at 60000, page 3 invalid
(w32 #x31000 0 0 #x60000 #x400)
(next 'esa-mvpg '(mvpg :r1 4 :r2 5) '((:psw #x0408000000000000) (:cr 0 #xB40000) (:cr 1 #x30000) (:g 4 #x3000) (:g 5 #x2000))
      '((:m 32 140 #x00040011) (:m 32 144 #x3004) (:m 8 162 #x45) (:m 64 40 #x0408000080001000)) :exc #x11 :model :esa390)

;;; external and I/O
(defun idle (psw cr0 cr6)
  (let ((cpu (make-s390)))
    (zarch-start cpu #x1000)
    (setf (s390-psw-hi cpu) psw (aref (s390-cr cpu) 0) cr0 (aref (s390-cr cpu) 6) cr6 (s390-cpuad cpu) 9
          (s390-ckc cpu) #xFFFFFFFFFFFFFFFF)
    cpu))
(defun taken (name cpu took want)
  (unless (eql (z-interrupts cpu 1) took) (incf *t1-fails*) (format t "FAIL ~A~%" name))
  (check name cpu want))
(let ((c (idle 0 #x2C40 0))) (setf (s390-extpend c) 1 (s390-ckc c) 0 (s390-tod c) 5) (taken 'disabled c 0 '((:pc #x1000))))
(let ((c (idle #x0100000000000000 #x0800 0)))                                  ; the clock comparator, CR0 bit 52
  (setf (s390-ckc c) 4 (s390-tod c) 5)
  (taken 'comparator c 1 '((:pc #x3100) (:m 32 132 #x00001004) (:m 64 #x130 #x0100000180000000) (:m 64 #x138 #x1000))))
(let ((c (idle #x0100000000000000 #x0400 0)))                                  ; the CPU timer, CR0 bit 53
  (setf (s390-cpt c) #x8000000000000000)
  (taken 'timer c 1 '((:pc #x3100) (:m 32 132 #x00001005))))
(let ((c (idle #x0100000000000000 #x4000 0)))                                  ; the emergency signal, CR0 bit 49
  (setf (s390-extpend c) +extpend-emergency+)
  (taken 'emergency c 1 '((:pc #x3100) (:ext 0) (:m 32 132 #x00091201))))
(let ((c (idle 0 0 0)))
  (z-external-interrupt c #x2401 9 #x12345678 1)
  (check 'service c '((:pc #x3100) (:m 32 128 #x12345678) (:m 32 132 #x00002401)))
  (z-restart c 1)
  (check 'restart c '((:pc #x3000) (:m 64 #x128 #x3100))))
;; a machine's channel subsystem: one request of subclass 3
(defvar *request* 1)
(defun s390-css-pending (cpu mask)
  (cond ((and (= *request* 1) (= (bit-at mask 4) 1))
         (setf *request* 0 (s390-iosid cpu) #x00010005 (s390-ioparm cpu) #xCAFE (s390-ioid cpu) #x18000000) 1)
        (t 0)))
(taken 'io-masked (idle #x0200000000000000 0 #xEF000000) 0 '((:pc #x1000)))
(taken 'io-disabled (idle 0 0 #x10000000) 0 '((:pc #x1000)))
(taken 'io (idle #x0200000000000000 0 #x10000000) 1 '((:pc #x3500) (:m 32 184 #x00010005) (:m 32 188 #xCAFE) (:m 32 192 #x18000000) (:m 64 #x178 #x1000)))
(setf *request* 1)
(t1 'tpi '(tpi :b1 0 :d1 0) '((:cr 6 #x10000000) (:m 32 184 0)) '((:cc 1) (:m 32 184 #x00010005) (:m 32 192 #x18000000)))
(setf *request* 1)
(t1 'tpi-address '(tpi :b1 4 :d1 0) '((:cr 6 #x10000000) (:g 4 #x7D60) (:m 64 #x7D68 0)) '((:cc 1) (:m 64 #x7D60 #x000100050000CAFE) (:m 64 #x7D68 0)))

(t1-end 's390_zint)
