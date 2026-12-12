;;;; mem.lisp - Am29000/Am29050 load, store, loadm, storem, loadset and TLB/SR moves.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.amd29k)

;;; ---- Load / Store helpers ----
;;; ctl[1:0] (OPT): 0=word(32b), 1=byte(8b), 2=halfword(16b); ctl[3]=sign-extend on byte/hw.

(defun a29k-do-load (cpu ctl ra addr)
  (declare (type a29k-cpu cpu) (type (unsigned-byte 8) ctl ra) (type (unsigned-byte 32) addr))
  (let* ((opt (logand ctl 3))
         (sext (not (zerop (logand ctl 8))))
         (val (cond ((= opt 1)
                     (let ((b (a29k-r8 cpu addr)))
                       (if (and sext (not (zerop (logand b #x80))))
                           (logior #xFFFFFF00 b)
                           (the (unsigned-byte 32) b))))
                    ((= opt 2)
                     (let ((h (a29k-r16 cpu addr)))
                       (if (and sext (not (zerop (logand h #x8000))))
                           (logior #xFFFF0000 h)
                           (the (unsigned-byte 32) h))))
                    (t (a29k-r32 cpu addr)))))
    ;; Update ALU BP with addr[1:0]
    (a29k-write-sr cpu +sr-bp+ (logand addr 3))
    (a29k-write-reg cpu ra val +sr-ipa+))
  0)

(defun a29k-do-store (cpu ctl ra addr)
  (declare (type a29k-cpu cpu) (type (unsigned-byte 8) ctl ra) (type (unsigned-byte 32) addr))
  (let ((opt (logand ctl 3))
        (val (a29k-read-reg cpu ra +sr-ipa+)))
    (a29k-write-sr cpu +sr-bp+ (logand addr 3))
    (cond ((= opt 1) (a29k-w8 cpu addr (logand val #xFF)))
          ((= opt 2) (a29k-w16 cpu addr (logand val #xFFFF)))
          (t         (a29k-w32 cpu addr val))))
  0)

(defun a29k-do-loadm (cpu ra addr)
  (declare (type a29k-cpu cpu) (type (unsigned-byte 8) ra) (type (unsigned-byte 32) addr))
  (let* ((cnt (+ (logand (aref (a29k-sr cpu) +sr-cr+) #xFF) 1))
         (base (a29k-resolve-regnum cpu ra +sr-ipa+))
         (p addr)
         (i 0))
    (declare (type (unsigned-byte 32) cnt p i))
    (loop while (< i cnt)
          do (a29k-write-reg cpu (logand (+ base i) #xFF) (a29k-r32 cpu p) +sr-ipa+)
             (setq p (m32 (+ p 4)) i (+ i 1)))
    (setf (aref (a29k-sr cpu) +sr-cr+) 0))
  0)

(defun a29k-do-storem (cpu ra addr)
  (declare (type a29k-cpu cpu) (type (unsigned-byte 8) ra) (type (unsigned-byte 32) addr))
  (let* ((cnt (+ (logand (aref (a29k-sr cpu) +sr-cr+) #xFF) 1))
         (base (a29k-resolve-regnum cpu ra +sr-ipa+))
         (p addr)
         (i 0))
    (declare (type (unsigned-byte 32) cnt p i))
    (loop while (< i cnt)
          do (a29k-w32 cpu p (a29k-read-reg cpu (logand (+ base i) #xFF) +sr-ipa+))
             (setq p (m32 (+ p 4)) i (+ i 1)))
    (setf (aref (a29k-sr cpu) +sr-cr+) 0))
  0)

(defun a29k-do-loadset (cpu ra addr)
  (declare (type a29k-cpu cpu) (type (unsigned-byte 8) ra) (type (unsigned-byte 32) addr))
  (let ((old (a29k-r32 cpu addr)))
    (a29k-w32 cpu addr #xFFFFFFFF)
    (a29k-write-reg cpu ra old +sr-ipa+))
  0)

;;; ---- Load/Store instructions (register & immediate address forms) ----

(defa29k load      () (a29k-do-load cpu ctl ra (a29k-read-reg cpu rb +sr-ipb+)))
(defa29k load.i    () (a29k-do-load cpu ctl ra (the (unsigned-byte 32) imm)))
(defa29k loadl     () (a29k-do-load cpu ctl ra (a29k-read-reg cpu rb +sr-ipb+)))
(defa29k loadl.i   () (a29k-do-load cpu ctl ra (the (unsigned-byte 32) imm)))
(defa29k loadm     () (a29k-do-loadm cpu ra (a29k-read-reg cpu rb +sr-ipb+)))
(defa29k loadm.i   () (a29k-do-loadm cpu ra (the (unsigned-byte 32) imm)))
(defa29k loadset   () (a29k-do-loadset cpu ra (a29k-read-reg cpu rb +sr-ipb+)))
(defa29k loadset.i () (a29k-do-loadset cpu ra (the (unsigned-byte 32) imm)))

(defa29k store     () (a29k-do-store cpu ctl ra (a29k-read-reg cpu rb +sr-ipb+)))
(defa29k store.i   () (a29k-do-store cpu ctl ra (the (unsigned-byte 32) imm)))
(defa29k storel    () (a29k-do-store cpu ctl ra (a29k-read-reg cpu rb +sr-ipb+)))
(defa29k storel.i  () (a29k-do-store cpu ctl ra (the (unsigned-byte 32) imm)))
(defa29k storem    () (a29k-do-storem cpu ra (a29k-read-reg cpu rb +sr-ipb+)))
(defa29k storem.i  () (a29k-do-storem cpu ra (the (unsigned-byte 32) imm)))

;;; ---- Special-purpose register, Indirect Pointer, and TLB transfers ----

(defa29k mfsr ()
  (a29k-write-reg cpu rc (a29k-read-sr cpu sa) +sr-ipc+))

(defa29k mtsr ()
  (a29k-write-sr cpu sa (a29k-read-reg cpu rb +sr-ipb+)))

(defa29k mtsrim ()
  (a29k-write-sr cpu sa (logior (ash (the (unsigned-byte 32) immh) 8) imml)))

(defa29k setip ()
  ;; SETIP sets IPA, IPB, IPC from absolute register numbers in RA, RB, RC (shifted left 2)
  (setf (aref (a29k-sr cpu) +sr-ipa+) (ash (the (unsigned-byte 32) ra) 2)
        (aref (a29k-sr cpu) +sr-ipb+) (ash (the (unsigned-byte 32) rb) 2)
        (aref (a29k-sr cpu) +sr-ipc+) (ash (the (unsigned-byte 32) rc) 2)))

(defa29k mftlb ()
  (let ((idx (logand (a29k-read-reg cpu ra +sr-ipa+) 127)))
    (a29k-write-reg cpu rc (aref (a29k-tlb cpu) idx) +sr-ipc+)))

(defa29k mttlb ()
  (let ((idx (logand (a29k-read-reg cpu ra +sr-ipa+) 127))
        (val (a29k-read-reg cpu rb +sr-ipb+)))
    (setf (aref (a29k-tlb cpu) idx) val)))

(defa29k inv () 0)
