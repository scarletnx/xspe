;;;; state.lisp - Andes NDS32 architected state, bi-endian memory, SR/USR, FPU & saturation helpers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [ANDESTARV3] Revision 1.6: 32 general-purpose registers $r0..$r31
;;;; ($r0 is writable; $fp=$r28, $gp=$r29, $lp=$r30, $sp=$r31), 64-bit
;;;; accumulator pairs d0/d1 (d0.lo/hi, d1.lo/hi in USR space), 32 SP/DP FPRs
;;;; ($fs0..31 / $fd0..31) + FPCSR, PSW (SR 0: GIE[0], BE[5], OV[20]),
;;;; IPSW (SR 1), IPC (SR 9), LLW/SCW reservation, and mixed 16/32-bit
;;;; big-endian instruction fetch with bi-endian data memory.

(in-package :isa.nds32)

(defisa nds32 :width 32 :endian :big :state nds32
  :doc "Andes NDS32 32-bit instruction (bit 31 = 0, big-endian word)")
(defisa nds16 :width 16 :endian :big :state nds32
  :doc "Andes NDS32 16-bit compressed instruction (bit 15 = 1, big-endian halfword)")

(defstruct (nds32 (:conc-name nds32-))
  (r (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  ;; 64 32-bit words: fs[i] = f[i], fd[i] = (f[2*i] lo, f[2*i+1] hi)
  (f (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (64)))
  (fpcsr 0 :type (unsigned-byte 32))
  (d0lo 0 :type (unsigned-byte 32))
  (d0hi 0 :type (unsigned-byte 32))
  (d1lo 0 :type (unsigned-byte 32))
  (d1hi 0 :type (unsigned-byte 32))
  (sr (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (1024)))
  (usr (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (1024)))
  (ll-valid 0 :type (unsigned-byte 8))
  (ll-addr 0 :type (unsigned-byte 32))
  (pc 0 :type (unsigned-byte 32))
  (npc 0 :type (unsigned-byte 32))
  (exc 0 :type (unsigned-byte 8)))

(defconstant +exc-none+ 0)
(defconstant +exc-illegal+ 1)
(defconstant +exc-syscall+ 2)
(defconstant +exc-break+ 3)
(defconstant +exc-trap+ 4)
(defconstant +exc-standby+ 5)

;; System register indices (PSW = SR0, IPSW = SR1, IPC = SR9)
(defconstant +sr-psw+ 0)
(defconstant +sr-ipsw+ 1)
(defconstant +sr-ipc+ 9)

(defexceptions nds32 :place (nds32-exc cpu)
  :kinds ((:illegal +exc-illegal+)
          (:syscall +exc-syscall+)
          (:break +exc-break+)
          (:trap +exc-trap+)
          (:standby +exc-standby+)))

(defregs nds32
  (gpr :count 32 :width 32 :role :gpr :slot nds32-r))

(defcontrol nds32 :pc (nds32-pc cpu) :npc (nds32-npc cpu)
  :addr-width 32 :insn-bytes :variable :delay 0)

(defmem nds32 :order :le :addr-width 32)

;;; ---- Bi-endian data memory helpers (PSW.BE = bit 5 of SR0) ----------------

(defun nds-be-p (cpu)
  (declare (type nds32 cpu))
  (/= (bit-at (aref (nds32-sr cpu) +sr-psw+) 5) 0))

(defun nds-r8 (cpu addr)
  (declare (type nds32 cpu) (type (unsigned-byte 32) addr) (ignore cpu))
  (with-isa (nds32) (mem 8 addr)))

(defun nds-w8 (cpu addr val)
  (declare (type nds32 cpu) (type (unsigned-byte 32) addr val) (ignore cpu))
  (with-isa (nds32) (set-mem 8 addr (wrap 8 val)))
  nil)

(defun nds-r16 (cpu addr)
  (declare (type nds32 cpu) (type (unsigned-byte 32) addr))
  (with-isa (nds32)
    (let ((b0 (mem 8 addr))
          (b1 (mem 8 (wrap 32 (+ addr 1)))))
      (if (nds-be-p cpu)
          (logior (ash b0 8) b1)
          (logior b0 (ash b1 8))))))

(defun nds-w16 (cpu addr val)
  (declare (type nds32 cpu) (type (unsigned-byte 32) addr val))
  (with-isa (nds32)
    (let ((lo (ldb (byte 8 0) val))
          (hi (ldb (byte 8 8) val)))
      (if (nds-be-p cpu)
          (progn (set-mem 8 addr hi) (set-mem 8 (wrap 32 (+ addr 1)) lo))
          (progn (set-mem 8 addr lo) (set-mem 8 (wrap 32 (+ addr 1)) hi)))))
  nil)

(defun nds-r32 (cpu addr)
  (declare (type nds32 cpu) (type (unsigned-byte 32) addr))
  (with-isa (nds32)
    (let ((b0 (mem 8 addr))
          (b1 (mem 8 (wrap 32 (+ addr 1))))
          (b2 (mem 8 (wrap 32 (+ addr 2))))
          (b3 (mem 8 (wrap 32 (+ addr 3)))))
      (if (nds-be-p cpu)
          (logior (ash b0 24) (ash b1 16) (ash b2 8) b3)
          (logior b0 (ash b1 8) (ash b2 16) (ash b3 24))))))

(defun nds-w32 (cpu addr val)
  (declare (type nds32 cpu) (type (unsigned-byte 32) addr val))
  (with-isa (nds32)
    (let ((b0 (ldb (byte 8 0) val))
          (b1 (ldb (byte 8 8) val))
          (b2 (ldb (byte 8 16) val))
          (b3 (ldb (byte 8 24) val)))
      (if (nds-be-p cpu)
          (progn (set-mem 8 addr b3)
                 (set-mem 8 (wrap 32 (+ addr 1)) b2)
                 (set-mem 8 (wrap 32 (+ addr 2)) b1)
                 (set-mem 8 (wrap 32 (+ addr 3)) b0))
          (progn (set-mem 8 addr b0)
                 (set-mem 8 (wrap 32 (+ addr 1)) b1)
                 (set-mem 8 (wrap 32 (+ addr 2)) b2)
                 (set-mem 8 (wrap 32 (+ addr 3)) b3)))))
  nil)

(defun nds-r64 (cpu addr)
  (declare (type nds32 cpu) (type (unsigned-byte 32) addr))
  (let ((w0 (nds-r32 cpu addr))
        (w1 (nds-r32 cpu (wrap 32 (+ addr 4)))))
    (if (nds-be-p cpu)
        (logior (ash w0 32) w1)
        (logior w0 (ash w1 32)))))

(defun nds-w64 (cpu addr val)
  (declare (type nds32 cpu) (type (unsigned-byte 32) addr) (type (unsigned-byte 64) val))
  (let ((lo (wrap 32 val))
        (hi (ldb (byte 32 32) val)))
    (if (nds-be-p cpu)
        (progn (nds-w32 cpu addr hi) (nds-w32 cpu (wrap 32 (+ addr 4)) lo))
        (progn (nds-w32 cpu addr lo) (nds-w32 cpu (wrap 32 (+ addr 4)) hi))))
  nil)

;;; ---- 4-bit compressed register map (+nds32-r45+) --------------------------

(defun nds-r45 (idx)
  (declare (type (unsigned-byte 8) idx))
  (let ((k (logand idx 15)))
    (if (< k 12) k (+ k 4))))

;;; ---- SR, USR, PSW.OV and accumulator helpers ------------------------------

(defun nds-set-ov (cpu)
  (declare (type nds32 cpu))
  (setf (aref (nds32-sr cpu) +sr-psw+)
        (logior (aref (nds32-sr cpu) +sr-psw+) #x00100000))
  nil)

(defun nds-sr-read (cpu idx)
  (declare (type nds32 cpu) (type (unsigned-byte 16) idx))
  (aref (nds32-sr cpu) (logand idx 1023)))

(defun nds-sr-write (cpu idx val)
  (declare (type nds32 cpu) (type (unsigned-byte 16) idx) (type (unsigned-byte 32) val))
  (setf (aref (nds32-sr cpu) (logand idx 1023)) (wrap 32 val))
  nil)

(defun nds-usr-read (cpu idx)
  "Read USR register: 0=d0.lo, 1=d0.hi, 2=d1.lo, 3=d1.hi, 31=PC, others in usr[]."
  (declare (type nds32 cpu) (type (unsigned-byte 16) idx))
  (case idx
    (0 (nds32-d0lo cpu))
    (1 (nds32-d0hi cpu))
    (2 (nds32-d1lo cpu))
    (3 (nds32-d1hi cpu))
    (31 (nds32-pc cpu))
    (t (aref (nds32-usr cpu) (logand idx 1023)))))

(defun nds-usr-write (cpu idx val)
  "Write USR register: 0=d0.lo, 1=d0.hi, 2=d1.lo, 3=d1.hi, others in usr[]."
  (declare (type nds32 cpu) (type (unsigned-byte 16) idx) (type (unsigned-byte 32) val))
  (let ((v (wrap 32 val)))
    (case idx
      (0 (setf (nds32-d0lo cpu) v))
      (1 (setf (nds32-d0hi cpu) v))
      (2 (setf (nds32-d1lo cpu) v))
      (3 (setf (nds32-d1hi cpu) v))
      (31 nil)
      (t (setf (aref (nds32-usr cpu) (logand idx 1023)) v))))
  nil)

(defun nds-d-read (cpu dt)
  (declare (type nds32 cpu) (type (unsigned-byte 8) dt))
  (if (= dt 0)
      (logior (nds32-d0lo cpu) (ash (nds32-d0hi cpu) 32))
      (logior (nds32-d1lo cpu) (ash (nds32-d1hi cpu) 32))))

(defun nds-d-write (cpu dt val)
  (declare (type nds32 cpu) (type (unsigned-byte 8) dt) (type (unsigned-byte 64) val))
  (if (= dt 0)
      (setf (nds32-d0lo cpu) (wrap 32 val)
            (nds32-d0hi cpu) (ldb (byte 32 32) val))
      (setf (nds32-d1lo cpu) (wrap 32 val)
            (nds32-d1hi cpu) (ldb (byte 32 32) val)))
  nil)

;;; ---- Bit, saturating and string helpers -----------------------------------

(defun nds-clz32 (v)
  (declare (type (unsigned-byte 32) v))
  (let ((n 0) (x v))
    (declare (type (unsigned-byte 32) n x))
    (loop while (and (< n 32) (= (logand x #x80000000) 0))
          do (setf x (wrap 32 (ash x 1)) n (+ n 1)))
    n))

(defun nds-sat32 (cpu val)
  "Saturate signed 64-bit VAL to signed 32-bit, setting PSW.OV on saturation."
  (declare (type nds32 cpu) (type (signed-byte 64) val))
  (cond ((> val 2147483647) (nds-set-ov cpu) #x7FFFFFFF)
        ((< val -2147483648) (nds-set-ov cpu) #x80000000)
        (t (wrap 32 val))))

(defun nds-sat16 (cpu val)
  "Saturate signed 32-bit VAL to signed 16-bit, setting PSW.OV on saturation."
  (declare (type nds32 cpu) (type (signed-byte 32) val))
  (cond ((> val 32767) (nds-set-ov cpu) #x7FFF)
        ((< val -32768) (nds-set-ov cpu) #xFFFF8000)
        (t (wrap 32 val))))

;;; ---- Floating-point register and FPCSR helpers ----------------------------

(defun nds-fs-read (cpu idx)
  (declare (type nds32 cpu) (type (unsigned-byte 8) idx))
  (aref (nds32-f cpu) (logand idx 31)))

(defun nds-fs-write (cpu idx val)
  (declare (type nds32 cpu) (type (unsigned-byte 8) idx) (type (unsigned-byte 32) val))
  (setf (aref (nds32-f cpu) (logand idx 31)) (wrap 32 val))
  nil)

(defun nds-fd-read (cpu idx)
  (declare (type nds32 cpu) (type (unsigned-byte 8) idx))
  (let ((k (ash (logand idx 31) 1)))
    (logior (aref (nds32-f cpu) k)
            (ash (aref (nds32-f cpu) (+ k 1)) 32))))

(defun nds-fd-write (cpu idx val)
  (declare (type nds32 cpu) (type (unsigned-byte 8) idx) (type (unsigned-byte 64) val))
  (let ((k (ash (logand idx 31) 1)))
    (setf (aref (nds32-f cpu) k) (wrap 32 val)
          (aref (nds32-f cpu) (+ k 1)) (ldb (byte 32 32) val)))
  nil)

(defun nds-fp-rm (cpu)
  "Decode FPCSR.RM [1:0] (0=RNE, 1=RP, 2=RM, 3=RZ) -> core RM code (0, 3, 4, 2)."
  (declare (type nds32 cpu))
  (case (logand (nds32-fpcsr cpu) 3)
    (0 0)
    (1 3)
    (2 4)
    (t 2)))

(defun nds-accrue-fflags (cpu cflags)
  "OR core float flags (bit0=NV 1=DZ 2=OF 3=UF 4=NX) into FPCSR[6:2] (V Z O U I)."
  (declare (type nds32 cpu) (type (unsigned-byte 8) cflags))
  (let ((bits (logior (if (/= (logand cflags 1) 0) #x40 0)
                      (if (/= (logand cflags 2) 0) #x20 0)
                      (if (/= (logand cflags 4) 0) #x10 0)
                      (if (/= (logand cflags 8) 0) #x08 0)
                      (if (/= (logand cflags 16) 0) #x04 0))))
    (setf (nds32-fpcsr cpu) (logior (nds32-fpcsr cpu) bits))
    nil))
