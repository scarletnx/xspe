;;;; state.lisp - Andes NDS32 architected state, bi-endian memory, SR/USR, FPU & saturation helpers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 32 general-purpose registers $r0..$r31 ($r0 is writable; $fp=$r28, $gp=$r29,
;;;; $lp=$r30, $sp=$r31), the 64-bit accumulators d0/d1 in the USR space, 32
;;;; FPRs and FPCSR, the system registers, the LLW/SCW reservation. Instructions
;;;; are fetched big-endian; data follow PSW.BE. The numbers of the system
;;;; registers are [BINUTILS] opcodes/nds32-asm.c's (major << 7 | minor << 3 |
;;;; extension), the bits of PSW and FPCSR [LINUX-NDS32] asm/bitfield.h's, the
;;;; endianness of register pairs [GDB-NDS32]'s.

(in-package :isa.nds32)

(defisa nds32 :width 32 :endian :big :state nds32
  :doc "Andes NDS32 32-bit instruction (bit 31 = 0, big-endian word)")
(defisa nds16 :width 16 :endian :big :state nds32
  :doc "Andes NDS32 16-bit compressed instruction (bit 15 = 1, big-endian halfword)")

(defstruct (nds32 (:conc-name nds32-))
  (r (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  ;; 64 32-bit words: fs[i] = f[i], fd[i] = (f[2*i] high, f[2*i+1] low) whatever
  ;; the endianness ([GDB-NDS32] nds32-cop0.c, [LINUX-NDS32] math-emu/fpuemu.c)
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
  (exc 0 :type (unsigned-byte 8))
  (swid 0 :type (unsigned-byte 16))    ; the SWID of the last syscall, trap or break
  (fault 0 :type (unsigned-byte 32)))  ; the address of the last alignment fault

(defconstant +exc-none+ 0)
(defconstant +exc-illegal+ 1)
(defconstant +exc-syscall+ 2)
(defconstant +exc-break+ 3)
(defconstant +exc-trap+ 4)
(defconstant +exc-standby+ 5)

(defconstant +exc-refused+ 6)    ; no public source gives the meaning (README.md)
(defconstant +exc-arith+ 7)
(defconstant +exc-align+ 8)
(defconstant +exc-float+ 9)

;; System registers: major << 7 | minor << 3 | extension
(defconstant +sr-cpu-ver+ #x000)
(defconstant +sr-msc-cfg+ #x020)
(defconstant +sr-fucop-exist+ #x028)
(defconstant +sr-psw+ #x080)
(defconstant +sr-ipsw+ #x081)
(defconstant +sr-p-ipsw+ #x082)
(defconstant +sr-ivb+ #x089)
(defconstant +sr-eva+ #x091)
(defconstant +sr-p-eva+ #x092)
(defconstant +sr-itype+ #x099)
(defconstant +sr-p-itype+ #x09A)
(defconstant +sr-ipc+ #x0A9)
(defconstant +sr-p-ipc+ #x0AA)
(defconstant +sr-oipc+ #x0AB)
(defconstant +sr-p-p0+ #x0B2)
(defconstant +sr-p-p1+ #x0BA)
(defconstant +sr-int-mask+ #x0C0)
(defconstant +sr-sp-usr+ #x0D0)
(defconstant +sr-sp-priv+ #x0D1)
(defconstant +sr-misc-ctl+ #x179)

;; User special registers of the hardware loop
(defconstant +usr-lb+ 25)
(defconstant +usr-le+ 26)
(defconstant +usr-lc+ 27)

(defexceptions nds32 :place (nds32-exc cpu)
  :record ((:unit (nds32-swid cpu) 15) (:address (nds32-fault cpu) 32))
  :kinds ((:illegal +exc-illegal+)
          (:syscall +exc-syscall+)
          (:break +exc-break+)
          (:trap +exc-trap+)
          (:standby +exc-standby+)
          (:refused +exc-refused+)
          (:divide-error +exc-arith+)
          (:alignment +exc-align+)
          (:float +exc-float+)))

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

;; The configuration registers (major 0) say what the model has. They are read
;; only. ICM_CFG, DCM_CFG and MMU_CFG read 0: no cache, no local memory, no MMU,
;; little-endian after an interruption.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun nds-config (what)
    "the value of configuration register WHAT of the ISA's model"
    (let ((m (isa-model 'nds32)))
      (flet ((bit-of (n &rest features) (if (model-has-all m features) (ash 1 n) 0)))
        (ecase what
          ;; CPUID 31:24 (series in the high digit, 0 = N), CFGID 15:0: performance, 16-bit, performance 2, FPU, string
          (:cpu-ver (logior (ash (cond ((model-has-all m '(:v3m)) #x08) ((model-has-all m '(:dsp)) #xDF) (t #x0C)) 24)
                            2 (bit-of 0 :perf) (bit-of 2 :perf2) (bit-of 3 :fpu) (bit-of 4 :str)))
          ;; DIV, MAC, AUDIO 8:7, BASEV 15:13 (2 = version 3)
          (:msc-cfg (logior (bit-of 5 :div) (bit-of 6 :mac) (bit-of 7 :audio) (ash 2 13)))
          ;; CP0EX, CP0ISFPU
          (:fucop-exist (logior (bit-of 0 :fpu) (bit-of 31 :fpu)))
          ;; SP, DP, FREG 3:2 (3 = 32 single, 32 double), FMA
          (:fpcfg (logior (bit-of 0 :fpu-sp) (bit-of 1 :fpu-dp) (ash 3 2) (bit-of 4 :fpu))))))))

(defmacro nds-config-value (what) (nds-config what))

(defun nds-sr-read (cpu idx)
  (declare (type nds32 cpu) (type (unsigned-byte 16) idx))
  (let ((k (logand idx 1023)))
    (cond ((>= k 128) (aref (nds32-sr cpu) k))
          ((= k +sr-cpu-ver+) (nds-config-value :cpu-ver))
          ((= k +sr-msc-cfg+) (nds-config-value :msc-cfg))
          ((= k +sr-fucop-exist+) (nds-config-value :fucop-exist))
          (t 0))))

(defun nds-sr-write (cpu idx val)
  (declare (type nds32 cpu) (type (unsigned-byte 16) idx) (type (unsigned-byte 32) val))
  (let ((k (logand idx 1023)))
    (when (>= k 128) (setf (aref (nds32-sr cpu) k) (wrap 32 val))))
  nil)

;;; ---- 64-bit register pairs ------------------------------------------------
;;; The even register is the low word with PSW.BE clear, the high word with it
;;; set ([GDB-NDS32] mulsr64, [GCC-NDS32] nds32-dspext.md).

(defun nds-pair-read (cpu r)
  (declare (type nds32 cpu) (type (unsigned-byte 8) r))
  (let* ((e (logand r 30))
         (a (aref (nds32-r cpu) e))
         (b (aref (nds32-r cpu) (+ e 1))))
    (if (nds-be-p cpu)
        (logior (ash a 32) b)
        (logior a (ash b 32)))))

(defun nds-pair-write (cpu r val)
  (declare (type nds32 cpu) (type (unsigned-byte 8) r) (type (unsigned-byte 64) val))
  (let* ((e (logand r 30))
         (lo (wrap 32 val))
         (hi (ldb (byte 32 32) val))
         (be (nds-be-p cpu)))
    (setf (aref (nds32-r cpu) e) (if be hi lo)
          (aref (nds32-r cpu) (+ e 1)) (if be lo hi)))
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
    (logior (ash (aref (nds32-f cpu) k) 32)
            (aref (nds32-f cpu) (+ k 1)))))

(defun nds-fd-write (cpu idx val)
  (declare (type nds32 cpu) (type (unsigned-byte 8) idx) (type (unsigned-byte 64) val))
  (let ((k (ash (logand idx 31) 1)))
    (setf (aref (nds32-f cpu) k) (ldb (byte 32 32) val)
          (aref (nds32-f cpu) (+ k 1)) (wrap 32 val)))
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
  "Record the core's float flags (bit 0 NV, 1 DZ, 2 OF, 3 UF, 4 NX) in FPCSR: IVO, DBZ,
   OVF, UDF, IEX are bits 2-6 in the same order. True when one of them has its trap
   enabled (IVOE-IEXE, bits 7-11): it goes to IVOT-IEXT (bits 13-17) and not to 2-6."
  (declare (type nds32 cpu) (type (unsigned-byte 8) cflags))
  (let* ((csr (nds32-fpcsr cpu))
         (f (logand cflags 31))
         (trapped (logand f (ldb (byte 5 7) csr))))
    (setf (nds32-fpcsr cpu)
          (logior csr (ash (logand f (logxor trapped 31)) 2) (ash trapped 13)))
    (/= trapped 0)))

;;; FPCSR.DNZ (bit 12): a subnormal operand or result is a zero.

(defun nds-dnz-p (cpu)
  (declare (type nds32 cpu))
  (/= (bit-at (nds32-fpcsr cpu) 12) 0))

(defun nds-fs-in (cpu idx)
  (declare (type nds32 cpu) (type (unsigned-byte 8) idx))
  (let ((v (nds-fs-read cpu idx)))
    (declare (type (unsigned-byte 32) v))
    (if (nds-dnz-p cpu) (fdaz :f32 v) v)))

(defun nds-fs-out (cpu idx val)
  (declare (type nds32 cpu) (type (unsigned-byte 8) idx) (type (unsigned-byte 32) val))
  (nds-fs-write cpu idx (if (nds-dnz-p cpu) (fftz :f32 val) val)))

(defun nds-fd-in (cpu idx)
  (declare (type nds32 cpu) (type (unsigned-byte 8) idx))
  (let ((v (nds-fd-read cpu idx)))
    (declare (type (unsigned-byte 64) v))
    (if (nds-dnz-p cpu) (fdaz :f64 v) v)))

(defun nds-fd-out (cpu idx val)
  (declare (type nds32 cpu) (type (unsigned-byte 8) idx) (type (unsigned-byte 64) val))
  (nds-fd-write cpu idx (if (nds-dnz-p cpu) (fftz :f64 val) val)))
