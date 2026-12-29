;;;; state.lisp - architectural state of the TI TMS320C6000 (C6x) VLIW DSP family.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Dual register files: A0..A31 (side 0) and B0..B31 (side 1).
;;;; 64-bit / 40-bit register pairs occupy (odd:even) where even = (r & ~1) holds
;;;; bits 31..0 and odd = (r & ~1) + 1 holds bits 63..32 (or bits 39..32 in the
;;;; low 8 bits for 40-bit long integers).
;;;;
;;;; Control registers (32 entries by the 5-bit address of
;;;; include/opcode/tic6x-control-registers.h) hold what MVC reads; ctl.lisp says
;;;; which bits a write changes.
;;;;
;;;; The pipeline is state [TIC6X-CPU] chapter 4. An instruction reads its sources in
;;;; its first execute cycle and its result reaches the register file D cycles later, D being
;;;; its delay slots: SET-RF! puts the result into the slot of that cycle, and the end of the
;;;; cycle moves the slot into the registers. So every instruction of an execute packet
;;;; reads what the registers held before the packet, and a packet between an instruction
;;;; and its result reads the old value, as the hardware does. Taken branches wait in the
;;;; same way, and stores until the end of their packet.

(in-package :isa.c6x)

(defconstant +cr-amr+    #x00)
(defconstant +cr-csr+    #x01)
(defconstant +cr-ifr+    #x02)
(defconstant +cr-icr+    #x03)
(defconstant +cr-ier+    #x04)
(defconstant +cr-istp+   #x05)
(defconstant +cr-irp+    #x06)
(defconstant +cr-nrp+    #x07)
(defconstant +cr-tscl+   #x0a)
(defconstant +cr-tsch+   #x0b)
(defconstant +cr-ilc+    #x0d)
(defconstant +cr-rilc+   #x0e)
(defconstant +cr-rep+    #x0f)
(defconstant +cr-fadcr+  #x12)
(defconstant +cr-faucr+  #x13)
(defconstant +cr-fmcr+   #x14)
(defconstant +cr-ssr+    #x15)
(defconstant +cr-gplya+  #x16)
(defconstant +cr-gplyb+  #x17)
(defconstant +cr-gfpgfr+ #x18)
(defconstant +cr-pce1+   #x10)
(defconstant +cr-dnum+   #x11)
(defconstant +cr-dier+   #x19)
(defconstant +cr-tsr+    #x1a)
(defconstant +cr-itsr+   #x1b)
(defconstant +cr-ntsr+   #x1c)
(defconstant +cr-efr+    #x1d)   ; ECR when written
(defconstant +cr-ierr+   #x1f)

;; TSR, ITSR and NTSR
(defconstant +tsr-gee+  #x0004)
(defconstant +tsr-xen+  #x0008)
(defconstant +tsr-cxm+  #x00C0)
(defconstant +tsr-int+  #x0200)
(defconstant +tsr-exc+  #x0400)
(defconstant +tsr-splx+ #x4000)
(defconstant +tsr-ib+   #x8000)
(defconstant +ntsr-hwe+ #x10000)

(defconstant +exc-illegal+    1)
(defconstant +exc-misaligned+ 2)
(defconstant +exc-swe+        3)
(defconstant +exc-swenr+      4)
(defconstant +exc-privilege+  5)   ; a restricted instruction in User mode
(defconstant +exc-access+     6)   ; a restricted control register in User mode
(defconstant +exc-loop+       7)   ; misuse of the loop buffer
(defconstant +exc-conflict+   8)   ; two instructions on one functional unit
(defconstant +exc-refused+  255)

(defconstant +refused-undescribed+ 1)
(defconstant +refused-gf-size+     2)   ; GMPY4 with a field smaller than GF(2^8)
(defconstant +refused-amr-mode+    3)   ; the reserved mode 3 of an AMR field

(defstruct (c6x-cpu (:conc-name c6x-))
  (a        (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (32)))
  (b        (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (32)))
  (cr       (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (32)))
  (pc       0 :type (unsigned-byte 32))
  (npc      0 :type (unsigned-byte 32))
  (mem      (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0)
            :type (simple-array (unsigned-byte 8) (4096)))
  (mem-size 4096 :type (unsigned-byte 32))
  (ll-valid 0 :type (unsigned-byte 8))
  (ll-addr  0 :type (unsigned-byte 32))
  (ll-data  0 :type (unsigned-byte 32)) ; the word SL buffered
  ;; the execute packet
  (epc      0 :type (unsigned-byte 32)) ; its address
  (half     0 :type (unsigned-byte 8))  ; 1: its fetch packet has a compact header
  (pk-n     0 :type (unsigned-byte 32))
  (pk-word  (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (16)))
  (pk-pc    (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (16)))
  (pk-flag  (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (16)))
  (prot     0 :type (unsigned-byte 8))  ; 1: the header protects its loads
  (trap     0 :type (unsigned-byte 32)) ; the exceptions the packet raised
  ;; the pipeline
  (cycle    0 :type (unsigned-byte 32))
  (stall    0 :type (unsigned-byte 32)) ; cycles of a multicycle NOP still to pass
  (idle     0 :type (unsigned-byte 8))  ; 1: in IDLE
  (left     0 :type (unsigned-byte 32)) ; cycles until the last pending write is done
  (pw-val   (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (1024))) ; 16 slots of A0-A31, B0-B31
  (pw-a     (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (16)))
  (pw-b     (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (16)))
  (cw-val   (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (512))) ; 16 slots of control registers
  (cw-mask  (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (16)))
  (co-val   (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (512))) ; and the flags to set in them
  (co-mask  (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (16)))
  (if-clr   (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (16))) ; interrupt flags ICR clears
  (br-on    (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (8)))  ; a branch taken in this cycle
  (br-pc    (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (8)))
  (br-left  0 :type (unsigned-byte 32)) ; cycles until the last branch's target
  (sq-n     0 :type (unsigned-byte 32)) ; the stores of the packet
  (sq-addr  (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (8)))
  (sq-mask  (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (8)))
  (sq-len   (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (8)))
  (sq-val   (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0)
            :type (simple-array (unsigned-byte 64) (8)))
  ;; double-precision instructions whose high source words are read in a later cycle
  (late     0 :type (unsigned-byte 8))  ; 1: executing such a later cycle
  (lag      0 :type (unsigned-byte 32)) ; set by an instruction that has one
  (lat0     0 :type (unsigned-byte 32))
  (lat1     0 :type (unsigned-byte 32))
  (lq-n     (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (4)))
  (lq-word  (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (32)))
  (lq-lat0  (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (32)))
  (lq-lat1  (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (32)))
  (fpw      0 :type (unsigned-byte 32)) ; the warnings of a floating-point instruction
  ;; the time stamp counter
  (tsc      0 :type (unsigned-byte 64))
  (tsc-on   0 :type (unsigned-byte 8))
  ;; the loop buffer (loop.lisp)
  (quiet    0 :type (unsigned-byte 8))  ; 1: the instruction runs as a NOP
  (units    0 :type (unsigned-byte 32)) ; the functional units in use in the cycle
  (lp-on    0 :type (unsigned-byte 8))  ; 0 idle, 1 active, 2 in the packet of SPLOOP
  (lp-kind  0 :type (unsigned-byte 8))  ; 1 SPLOOP, 2 SPLOOPD, 3 SPLOOPW
  (lp-ii    0 :type (unsigned-byte 32)) ; the iteration interval
  (lp-creg  0 :type (unsigned-byte 32)) ; the condition of SPLOOP
  (lp-z     0 :type (unsigned-byte 32))
  (lp-hist  0 :type (unsigned-byte 32)) ; its value now (bit 0) and in the cycles before
  (lp-pc    0 :type (unsigned-byte 32)) ; the packet of SPLOOP
  (lp-back  0 :type (unsigned-byte 8))  ; 1: the first packet after B IRP or B NRP
  (lp-again 0 :type (unsigned-byte 8))  ; 1: the loop starts again after an interrupt
  (lp-cyc   0 :type (unsigned-byte 32)) ; cycles since SPLOOP, up to 7
  (lp-act   0 :type (unsigned-byte 8))  ; the invocation not draining: 0 none, 1 live, 2 empty
  (lp-lbc   0 :type (unsigned-byte 32)) ; its cycle within the stage
  (lp-live  0 :type (unsigned-byte 64)) ; and the valid cycles of the body
  (lp-fill  0 :type (unsigned-byte 8))  ; 1 loading, 2 reloading
  (lp-fc    0 :type (unsigned-byte 32)) ; the cycle of the body it is at
  (lp-into  0 :type (unsigned-byte 8))  ; 1: for the invocation that drains already
  (lp-dynlen 0 :type (unsigned-byte 32)) ; the length of the body, 0 before SPKERNEL
  (lp-drain 0 :type (unsigned-byte 8))  ; 1: an invocation drains
  (lp-dc    0 :type (unsigned-byte 32)) ; the cycle of the body it is at
  (lp-olbc  0 :type (unsigned-byte 32))
  (lp-old   0 :type (unsigned-byte 64))
  (lp-delay 0 :type (unsigned-byte 32)) ; cycles of the epilog before packets are fetched
  (lp-kr    0 :type (unsigned-byte 8))  ; 1: SPKERNELR
  (lp-wait  0 :type (unsigned-byte 8))  ; 1: to be reloaded
  (lp-rl    0 :type (unsigned-byte 8))  ; 1: SPMASKR was seen
  (lp-intd  0 :type (unsigned-byte 8))  ; 1: draining for an interrupt
  (lp-off   0 :type (unsigned-byte 8))  ; 1: a branch ended the fetch during the reload
  (lp-mask  0 :type (unsigned-byte 32)) ; the units SPMASK names
  (lp-ilc-at  0 :type (unsigned-byte 32)) ; the cycle of the last write of ILC
  (lp-rilc-at 0 :type (unsigned-byte 32))
  (lp-n     (make-array 48 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (48))) ; the instructions of each cycle
  (lp-word  (make-array 384 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (384)))
  (lp-ipc   (make-array 384 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (384)))
  (exc      0 :type (unsigned-byte 32))
  (stop     0 :type (unsigned-byte 8))
  (refused  0 :type (unsigned-byte 32)))

(defregs c6x-cpu
  (a  :count 32 :width 32 :role :gpr :slot c6x-a)
  (b  :count 32 :width 32 :role :gpr :slot c6x-b)
  (cr :count 32 :width 32 :role :sys :slot c6x-cr))

(defcontrol c6x-cpu
  :pc (c6x-pc cpu)
  :npc (c6x-npc cpu)
  :addr-width 32
  :insn-bytes 4
  :rel-base :pc)

(defexceptions c6x-cpu
  :place (c6x-exc cpu)
  :exit (return-from c6x-sem 0)
  :kinds ((:illegal    +exc-illegal+)
          (:misaligned +exc-misaligned+)
          (:swe        +exc-swe+)
          (:swenr      +exc-swenr+)
          (:privilege  +exc-privilege+)
          (:access     +exc-access+)
          (:loop       +exc-loop+)
          (:conflict   +exc-conflict+)
          (:refused    +exc-refused+)))

(defmem c6x-cpu :order :le :addr-width 32)

(defmacro refuse (code)
  `(progn (setf (c6x-refused cpu) ,code) (raise :refused)))

;;; ---- Register file helpers (side 0 = A, side 1 = B) ----

(defc6xfn get-rf ((side (unsigned-byte 32)) (idx (unsigned-byte 32)))
  (let ((i (logand idx (model-value :reg-mask))))
    (if (= (logand side 1) 0) (reg a i) (reg b i))))

(defc6xfn get-pair ((side (unsigned-byte 32)) (idx (unsigned-byte 32)))
  "The even register of the pair IDX."
  (logand idx (logand (model-value :reg-mask) #x1e)))

(defc6xfn (get-rf64 (unsigned-byte 64)) ((side (unsigned-byte 32)) (idx (unsigned-byte 32)))
  (let* ((even (mcall get-pair side idx)))
    (logior (mcall get-rf side even)
            (ash (the (unsigned-byte 64) (mcall get-rf side (+ even 1))) 32))))

;; 40-bit long register pair: low 32 bits in even reg, bits 39..32 in low 8 bits of odd reg
(defc6xfn (get-rf40 (unsigned-byte 64)) ((side (unsigned-byte 32)) (idx (unsigned-byte 32)))
  (logand (mcall get-rf64 side idx) #xFFFFFFFFFF))

(defc6xfn set-rf ((side (unsigned-byte 32)) (idx (unsigned-byte 32)) (val (unsigned-byte 32))
                  (d (unsigned-byte 32)))
  "Write VAL at the end of the D-th cycle from now."
  (let* ((i (logand idx (model-value :reg-mask)))
         (slot (logand (+ (c6x-cycle cpu) d) 15))
         (n (+ (* slot 64) (* (logand side 1) 32) i)))
    (setf (aref (c6x-pw-val cpu) n) val)
    (if (= (logand side 1) 0)
        (setf (aref (c6x-pw-a cpu) slot) (logior (aref (c6x-pw-a cpu) slot) (ash 1 i)))
        (setf (aref (c6x-pw-b cpu) slot) (logior (aref (c6x-pw-b cpu) slot) (ash 1 i))))
    (setf (c6x-left cpu) (max (c6x-left cpu) (+ d 1)))
    0))

(defc6xfn set-rf64 ((side (unsigned-byte 32)) (idx (unsigned-byte 32)) (val (unsigned-byte 64))
                    (d (unsigned-byte 32)) (split (unsigned-byte 32)))
  "Write the pair; SPLIT 1: the low word one cycle before the high word."
  (let* ((even (mcall get-pair side idx)))
    (mcall set-rf side even (ldb (byte 32 0) val) (- d split))
    (mcall set-rf side (+ even 1) (ldb (byte 32 32) val) d)))

(defun c6x-set-cr (cpu idx val d)
  "Control register IDX becomes VAL at the end of the D-th cycle from now."
  (declare (type c6x-cpu cpu) (type (unsigned-byte 32) idx val d))
  (let ((slot (logand (+ (c6x-cycle cpu) d) 15)))
    (setf (aref (c6x-cw-val cpu) (+ (* slot 32) idx)) val)
    (setf (aref (c6x-cw-mask cpu) slot) (logior (aref (c6x-cw-mask cpu) slot) (ash 1 idx)))
    (setf (c6x-left cpu) (max (c6x-left cpu) (+ d 1)))
    0))

(defun c6x-or-cr (cpu idx val d)
  "The bits VAL of control register IDX are set at the end of the D-th cycle from now."
  (declare (type c6x-cpu cpu) (type (unsigned-byte 32) idx val d))
  (let* ((slot (logand (+ (c6x-cycle cpu) d) 15)) (n (+ (* slot 32) idx)))
    (setf (aref (c6x-co-val cpu) n)
          (logior val (if (/= (logand (aref (c6x-co-mask cpu) slot) (ash 1 idx)) 0) (aref (c6x-co-val cpu) n) 0)))
    (setf (aref (c6x-co-mask cpu) slot) (logior (aref (c6x-co-mask cpu) slot) (ash 1 idx)))
    (setf (c6x-left cpu) (max (c6x-left cpu) (+ d 1)))
    0))

;; DLY and SPLIT are bound by DEFC6X from the pipeline type of the instruction, UNIT from
;; its functional unit.
(defmacro rf (side idx) `(mcall get-rf ,side ,idx))
(defmacro set-rf! (side idx val) `(mcall set-rf ,side ,idx ,val dly))
(defmacro set-rf0! (side idx val) `(mcall set-rf ,side ,idx ,val 0))
(defmacro rf64 (side idx) `(mcall get-rf64 ,side ,idx))
(defmacro set-rf64! (side idx val) `(mcall set-rf64 ,side ,idx ,val dly split))
(defmacro rf40 (side idx) `(mcall get-rf40 ,side ,idx))
(defmacro set-rf40! (side idx val) `(mcall set-rf64 ,side ,idx (logand ,val #xFFFFFFFFFF) dly 0))
(defmacro pair (hi lo)
  "The register pair HI:LO as one 64-bit value."
  `(logior (the (unsigned-byte 64) ,lo) (ash (the (unsigned-byte 64) ,hi) 32)))
(defmacro xside (s x) `(logxor ,s ,x))

(defc6xfn note-sat ((bit (unsigned-byte 32)) (d (unsigned-byte 32)))
  "A unit saturated: CSR.SAT, and in C64x+ its bit of SSR, follow the result by one cycle."
  (c6x-or-cr cpu +cr-csr+ #x200 (+ d 1))
  (feature-case (:c64xp (c6x-or-cr cpu +cr-ssr+ (ash 1 bit) (+ d 1))) (t 0)))
(defmacro set-sat! () `(mcall note-sat (+ unit s) dly))

;;; ---- Predication test (creg:3, z:1) ----

(defc6xfn pred-ok (creg z)
  "1 if the condition (CREG, Z) holds, else 0. A0 is a condition register from C64x on; the
   values the manual reserves raise."
  (let ((v 0))
    (declare (type (unsigned-byte 32) v))
    (case creg
      (0 (when (/= z 0) (raise :illegal)) (setq v 1))
      (1 (setq v (reg b 0)))
      (2 (setq v (reg b 1)))
      (3 (setq v (reg b 2)))
      (4 (setq v (reg a 1)))
      (5 (setq v (reg a 2)))
      (6 (feature-case (:c64x nil) (t (raise :illegal))) (setq v (reg a 0)))
      (t (raise :illegal)))
    (if (= (if (/= v 0) 0 1) z) 1 0)))

;;; ---- Little-endian flat memory helpers ----

(defun c6x-circ (base next mask)
  "NEXT in the bits of MASK and BASE in the others."
  (declare (type (unsigned-byte 32) base next mask))
  (logior (logand base (logxor mask #xFFFFFFFF)) (logand next mask)))

(defun c6x-mem-r8 (cpu addr)
  (declare (type c6x-cpu cpu) (type (unsigned-byte 32) addr))
  (aref (c6x-mem cpu) (logand addr (1- (c6x-mem-size cpu)))))

(defun c6x-mem-w8 (cpu addr val)
  (declare (type c6x-cpu cpu) (type (unsigned-byte 32) addr val))
  (setf (aref (c6x-mem cpu) (logand addr (1- (c6x-mem-size cpu)))) (logand val #xff))
  0)

(defun c6x-mem-r16 (cpu addr)
  (declare (type c6x-cpu cpu) (type (unsigned-byte 32) addr))
  (logior (c6x-mem-r8 cpu addr)
          (ash (c6x-mem-r8 cpu (wrap 32 (+ addr 1))) 8)))

(defun c6x-mem-w16 (cpu addr val)
  (declare (type c6x-cpu cpu) (type (unsigned-byte 32) addr val))
  (c6x-mem-w8 cpu addr (logand val #xff))
  (c6x-mem-w8 cpu (wrap 32 (+ addr 1)) (logand (ash val -8) #xff))
  0)

(defun c6x-mem-r32 (cpu addr)
  (declare (type c6x-cpu cpu) (type (unsigned-byte 32) addr))
  (logior (c6x-mem-r16 cpu addr)
          (ash (c6x-mem-r16 cpu (wrap 32 (+ addr 2))) 16)))

(defun c6x-mem-w32 (cpu addr val)
  (declare (type c6x-cpu cpu) (type (unsigned-byte 32) addr val))
  (c6x-mem-w16 cpu addr (logand val #xffff))
  (c6x-mem-w16 cpu (wrap 32 (+ addr 2)) (logand (ash val -16) #xffff))
  0)

(defun c6x-ld (cpu addr mask n)
  "N bytes from ADDR; only the address bits of MASK count up, so a circular buffer wraps."
  (declare (type c6x-cpu cpu) (type (unsigned-byte 32) addr mask n))
  (let ((v 0) (i 0))
    (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) i))
    (loop while (< i n) do
      (setq v (logior v (ash (the (unsigned-byte 64) (c6x-mem-r8 cpu (c6x-circ addr (wrap 32 (+ addr i)) mask)))
                             (* 8 i))))
      (setq i (+ i 1)))
    (the (unsigned-byte 64) v)))

(defun c6x-st (cpu addr mask n val)
  "Queue the store of the N low bytes of VAL at ADDR: the loads of the packet read the old bytes."
  (declare (type c6x-cpu cpu) (type (unsigned-byte 32) addr mask n) (type (unsigned-byte 64) val))
  (let ((k (logand (c6x-sq-n cpu) 7)))
    (setf (aref (c6x-sq-addr cpu) k) addr
          (aref (c6x-sq-mask cpu) k) mask
          (aref (c6x-sq-len cpu) k) n
          (aref (c6x-sq-val cpu) k) val
          (c6x-sq-n cpu) (+ k 1))
    0))

(defun c6x-load-program (cpu base words)
  "Write 32-bit instruction words sequentially into CPU memory from BASE."
  (declare (type c6x-cpu cpu) (type (unsigned-byte 32) base))
  (let ((addr base))
    (dolist (w words)
      (c6x-mem-w32 cpu addr (logand w #xFFFFFFFF))
      (incf addr 4))
    addr))
