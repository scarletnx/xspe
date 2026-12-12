;;;; state.lisp - AMD Am29000/Am29050 architectural state, register stack cache, SRs and memory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.amd29k)

(defmacro m32 (x) `(logand ,x #xFFFFFFFF))

;;; ---- Special-purpose register numbers ----
(defconstant +sr-vab+  0)   ; Vector Area Base
(defconstant +sr-ops+  1)   ; Old Processor Status
(defconstant +sr-cps+  2)   ; Current Processor Status
(defconstant +sr-cfg+  3)   ; Configuration
(defconstant +sr-cha+  4)   ; Channel Address
(defconstant +sr-chd+  5)   ; Channel Data
(defconstant +sr-chc+  6)   ; Channel Control
(defconstant +sr-rbp+  7)   ; Register Bank Protect
(defconstant +sr-tmc+  8)   ; Timer Counter
(defconstant +sr-tmr+  9)   ; Timer Reload
(defconstant +sr-pc0+  10)  ; Delayed branch PC0
(defconstant +sr-pc1+  11)  ; Current PC1
(defconstant +sr-pc2+  12)  ; Previous PC2
(defconstant +sr-mmu+  13)  ; MMU Configuration
(defconstant +sr-lru+  14)  ; LRU Recommendation
(defconstant +sr-ipc+  128) ; Indirect Pointer C
(defconstant +sr-ipa+  129) ; Indirect Pointer A
(defconstant +sr-ipb+  130) ; Indirect Pointer B
(defconstant +sr-q+    131) ; Quotient / Multiplier register
(defconstant +sr-alu+  132) ; ALU Status (FC[4:0], BP[6:5], Z[7], C[8], N[9], V[10], DF[11])
(defconstant +sr-bp+   133) ; Byte Pointer alias (bits 1..0 <-> ALU[6:5])
(defconstant +sr-fc+   134) ; Funnel Shift Count alias (bits 4..0 <-> ALU[4:0])
(defconstant +sr-cr+   135) ; Count Register (loadm/storem)
(defconstant +sr-fpe+  160) ; Floating-Point Environment (RM in bits 2..1)
(defconstant +sr-int+  161) ; Floating-Point Integer mode
(defconstant +sr-fps+  162) ; Floating-Point Status
(defconstant +sr-exop+ 164) ; Exception Opcode

;;; ---- ALU status bit positions ----
(defconstant +alu-z+  #x00000080)
(defconstant +alu-c+  #x00000100)
(defconstant +alu-n+  #x00000200)
(defconstant +alu-v+  #x00000400)
(defconstant +alu-df+ #x00000800)

;;; ---- Standard trap vector numbers ----
(defconstant +trap-illegal+ 0)
(defconstant +trap-out-of-range+ 14)

;;; ---- Architectural state ----

(defstruct (a29k-cpu (:conc-name a29k-))
  (gr      (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (128)))
  (lr      (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (128)))
  (sr      (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (256)))
  (acc     (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (4)))
  (tlb     (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (128)))
  (mem     (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (4096)))
  (pc      0 :type (unsigned-byte 32))
  (npc     0 :type (unsigned-byte 32))
  (dpend   0 :type (unsigned-byte 8))
  (dtgt    0 :type (unsigned-byte 32))
  (stop    0 :type (unsigned-byte 8))
  (trap    0 :type (unsigned-byte 16)))

(defregs a29k-cpu
  (gr :count 128 :width 32 :role :gpr :slot a29k-gr)
  (lr :count 128 :width 32 :role :gpr :slot a29k-lr)
  (sr :count 256 :width 32 :slot a29k-sr)
  (acc :count 4 :width 64 :role :fpr :slot a29k-acc))

(defcontrol a29k-cpu :pc (a29k-pc cpu) :npc (a29k-npc cpu) :addr-width 32 :insn-bytes 4 :rel-base :pc)

;;; ---- Register file access (global gr0..127 + sliding stack-cache local lr0..127) ----

(defun a29k-resolve-regnum (cpu rnum ip-sr)
  "if RNUM=0 (indirect), dereference SR[IP-SR]; otherwise RNUM"
  (declare (type a29k-cpu cpu) (type (unsigned-byte 8) rnum ip-sr))
  (if (= rnum 0)
      (logand (ash (aref (a29k-sr cpu) ip-sr) -2) #xFF)
      rnum))

(defun a29k-read-reg (cpu rnum &optional (ip-sr +sr-ipa+))
  (declare (type a29k-cpu cpu) (type (unsigned-byte 8) rnum ip-sr))
  (let ((n (a29k-resolve-regnum cpu rnum ip-sr)))
    (cond ((= n 0) 0)
          ((= n 1) (aref (a29k-gr cpu) 1))
          ((< n 64) 0)
          ((< n 128) (aref (a29k-gr cpu) n))
          (t (let* ((sp-idx (logand (ash (aref (a29k-gr cpu) 1) -2) 127))
                    (phys (logand (+ sp-idx (- n 128)) 127)))
               (aref (a29k-lr cpu) phys))))))

(defun a29k-write-reg (cpu rnum val &optional (ip-sr +sr-ipc+))
  (declare (type a29k-cpu cpu) (type (unsigned-byte 8) rnum ip-sr) (type (unsigned-byte 32) val))
  (let ((n (a29k-resolve-regnum cpu rnum ip-sr))
        (w (m32 val)))
    (cond ((= n 0) 0)
          ((= n 1) (setf (aref (a29k-gr cpu) 1) w))
          ((< n 64) 0)
          ((< n 128) (setf (aref (a29k-gr cpu) n) w))
          (t (let* ((sp-idx (logand (ash (aref (a29k-gr cpu) 1) -2) 127))
                    (phys (logand (+ sp-idx (- n 128)) 127)))
               (setf (aref (a29k-lr cpu) phys) w)))))
  0)

(defun a29k-read-pair (cpu rnum ip-sr)
  "read 64-bit IEEE double from register pair (rnum, rnum+1), big-endian word order"
  (declare (type a29k-cpu cpu) (type (unsigned-byte 8) rnum ip-sr))
  (let* ((n (a29k-resolve-regnum cpu rnum ip-sr))
         (hi (a29k-read-reg cpu n ip-sr))
         (lo (a29k-read-reg cpu (logand (+ n 1) #xFF) ip-sr)))
    (logior (ash (the (unsigned-byte 64) hi) 32) (the (unsigned-byte 64) lo))))

(defun a29k-write-pair (cpu rnum val ip-sr)
  "write 64-bit IEEE double to register pair (rnum, rnum+1), big-endian word order"
  (declare (type a29k-cpu cpu) (type (unsigned-byte 8) rnum ip-sr) (type (unsigned-byte 64) val))
  (let ((n (a29k-resolve-regnum cpu rnum ip-sr)))
    (a29k-write-reg cpu n (the (unsigned-byte 32) (logand (ash val -32) #xFFFFFFFF)) ip-sr)
    (a29k-write-reg cpu (logand (+ n 1) #xFF) (the (unsigned-byte 32) (logand val #xFFFFFFFF)) ip-sr))
  0)

;;; ---- Special-purpose registers (with BP/FC synced to ALU status) ----

(defun a29k-read-sr (cpu sa)
  (declare (type a29k-cpu cpu) (type (unsigned-byte 8) sa))
  (cond ((= sa +sr-bp+) (logand (ash (aref (a29k-sr cpu) +sr-alu+) -5) 3))
        ((= sa +sr-fc+) (logand (aref (a29k-sr cpu) +sr-alu+) #x1F))
        (t              (aref (a29k-sr cpu) sa))))

(defun a29k-write-sr (cpu sa val)
  (declare (type a29k-cpu cpu) (type (unsigned-byte 8) sa) (type (unsigned-byte 32) val))
  (let ((w (m32 val)))
    (cond ((= sa +sr-bp+)
           (let ((alu (aref (a29k-sr cpu) +sr-alu+)))
             (setf (aref (a29k-sr cpu) +sr-alu+)
                   (logior (logand alu (m32 (lognot #x60))) (ash (logand w 3) 5)))
             (setf (aref (a29k-sr cpu) +sr-bp+) (logand w 3))))
          ((= sa +sr-fc+)
           (let ((alu (aref (a29k-sr cpu) +sr-alu+)))
             (setf (aref (a29k-sr cpu) +sr-alu+)
                   (logior (logand alu (m32 (lognot #x1F))) (logand w #x1F)))
             (setf (aref (a29k-sr cpu) +sr-fc+) (logand w #x1F))))
          ((= sa +sr-alu+)
           (setf (aref (a29k-sr cpu) +sr-alu+) w
                 (aref (a29k-sr cpu) +sr-bp+) (logand (ash w -5) 3)
                 (aref (a29k-sr cpu) +sr-fc+) (logand w #x1F)))
          (t (setf (aref (a29k-sr cpu) sa) w))))
  0)

(defun a29k-alu-bp (cpu) (declare (type a29k-cpu cpu)) (logand (ash (aref (a29k-sr cpu) +sr-alu+) -5) 3))
(defun a29k-alu-fc (cpu) (declare (type a29k-cpu cpu)) (logand (aref (a29k-sr cpu) +sr-alu+) #x1F))
(defun a29k-alu-c  (cpu) (declare (type a29k-cpu cpu)) (if (not (zerop (logand (aref (a29k-sr cpu) +sr-alu+) +alu-c+))) 1 0))

(defun a29k-set-alu-flags (cpu res carry ovf)
  (declare (type a29k-cpu cpu) (type (unsigned-byte 32) res) (type (unsigned-byte 8) carry ovf))
  (let* ((old (aref (a29k-sr cpu) +sr-alu+))
         (keep (logand old (m32 (lognot (logior +alu-z+ +alu-c+ +alu-n+ +alu-v+)))))
         (f (logior keep
                    (if (= res 0) +alu-z+ 0)
                    (if (/= carry 0) +alu-c+ 0)
                    (if (not (zerop (logand res #x80000000))) +alu-n+ 0)
                    (if (/= ovf 0) +alu-v+ 0))))
    (setf (aref (a29k-sr cpu) +sr-alu+) f))
  0)

;;; ---- Big-endian memory (4 KiB flat RAM) ----

(defun a29k-r8 (cpu addr)
  (declare (type a29k-cpu cpu) (type (unsigned-byte 32) addr))
  (aref (a29k-mem cpu) (logand addr #xFFF)))

(defun a29k-w8 (cpu addr v)
  (declare (type a29k-cpu cpu) (type (unsigned-byte 32) addr) (type (unsigned-byte 8) v))
  (setf (aref (a29k-mem cpu) (logand addr #xFFF)) (logand v #xFF)))

(defun a29k-r16 (cpu addr)
  (declare (type a29k-cpu cpu) (type (unsigned-byte 32) addr))
  (logior (ash (the (unsigned-byte 16) (a29k-r8 cpu addr)) 8)
          (a29k-r8 cpu (m32 (+ addr 1)))))

(defun a29k-w16 (cpu addr v)
  (declare (type a29k-cpu cpu) (type (unsigned-byte 32) addr) (type (unsigned-byte 16) v))
  (a29k-w8 cpu addr (logand (ash v -8) #xFF))
  (a29k-w8 cpu (m32 (+ addr 1)) (logand v #xFF))
  v)

(defun a29k-r32 (cpu addr)
  (declare (type a29k-cpu cpu) (type (unsigned-byte 32) addr))
  (logior (ash (the (unsigned-byte 32) (a29k-r16 cpu addr)) 16)
          (a29k-r16 cpu (m32 (+ addr 2)))))

(defun a29k-w32 (cpu addr v)
  (declare (type a29k-cpu cpu) (type (unsigned-byte 32) addr) (type (unsigned-byte 32) v))
  (a29k-w16 cpu addr (logand (ash v -16) #xFFFF))
  (a29k-w16 cpu (m32 (+ addr 2)) (logand v #xFFFF))
  v)

;;; ---- Signed helpers and trap delivery ----

(defun a29k-s32 (v)
  (declare (type (unsigned-byte 32) v))
  (if (not (zerop (logand v #x80000000)))
      (- (the (signed-byte 64) v) #x100000000)
      (the (signed-byte 64) v)))

(defun a29k-bool (pred)
  "Am29000 boolean encoding: bit 31 = 1 (#x80000000) for true, 0 for false"
  (if pred #x80000000 0))

(defun a29k-sext16 (immh imml)
  (declare (type (unsigned-byte 8) immh imml))
  (let ((u (logior (ash (the (unsigned-byte 32) immh) 8) imml)))
    (if (not (zerop (logand u #x8000)))
        (logior u #xFFFF0000)
        u)))

(defun a29k-raise-trap (cpu vn)
  "deliver Am29000 trap vector VN through VAB if VAB!=0, else halt with TRAP=VN+1"
  (declare (type a29k-cpu cpu) (type (unsigned-byte 8) vn))
  (let ((vab (aref (a29k-sr cpu) +sr-vab+)))
    (if (= vab 0)
        (setf (a29k-stop cpu) 1 (a29k-trap cpu) (+ vn 1))
        (let ((target (a29k-r32 cpu (m32 (+ vab (m32 (ash vn 2)))))))
          (setf (aref (a29k-sr cpu) +sr-ops+) (aref (a29k-sr cpu) +sr-cps+)
                (aref (a29k-sr cpu) +sr-pc0+) (a29k-npc cpu)
                (aref (a29k-sr cpu) +sr-pc1+) (a29k-pc cpu)
                (a29k-dpend cpu) 0
                (a29k-npc cpu) target))))
  0)

(defun a29k-schedule-branch (cpu target)
  "schedule delayed branch to TARGET (executed after the 1-instruction delay slot)"
  (declare (type a29k-cpu cpu) (type (unsigned-byte 32) target))
  (setf (a29k-dpend cpu) 1
        (a29k-dtgt cpu) (logand target #xFFFFFFFC))
  0)

(defun a29k-reset (cpu &optional (pc 0) (sp #x200))
  (declare (type a29k-cpu cpu) (type (unsigned-byte 32) pc sp))
  (dotimes (i 128)
    (setf (aref (a29k-gr cpu) i) 0
          (aref (a29k-lr cpu) i) 0
          (aref (a29k-tlb cpu) i) 0))
  (dotimes (i 256) (setf (aref (a29k-sr cpu) i) 0))
  (dotimes (i 4) (setf (aref (a29k-acc cpu) i) 0))
  (setf (aref (a29k-gr cpu) 1) (m32 sp)
        (a29k-pc cpu) (m32 pc)
        (a29k-npc cpu) (m32 pc)
        (a29k-dpend cpu) 0
        (a29k-dtgt cpu) 0
        (a29k-stop cpu) 0
        (a29k-trap cpu) 0)
  0)
