;;;; cpu.lisp - RISC-V Virt CPU boot, MMIO load/store interception, SBI ecall and run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Handles RISC-V Supervisor Binary Interface (SBI v0.2/v1.0) calls on ECALL
;;;; (legacy console putchar/shutdown, Base, TIME, SRST, DBCN) and intercepts
;;;; integer loads/stores targeting board MMIO addresses outside RAM.

(in-package :sys.virt.riscv)

;; SBI extension IDs (RISC-V SBI Specification v1.0)
(defconstant +sbi-ext-legacy-putchar+  #x01)
(defconstant +sbi-ext-legacy-shutdown+ #x08)
(defconstant +sbi-ext-base+            #x10)
(defconstant +sbi-ext-time+            #x54494D45)
(defconstant +sbi-ext-srst+            #x53525354)
(defconstant +sbi-ext-dbcn+            #x4442434E)

(defun rv-handle-sbi (cpu)
  "Handle RISC-V SBI ECALL: a7=EID, a6=FID, a0..a2=args -> a0=err, a1=val."
  (declare (type rv64 cpu))
  (let ((x (rv64-x cpu)))
    (let ((eid (wrap 32 (aref x 17)))
          (fid (wrap 32 (aref x 16)))
          (a0 (aref x 10))
          (a1 (aref x 11)))
      (declare (type u32 eid fid))
      (cond
        ((= eid +sbi-ext-legacy-putchar+)
         (host-write-char (logand a0 #xFF))
         (setf (aref x 10) 0))
        ((= eid +sbi-ext-legacy-shutdown+)
         (say 1 "virt-riscv: SBI legacy shutdown")
         (setq *exit-status* 0 *stop-why* +stop-exit+)
         (setf (aref x 10) 0))
        ((= eid +sbi-ext-base+)
         (setf (aref x 10) 0)
         (setf (aref x 11)
               (case fid
                 (0 #x01000000) ; SBI v1.0
                 (1 1)          ; OpenSBI-compatible impl ID
                 (2 #x00010000) ; impl version
                 (3 (if (or (= a0 +sbi-ext-base+) (= a0 +sbi-ext-time+)
                            (= a0 +sbi-ext-srst+) (= a0 +sbi-ext-dbcn+))
                        1 0))
                 (t 0))))
        ((= eid +sbi-ext-time+)
         (clint-write64 *clint* #x4000 (wrap 64 a0))
         (setf (aref x 10) 0 (aref x 11) 0))
        ((= eid +sbi-ext-srst+)
         (let ((rtype (logand a0 #xFFFFFFFF)))
           (declare (type u32 rtype))
           (if (= rtype 0)
               (progn (say 1 "virt-riscv: SBI SRST shutdown")
                      (setq *exit-status* 0 *stop-why* +stop-exit+))
               (progn (say 1 "virt-riscv: SBI SRST reboot")
                      (setq *stop-why* +stop-reset+))))
         (setf (aref x 10) 0 (aref x 11) 0))
        ((= eid +sbi-ext-dbcn+)
         (cond ((= fid 2) ; debug_console_write_byte
                (host-write-char (logand a0 #xFF))
                (setf (aref x 10) 0 (aref x 11) 0))
               ((= fid 0) ; debug_console_write (a0=num_bytes, a1=base_addr_lo)
                (dotimes (i (min (wrap 32 a0) 4096))
                  (host-write-char (mem-read 8 (wrap 32 (+ a1 i)))))
                (setf (aref x 10) 0 (aref x 11) a0))
               (t (setf (aref x 10) (wrap 32 -2) (aref x 11) 0))))
        (t
         (setf (aref x 10) (wrap 32 -2) (aref x 11) 0)))))
  (setf (rv64-exc cpu) +exc-none+
        (rv64-pc cpu) (wrap 32 (+ (rv64-pc cpu) 4)))
  nil)

(defmacro rv-xwrap (v)
  `(wrap ,isa.rv64:*rv-xlen* ,v))

(defun rv-try-mmio-insn (cpu insn)
  "If INSN is a RISC-V integer load (0x03) or store (0x23) targeting an MMIO address outside RAM,
   execute it via RV-MMIO-READ / RV-MMIO-WRITE and advance PC -> 1, else 0."
  (declare (type rv64 cpu) (type u32 insn))
  (let ((op (logand insn #x7F)))
    (declare (type u32 op))
    (cond
      ((= op #x03) ; LOAD: lb/lh/lw/ld/lbu/lhu/lwu
       (let* ((rd (ldb (byte 5 7) insn))
              (f3 (ldb (byte 3 12) insn))
              (rs1 (ldb (byte 5 15) insn))
              (imm (sext 12 (ldb (byte 12 20) insn)))
              (addr (wrap 64 (+ (aref (rv64-x cpu) rs1) imm))))
         (declare (type u32 rd f3 rs1) (type u64 addr))
         (when (rv-ram-p addr 1) (return-from rv-try-mmio-insn 0))
         (let* ((sz (case (logand f3 3) (0 1) (1 2) (2 4) (t 8)))
                (raw (rv-mmio-read addr sz))
                (res (case f3
                       (0 (sext 8 raw))
                       (1 (sext 16 raw))
                       (2 (sext 32 raw))
                       (3 raw)
                       (4 (logand raw #xFF))
                       (5 (logand raw #xFFFF))
                       (6 (logand raw #xFFFFFFFF))
                       (t raw))))
           (declare (type u32 sz) (type u64 raw res))
           (when (/= rd 0)
             (setf (aref (rv64-x cpu) rd) (rv-xwrap res)))
           (setf (rv64-pc cpu) (rv-xwrap (+ (rv64-pc cpu) 4)))
           1)))
      ((= op #x23) ; STORE: sb/sh/sw/sd
       (let* ((f3 (ldb (byte 3 12) insn))
              (rs1 (ldb (byte 5 15) insn))
              (rs2 (ldb (byte 5 20) insn))
              (imm (sext 12 (logior (ash (ldb (byte 7 25) insn) 5) (ldb (byte 5 7) insn))))
              (addr (wrap 64 (+ (aref (rv64-x cpu) rs1) imm))))
         (declare (type u32 f3 rs1 rs2) (type u64 addr))
         (when (rv-ram-p addr 1) (return-from rv-try-mmio-insn 0))
         (let ((sz (case (logand f3 3) (0 1) (1 2) (2 4) (t 8))))
           (declare (type u32 sz))
           (rv-mmio-write addr sz (aref (rv64-x cpu) rs2))
           (setf (rv64-pc cpu) (rv-xwrap (+ (rv64-pc cpu) 4)))
           1)))
      (t 0))))

(defun rv-virt-boot ()
  (rv-virt-reset)
  (let ((c *cpu*))
    (dotimes (i 32) (setf (aref (rv64-x c) i) 0))
    (setf (rv64-pc c) (wrap 32 *entry*)
          (rv64-npc c) (wrap 32 *entry*)
          (rv64-exc c) +exc-none+
          (aref (rv64-x c) 10) 0                     ; a0 = hartid 0
          (aref (rv64-x c) 11) (wrap 32 *dtb-addr*))) ; a1 = DTB PA
  (setq *insns* 0 *cycles* 0 *ticks* 0)
  nil)

(defun rv-virt-run-slice (budget)
  (declare (type u32 budget))
  (let ((c *cpu*))
    (dotimes (i budget)
      (when (/= *stop-why* +stop-none+) (return))
      (let ((insn (rv64-fetch (rv64-pc c))))
        (declare (type u32 insn))
        (when (= (rv-try-mmio-insn c insn) 0)
          (rv64-step c)
          (let ((exc (rv64-exc c)))
            (declare (type u8 exc))
            (cond
              ((= exc +exc-none+) nil)
              ((= exc +exc-ecall+) (rv-handle-sbi c))
              ((= exc +exc-ebreak+)
               (say 1 "virt-riscv: EBREAK at pc " (hex (rv64-pc c) 8))
               (setq *exit-status* 0 *stop-why* +stop-exit+))
              (t
               (say 0 "virt-riscv: exception " (udec exc) " at pc " (hex (rv64-pc c) 8))
               (setq *stop-why* +stop-fault+))))))
      (setq *insns* (+ *insns* 1) *cycles* (+ *cycles* 1) *ticks* (+ *ticks* 1))
      (when (= (logand *ticks* #xFF) 0)
        (clint-tick *clint* 256))
      (when (= (logand *ticks* #xFFFF) 0)
        (goldfish-rtc-tick *rtc* 1000000)
        (rv-sync-irqs))))
  (when (= *stop-why* +stop-reset+)
    (rv-virt-boot))
  *stop-why*)
