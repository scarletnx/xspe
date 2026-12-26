;;;; cpu.lisp - LoongArch64 Virt CPU boot, MMIO load/store interception and execution loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.virt.loong)

(defun la-try-mmio-insn (cpu insn)
  "Intercept LoongArch immediate load/store (ld.b/h/w/d/bu/hu/wu, st.b/h/w/d: op[31:22] = #x0A0..#x0AB)
   when targeting an MMIO address outside guest RAM -> 1 if handled, else 0."
  (declare (type loongarch cpu) (type u32 insn))
  (let ((op10 (ldb (byte 10 22) insn)))
    (declare (type u32 op10))
    (when (or (< op10 #x0A0) (> op10 #x0AB))
      (return-from la-try-mmio-insn 0))
    (let* ((rd (ldb (byte 5 0) insn))
           (rj (ldb (byte 5 5) insn))
           (si12 (sext 12 (ldb (byte 12 10) insn)))
           (addr (wrap 64 (+ (aref (loongarch-r cpu) rj) si12))))
      (declare (type u32 rd rj) (type u64 addr))
      (when (la-ram-p addr 1) (return-from la-try-mmio-insn 0))
      (cond
        ((<= op10 #x0A3) ; ld.b/h/w/d
         (let* ((sz (case op10 (#x0A0 1) (#x0A1 2) (#x0A2 4) (t 8)))
                (raw (la-mmio-read addr sz))
                (res (case sz (1 (wrap 64 (sext 8 raw))) (2 (wrap 64 (sext 16 raw))) (4 (wrap 64 (sext 32 raw))) (t (wrap 64 raw)))))
           (declare (type u32 sz) (type u64 raw res))
           (when (/= rd 0) (setf (aref (loongarch-r cpu) rd) res))))
        ((<= op10 #x0A7) ; st.b/h/w/d
         (let ((sz (case op10 (#x0A4 1) (#x0A5 2) (#x0A6 4) (t 8))))
           (declare (type u32 sz))
           (la-mmio-write addr sz (aref (loongarch-r cpu) rd))))
        (t ; ld.bu/hu/wu (#x0A8..#x0AA)
         (let* ((sz (case op10 (#x0A8 1) (#x0A9 2) (t 4)))
                (raw (la-mmio-read addr sz)))
           (declare (type u32 sz) (type u64 raw))
           (when (/= rd 0) (setf (aref (loongarch-r cpu) rd) raw)))))
      (setf (loongarch-pc cpu) (wrap 64 (+ (loongarch-pc cpu) 4))
            (loongarch-timer cpu) (wrap 64 (+ (loongarch-timer cpu) 1)))
      1)))

(defun la-virt-boot ()
  (la-virt-reset)
  (let ((c *cpu*))
    (dotimes (i 32) (setf (aref (loongarch-r c) i) 0))
    (setf (loongarch-pc c) *entry*
          (loongarch-npc c) *entry*
          (loongarch-exc c) +exc-none+
          (loongarch-timer c) 0))
  (setq *insns* 0 *cycles* 0 *ticks* 0)
  nil)

(defun la-virt-run-slice (budget)
  (declare (type u32 budget))
  (let ((c *cpu*))
    (dotimes (i budget)
      (when (/= *stop-why* +stop-none+) (return))
      (let ((insn (mem-read 32 (wrap 32 (la-phys-addr (loongarch-pc c))) :le)))
        (declare (type u32 insn))
        (when (= (la-try-mmio-insn c insn) 0)
          (la-step c)
          (let ((exc (loongarch-exc c)))
            (declare (type u8 exc))
            (cond
              ((= exc +exc-none+) nil)
              ((= exc +exc-idle+)
               (setf (loongarch-exc c) +exc-none+))
              ((or (= exc +exc-break+) (= exc +exc-dbcl+))
               (say 1 "virt-loong: BREAK/DBCL at pc " (hex (loongarch-pc c) 16))
               (setq *exit-status* 0 *stop-why* +stop-exit+))
              (t
               (say 0 "virt-loong: exception " (udec exc) " at pc " (hex (loongarch-pc c) 16))
               (setq *stop-why* +stop-fault+))))))
      (setq *insns* (+ *insns* 1) *cycles* (+ *cycles* 1) *ticks* (+ *ticks* 1))
      (when (= (logand *ticks* #xFFFF) 0)
        (goldfish-rtc-tick *rtc* 1000000)
        (la-sync-irqs))))
  (when (= *stop-why* +stop-reset+)
    (la-virt-boot))
  *stop-why*)
