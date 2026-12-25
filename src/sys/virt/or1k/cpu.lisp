;;;; cpu.lisp - OpenRISC Virt / or1k-sim CPU boot, MMIO interception and system run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.virt.or1k)

(defun or1k-try-mmio-insn (cpu insn)
  "Intercept OpenRISC loads (0x21..0x26) and stores (0x35..0x37) targeting MMIO outside RAM -> 1 if handled."
  (declare (type or1k cpu) (type u32 insn))
  (let ((op (ldb (byte 6 26) insn)))
    (declare (type u32 op))
    (cond
      ((and (>= op #x21) (<= op #x26)) ; l.lwz/l.lws/l.lbz/l.lbs/l.lhz/l.lhs
       (let* ((rd (ldb (byte 5 21) insn))
              (ra (ldb (byte 5 16) insn))
              (imm (sext 16 (ldb (byte 16 0) insn)))
              (addr (wrap 32 (+ (aref (or1k-r cpu) ra) imm))))
         (declare (type u32 rd ra addr))
         (when (< addr *ram-size*) (return-from or1k-try-mmio-insn 0))
         (let* ((sz (case op ((#x21 #x22) 4) ((#x23 #x24) 1) (t 2)))
                (raw (or1k-mmio-read addr sz))
                (res (case op
                       (#x24 (wrap 32 (sext 8 raw)))
                       (#x26 (wrap 32 (sext 16 raw)))
                       (t raw))))
           (when (/= rd 0) (setf (aref (or1k-r cpu) rd) res))
           (or1k-reset-pc cpu (or1k-npc cpu))
           1)))
      ((and (>= op #x35) (<= op #x37)) ; l.sw/l.sb/l.sh
       (let* ((immhi (ldb (byte 5 21) insn))
              (ra (ldb (byte 5 16) insn))
              (rb (ldb (byte 5 11) insn))
              (immlo (ldb (byte 11 0) insn))
              (imm (sext 16 (logior (ash immhi 11) immlo)))
              (addr (wrap 32 (+ (aref (or1k-r cpu) ra) imm))))
         (declare (type u32 immhi ra rb immlo addr))
         (when (< addr *ram-size*) (return-from or1k-try-mmio-insn 0))
         (let ((sz (case op (#x35 4) (#x36 1) (t 2))))
           (or1k-mmio-write addr sz (aref (or1k-r cpu) rb))
           (or1k-reset-pc cpu (or1k-npc cpu))
           1)))
      (t 0))))

(defun or1k-virt-boot ()
  (or1k-virt-reset)
  (let ((c *cpu*))
    (or1k-reset-sys c)
    (or1k-reset-pc c *entry*)
    (setf (aref (or1k-r c) 3) *dtb-addr*)) ; r3 = DTB PA
  (setq *insns* 0 *cycles* 0 *ticks* 0)
  nil)

(defun or1k-virt-run-slice (budget)
  (declare (type u32 budget))
  (let ((c *cpu*))
    (dotimes (i budget)
      (when (/= *stop-why* +stop-none+) (return))
      (let ((insn (or1k-fetch (or1k-pc c))))
        (declare (type u32 insn))
        ;; l.nop 1 (0x15000001): OpenRISC simulator exit convention
        (cond
          ((= insn #x15000001)
           (setq *exit-status* (aref (or1k-r c) 3) *stop-why* +stop-exit+))
          ((= (or1k-try-mmio-insn c insn) 0)
           (or1k-step-sys c))))
      (setq *insns* (+ *insns* 1) *cycles* (+ *cycles* 1) *ticks* (+ *ticks* 1))
      (when (= (logand *ticks* #xFFFF) 0)
        (goldfish-rtc-tick *rtc* 1000000)
        (or1k-sync-irqs))))
  (when (= *stop-why* +stop-reset+)
    (or1k-virt-boot))
  *stop-why*)
