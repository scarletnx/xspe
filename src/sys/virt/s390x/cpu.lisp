;;;; cpu.lisp - s390x CCW Virt CPU IPL, SERVC (SCLP), DIAG 500/308 and execution loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.virt.s390x)

(defun s390x-try-hypercall (cpu pc)
  "Intercept SERVC (0xB220: SCLP) and DIAG 500h/308h (0x83: KVM VirtIO-CCW notify & IPL) -> 1 if handled."
  (declare (type s390 cpu) (type u32 pc))
  (when (>= (+ pc 4) *ram-size*) (return-from s390x-try-hypercall 0))
  (let ((w (mem-read 32 pc :be)))
    (declare (type u32 w))
    (cond
      ;; SERVC R1, R2: B220 00 R1 R2
      ((= (ash w -16) #xB220)
       (let* ((r1 (ldb (byte 4 4) w))
              (r2 (ldb (byte 4 0) w))
              (cmd (wrap 32 (aref (s390-g cpu) r1)))
              (sccb (wrap 32 (aref (s390-g cpu) r2)))
              (cc (sclp-handle cmd sccb)))
         (declare (type u32 r1 r2 cmd sccb cc))
         (setf (s390-cc cpu) (wrap 8 cc)
               (s390-pc cpu) (wrap 64 (+ pc 4))
               (s390-npc cpu) (s390-pc cpu))
         1))
      ;; DIAG R1, R3, D2(B2): 83 R1 R3 B2 D2[11:0]
      ((= (ash w -24) #x83)
       (let* ((r1 (ldb (byte 4 20) w))
              (r3 (ldb (byte 4 16) w))
              (b2 (ldb (byte 4 12) w))
              (d2 (ldb (byte 12 0) w))
              (code (logand (+ d2 (if (= b2 0) 0 (wrap 32 (aref (s390-g cpu) b2)))) #xFFFF)))
         (declare (type u32 r1 r3 b2 d2 code))
         (cond
           ((= code #x500) ; KVM_S390_VIRTIO_CCW_NOTIFY (GR1=3, GR2=schid, GR3=vq)
            (let ((sub (wrap 32 (aref (s390-g cpu) 1)))
                  (sch (logand (wrap 32 (aref (s390-g cpu) 2)) #xFFFF))
                  (vq (wrap 32 (aref (s390-g cpu) 3))))
              (declare (type u32 sub sch vq))
              (if (= sub 3)
                  (let ((d (ccw-vio-of (wrap 16 sch))))
                    (when d
                      (let ((ev (vio-ccw-notify d vq)))
                        (ccw-dispatch-event (wrap 16 sch) ev)))
                    (setf (aref (s390-g cpu) 2) 0))
                  (setf (aref (s390-g cpu) 2) (wrap 64 -38)))) ; -ENOSYS
            (setf (s390-pc cpu) (wrap 64 (+ pc 4)) (s390-npc cpu) (s390-pc cpu))
            1)
           ((= code #x308) ; DIAG 308 IPL / reset / shutdown
            (let ((sub (logand (wrap 32 (aref (s390-g cpu) r3)) #xFF)))
              (declare (type u32 sub))
              (cond ((or (= sub 0) (= sub 1) (= sub 3) (= sub 4))
                     (say 1 "virt-s390x: DIAG 308 reset/re-IPL")
                     (setq *stop-why* +stop-reset+))
                    (t
                     (setf (aref (s390-g cpu) (logand (+ r1 1) 15)) #x0001))))
            (setf (s390-pc cpu) (wrap 64 (+ pc 4)) (s390-npc cpu) (s390-pc cpu))
            1)
           (t 0))))
      (t 0))))

(defun s390x-virt-boot ()
  (s390x-virt-reset)
  (let ((c *cpu*))
    (dotimes (i 16) (setf (aref (s390-g c) i) 0 (aref (s390-f c) i) 0 (aref (s390-cr c) i) 0))
    (setf (aref (s390-cr c) 0) #x000000E0
          (s390-msize c) *ram-size*
          (s390-px c) 0
          (s390-tod c) 0
          (s390-iopend c) 0
          (s390-extpend c) 0
          (s390-exc c) 0
          (s390-stop c) 0
          (s390-refused c) 0)
    ;; Initial IPL PSW at lowcore 0x0000 (64-bit z/Architecture short/extended PSW)
    (mem-write 64 0 #x0008000080000000 :be)
    (mem-write 64 8 *entry* :be)
    (zarch-start c *entry*))
  (setq *insns* 0 *cycles* 0 *ticks* 0)
  nil)

(defun s390x-virt-run-slice (budget)
  (declare (type u32 budget))
  (let ((c *cpu*))
    (dotimes (i budget)
      (when (/= *stop-why* +stop-none+) (return))
      (let ((pc (wrap 32 (s390-pc c))))
        (declare (type u32 pc))
        (when (= (s390x-try-hypercall c pc) 0)
          (zarch-step c)
          (cond
            ((/= (s390-stop c) 0)
             (say 0 "virt-s390x: zarch stopped (" (udec (s390-stop c)) ") at pc " (hex (s390-pc c) 16))
             (setq *stop-why* +stop-fault+))
            ((/= (s390-exc c) 0)
             (say 0 "virt-s390x: exception " (udec (s390-exc c)) " at pc " (hex (s390-pc c) 16))
             (setq *stop-why* +stop-fault+))
            ((and (s370-wait-p c) (= (s390-iopend c) 0) (= (s390-extpend c) 0))
             (say 1 "virt-s390x: disabled wait at pc " (hex (s390-pc c) 16))
             (setq *exit-status* 0 *stop-why* +stop-exit+)))))
      (setf (s390-tod c) (wrap 64 (+ (s390-tod c) 1024)))
      (setq *insns* (+ *insns* 1) *cycles* (+ *cycles* 1) *ticks* (+ *ticks* 1))
      (when (= (logand *ticks* #xFF) 0) (css-tick))))
  (when (= *stop-why* +stop-reset+)
    (s390x-virt-boot))
  *stop-why*)
