;;;; dev.lisp - CDC Cyber 180 segmented PVA MMU, ring protection and console/maintenance MMIO tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.cy180)

(defun test-cy180-dev ()
  (cy180-power-on 1 1 0 0 1)
  (setq *con-host-echo* 0)

  ;; 1. Cross-segment PVA writes/reads in Monitor mode (Seg 1 -> phys 0x10000, Seg 2 -> phys 0x20000)
  (let ((p1 (cy180-make-pva 1 1 #x0020))
        (p2 (cy180-make-pva 1 2 #x0040))
        (p3 (cy180-make-pva 1 3 #x0008)))
    (declare (type u64 p1 p2 p3))
    (isa.cy180:cy180-vmem-write64 *cpu* p1 #x1122334455667788)
    (isa.cy180:cy180-vmem-write64 *cpu* p2 #xAABBCCDDEEFF0011)
    (isa.cy180:cy180-vmem-write64 *cpu* p3 #xCAFEBABE00000180)
    (say 0 "segs "
         (hex (isa.cy180:cy180-vmem-read64 *cpu* p1) 16) " "
         (hex (isa.cy180:cy180-vmem-read64 *cpu* p2) 16) " "
         (hex (cy180-phys-read64 #x10020) 16) " "
         (hex (cy180-phys-read64 #x20040) 16)))

  ;; 2. Ring-bracket protection in User mode (ring 11, mon=0):
  ;;    Seg 1 (W=15) writable; Seg 0 (W=1) write -> +exc-prot-fault+; Seg 3 (R=1) read -> +exc-prot-fault+
  (cy180-reset *cpu* (cy180-make-pva 11 0 #x0100) 0)
  (isa.cy180:cy180-vmem-write64 *cpu* (cy180-make-pva 11 1 #x0080) #xDEADBEEF)
  (let ((ok-r (isa.cy180:cy180-vmem-read64 *cpu* (cy180-make-pva 11 1 #x0080)))
        (e-ok (cy180-exc *cpu*)))
    (declare (type u64 ok-r) (type u8 e-ok))
    (isa.cy180:cy180-vmem-write64 *cpu* (cy180-make-pva 11 0 #x0080) #x9999)
    (let ((e-w0 (cy180-exc *cpu*))
          (t-w0 (cy180-tpva *cpu*)))
      (declare (type u8 e-w0) (type u64 t-w0))
      (setf (cy180-exc *cpu*) +exc-none+)
      (isa.cy180:cy180-vmem-read64 *cpu* (cy180-make-pva 11 3 #x0008))
      (let ((e-r3 (cy180-exc *cpu*)))
        (declare (type u8 e-r3))
        (setf (cy180-exc *cpu*) +exc-none+)
        ;; Unmapped segment 9 -> +exc-seg-fault+
        (isa.cy180:cy180-vmem-read64 *cpu* (cy180-make-pva 11 9 #x0000))
        (let ((e-s9 (cy180-exc *cpu*)))
          (declare (type u8 e-s9))
          (say 0 "ring11 ok " (hex ok-r 8) " e=" (udec e-ok)
               " w0=" (udec e-w0) " tpva=" (hex t-w0 12)
               " r3=" (udec e-r3) " s9=" (udec e-s9))))))

  ;; 3. Segment 15 Console & Maintenance Channel MMIO
  (cy180-reset *cpu* (cy180-make-pva 11 0 #x0100) 0)
  (cy180-con-reset)
  (let ((mid (isa.cy180:cy180-vmem-read32 *cpu* (cy180-make-pva 11 +io-seg+ #x08)))
        (st0 (isa.cy180:cy180-vmem-read32 *cpu* (cy180-make-pva 11 +io-seg+ #x04))))
    (declare (type u32 mid st0))
    (isa.cy180:cy180-vmem-write8 *cpu* (cy180-make-pva 11 +io-seg+ #x00) 67) ; 'C'
    (isa.cy180:cy180-vmem-write8 *cpu* (cy180-make-pva 11 +io-seg+ #x00) 49) ; '1'
    (isa.cy180:cy180-vmem-write8 *cpu* (cy180-make-pva 11 +io-seg+ #x00) 56) ; '8'
    (isa.cy180:cy180-vmem-write8 *cpu* (cy180-make-pva 11 +io-seg+ #x00) 48) ; '0'
    (say 0 "mmio id " (hex mid 8) " st " (udec st0) " len " (udec *con-out-len*))
    (host-write-string "con ")
    (dotimes (i *con-out-len*) (host-write-char (aref *con-out* i)))
    (host-newline)))

#+ctil (test-cy180-dev)
