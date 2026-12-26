;;;; lle_hw.lisp - unit tests for Xbox 360 LLE hardware (sec, bit-41 MMIO, SMC, Xenos, SFCX, SATA, IIC, boot).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.x360.hw)

(defparameter *fail* 0)
(defun chk (name got want)
  (when (/= got want)
    (setq *fail* (+ *fail* 1))
    (format t "FAIL ~A: got ~X want ~X~%" name got want)))

(defun run-lle-tests ()
  (mem-reset)

  ;; 1. *soc-tb-enabled* via BIU 0x200_0006_11A0 (no collision with lib:*tb-enabled*)
  (chk "biu tb default" (phys-read #x200000611A0 8) 1)
  (phys-write #x200000611A0 8 0)
  (chk "biu tb disabled" *soc-tb-enabled* 0)
  (phys-write #x200000611A0 8 1)
  (chk "biu tb enabled" *soc-tb-enabled* 1)

  ;; 2. Bit-41 MMIO windows (0x80000200_xxxx_xxxx -> 0x200_xxxx_xxxx) and 32-bit BAR aliases
  (chk "smc uart status bit41" (phys-read #x80000200EA001018 4) #x02000000)
  (chk "smc uart status alias" (phys-read #x00000000EA001018 4) #x02000000)
  (chk "pci host vid/did bit41" (phys-read #x80000200D0000000 4) #x14140058)
  (chk "xgpu rbbm status bit41" (phys-read #x80000200EC800E40 4) #x40000000)

  ;; 3. SMC UART TX (32-bit BE (ch << 24) and 1-byte direct write)
  (phys-write #x80000200EA001014 4 (ash 65 24)) ; 'A'
  (phys-write #x80000200EA001014 1 66)          ; 'B'
  (chk "smc uart buffered len" *smc-uart-n* 2)
  (chk "smc uart ch0" (aref *smc-uart-buf* 0) 65)
  (chk "smc uart ch1" (aref *smc-uart-buf* 1) 66)
  (setq *smc-uart-n* 0)

  ;; 4. Xenos 32x32 macrotile bijection (zero collisions across all 1024 pixels)
  (let ((seen (make-array 1024 :element-type 'u8 :initial-element 0))
        (dups 0))
    (declare (type u32 dups))
    (dotimes (y 32)
      (dotimes (x 32)
        (let ((off (xgpu-tiled-offset x y 32)))
          (declare (type u32 off))
          (if (or (>= off 4096) (/= (logand off 3) 0))
              (setq dups (+ dups 1))
              (let ((slot (ash off -2)))
                (declare (type u32 slot))
                (when (/= (aref seen slot) 0) (setq dups (+ dups 1)))
                (setf (aref seen slot) 1))))))
    (chk "xgpu tiled bijection" dups 0))

  ;; 5. Xenos scratch writeback matches BE GDDR3 endianness (xgpu-ram-rd32)
  (phys-write #x80000200EC800770 4 (bswap 32 1))          ; SCRATCH_UMSK = bit 0
  (phys-write #x80000200EC800774 4 (bswap 32 #x00100000)) ; SCRATCH_ADDR = 0x100000
  (phys-write #x80000200EC800578 4 (bswap 32 #xCAFEBABE)) ; SCRATCH_REG0
  (chk "xgpu scratch be" (xgpu-ram-rd32 #x00100000) #xCAFEBABE)

  ;; 6. SFCX 26-bit ECC (poly 0x06954559, 4198 bits) & linear read preserves *sfcx-pbuf*
  (let ((zbuf (make-array 528 :element-type 'u8 :initial-element 0)))
    (chk "sfcx ecc all-zero" (sfcx-compute-ecc zbuf) #x03FFFFFF)
    (setf (aref zbuf 0) 1)
    (chk "sfcx ecc nonzero differs" (if (/= (sfcx-compute-ecc zbuf) #x03FFFFFF) 1 0) 1))
  (setf (aref *sfcx-pbuf* 0) #x5A)
  (phys-read #x80000200C8000000 1)
  (chk "sfcx linear preserves pbuf" (aref *sfcx-pbuf* 0) #x5A)

  ;; 7. Sub-word MMIO lane RMW (SATA BM_PRDT, ENET MAC_LO)
  (phys-write #x80000200EA00132C 4 (bswap 32 #x12345678))
  (phys-write #x80000200EA00132E 2 (bswap 16 #xABCD))
  (chk "sata prdt subword rmw" (sc-bm-prdt *sata-hdd*) #xABCD5678)

  (phys-write #x80000200EA001478 4 (bswap 32 #x11223344))
  (phys-write #x80000200EA001479 1 #x99)
  (chk "enet mac-lo subword rmw" *enet-mac-lo* #x11229944)

  ;; 8. Xenon IIC raise/ack/EOI
  (phys-write #x20000050008 8 0)        ; thread 0 task_pri = 0
  (iic-raise 1 +prio-smm+)
  (chk "iic signal" (iic-signal 0) 1)
  (chk "iic ack prio" (phys-read #x20000050058 8) +prio-smm+)
  (chk "iic task pri raised" (phys-read #x20000050008 8) +prio-smm+)
  (phys-write #x20000050060 8 0)        ; EOI pops task_pri back to 0
  (chk "iic eoi restored" (phys-read #x20000050008 8) 0)

  ;; 9. Unassigned count stayed 0 (every bit-41 MMIO window resolved)
  (chk "unassigned zero" *unassigned* 0)

  (format t "x360_lle_hw: ~D failures~%" *fail*))

(run-lle-tests)
