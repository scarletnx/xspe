;;;; dev.lisp - CDC Cyber 205 bit-addressed memory, 4 KiB page table, protection faults, and Station MMIO tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.cy205)

(defun test-cy205-dev ()
  (cy205-power-on 1 0 1)
  (setq *con-host-echo* 0)

  ;; 1. Bit-addressed 64-bit word memory & 4 KiB page remapping:
  ;;    Map virtual page 100 (0x64000 byte) -> physical page 5 (0x05000) writable=1
  (cy205-map-page 100 #x05000 1)
  (cy200-write-64 *cpu* (* #x64010 8) #x1122334455667788)
  (let ((via-v (cy200-read-64 *cpu* (* #x64010 8)))
        (via-p (cy205-phys-word (+ (ash #x05000 -3) 2))))
    (declare (type u64 via-v via-p))
    (say 0 "remap " (hex via-v 16) " " (hex via-p 16)))

  ;; 2. Read-only page protection in Job mode (mon=0) and unmapped page fault:
  ;;    Map virtual page 101 (0x65000) -> physical 0x06000 read-only (writable=0)
  (cy205-map-page 101 #x06000 0)
  (cy200-write-64 *cpu* (* #x06000 8) #xCAFEBABE00000205)
  (cy200-reset *cpu* 0 0)               ; Job mode (mon=0)
  (let ((ro-r (cy200-read-64 *cpu* (* #x65000 8)))
        (e-ro (cy200-exc *cpu*)))
    (declare (type u64 ro-r) (type u8 e-ro))
    (cy200-write-64 *cpu* (* #x65000 8) #x9999)
    (let ((e-wr (cy200-exc *cpu*))
          (fa-wr (cy200-faddr *cpu*)))
      (declare (type u8 e-wr) (type u64 fa-wr))
      (setf (cy200-exc *cpu*) +exc-none+)
      ;; Unmapped page 200 (0xC8000) -> +exc-page-fault+
      (cy200-read-64 *cpu* (* #xC8000 8))
      (let ((e-un (cy200-exc *cpu*))
            (fa-un (cy200-faddr *cpu*)))
        (declare (type u8 e-un) (type u64 fa-un))
        (say 0 "prot r=" (hex ro-r 16) " e=" (udec e-ro)
             " wr=" (udec e-wr) " fa=" (hex fa-wr 12)
             " un=" (udec e-un) " fa2=" (hex fa-un 12)))))

  ;; 3. Station Processor Channel MMIO (virtual page 240 = byte 0xF0000, bit 0x780000)
  (cy200-reset *cpu* 0 0)
  (cy205-con-reset)
  (let ((sid (cy200-read-32 *cpu* (* (+ +io-byte-base+ #x08) 8)))
        (st0 (cy200-read-32 *cpu* (* (+ +io-byte-base+ #x04) 8))))
    (declare (type u32 sid st0))
    (cy200-write-byte *cpu* (* +io-byte-base+ 8) 67) ; 'C'
    (cy200-write-byte *cpu* (* +io-byte-base+ 8) 50) ; '2'
    (cy200-write-byte *cpu* (* +io-byte-base+ 8) 48) ; '0'
    (cy200-write-byte *cpu* (* +io-byte-base+ 8) 53) ; '5'
    (say 0 "station id " (hex sid 8) " st " (udec st0) " len " (udec *con-out-len*))
    (host-write-string "con ")
    (dotimes (i *con-out-len*) (host-write-char (aref *con-out* i)))
    (host-newline)))

#+ctil (test-cy205-dev)
