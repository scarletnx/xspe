;;;; srm.lisp - Alpha SRM HWRPB construction and PALcode / ELF64 kernel loader.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; HWRPB structure per [AAH] Part II-B ch. 2 and [QEMU] hw/alpha/dp264.c *(unverified)*.

(in-package :sys.clipper)

(defun srm-build-hwrpb ()
  "Write minimal SRM Hardware Restart Parameter Block at +HWRPB-ADDR+ (0x10000)."
  (let ((base +hwrpb-addr+))
    (declare (type u32 base))
    (dotimes (i #x2000) (mem-write 8 (+ base i) 0))
    (with-machine-model (clipper)
      (mem-write 64 (+ base #x00) base :le)                     ; phys_addr
      (mem-write 64 (+ base #x08) #x0042505257480000 :le)       ; "HWRPB\0\0" signature
      (mem-write 64 (+ base #x10) 6 :le)                        ; revision
      (mem-write 64 (+ base #x18) #x2000 :le)                   ; size
      (mem-write 64 (+ base #x20) 0 :le)                        ; primary CPU ID
      (mem-write 64 (+ base #x28) 8192 :le)                     ; page size (8 KiB)
      (mem-write 64 (+ base #x30) 44 :le)                       ; physical address bits (EV67)
      (mem-write 64 (+ base #x38) 255 :le)                      ; max ASN
      (mem-write 64 (+ base #x50) (model-value :sys-type) :le)  ; sys_type = 34 (Tsunami)
      (mem-write 64 (+ base #x58) (model-value :sys-variation) :le) ; sys_variation = 7 (Clipper)
      (mem-write 64 (+ base #x68) #x400000 :le)                 ; intr_freq (1024 Hz << 12)
      (mem-write 64 (+ base #x70) +cpu-hz+ :le)                 ; cycle_freq
      (mem-write 64 (+ base #x90) 1 :le)                        ; nr_processors
      (mem-write 64 (+ base #x98) #x200 :le)                    ; processor_size
      (mem-write 64 (+ base #xA0) #x200 :le)                    ; processor_offset
      (mem-write 64 (+ base #xC8) #x1000 :le)                   ; mddt_offset
      ;; Memory Data Descriptor Table (MDDT) at base + 0x1000: 1 cluster covering RAM
      (mem-write 64 (+ base #x1000) 0 :le)                      ; checksum
      (mem-write 64 (+ base #x1008) 0 :le)                      ; imp_data_pa
      (mem-write 64 (+ base #x1010) 1 :le)                      ; numclusters
      (mem-write 64 (+ base #x1018) 0 :le)                      ; cluster 0 start_pfn
      (mem-write 64 (+ base #x1020) (ash *ram-size* -13) :le)   ; cluster 0 numpages
      ;; HWRPB 64-bit additive checksum over first 0x118 bytes (stored at 0x118)
      (let ((sum 0))
        (declare (type u64 sum))
        (dotimes (k 35)
          (setq sum (wrap 64 (+ sum (mem-read 64 (+ base (* k 8)) :le)))))
        (mem-write 64 (+ base #x118) sum :le))))
  nil)

(defun load-elf64-or-raw (ea size default-pa)
  "Load ELF64 (EM_ALPHA) or raw binary from staging EA (SIZE bytes) -> entry PC, or 0 on error."
  (declare (type u32 ea size) (type u64 default-pa))
  (if (and (>= size 64)
           (= (mem-read 32 ea :le) #x464C457F)
           (= (mem-read 8 (+ ea 4)) 2)
           (= (mem-read 8 (+ ea 5)) 1)
           (= (mem-read 16 (+ ea 18) :le) +em-alpha+))
      (let ((entry (mem-read 64 (+ ea 24) :le))
            (phoff (mem-read 64 (+ ea 32) :le))
            (phent (mem-read 16 (+ ea 54) :le))
            (phnum (mem-read 16 (+ ea 56) :le)))
        (declare (type u64 entry phoff) (type u32 phent phnum))
        (dotimes (i phnum)
          (let* ((ph (wrap 32 (+ ea phoff (* i phent))))
                 (ptype (mem-read 32 ph :le)))
            (declare (type u32 ph ptype))
            (when (= ptype 1)
              (let ((off (mem-read 64 (+ ph 8) :le))
                    (pa (logand (mem-read 64 (+ ph 24) :le) #x3FFFFFFF))
                    (filesz (mem-read 64 (+ ph 32) :le))
                    (memsz (mem-read 64 (+ ph 40) :le)))
                (declare (type u64 off pa filesz memsz))
                (when (and (<= (+ off filesz) size) (<= (+ pa memsz) *ram-size*))
                  (guest-move (wrap 32 pa) (wrap 32 (+ ea off)) (wrap 32 filesz))
                  (when (> memsz filesz)
                    (guest-zero (wrap 32 (+ pa filesz)) (wrap 32 (- memsz filesz)))))))))
        entry)
      ;; Raw binary: copy to DEFAULT-PA
      (let ((pa (wrap 32 (logand default-pa #x3FFFFFFF))))
        (declare (type u32 pa))
        (when (<= (+ pa size) *ram-size*)
          (guest-move pa ea size))
        default-pa)))
