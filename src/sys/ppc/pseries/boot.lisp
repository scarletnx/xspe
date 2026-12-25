;;;; boot.lisp - ELF64 / raw firmware and kernel loader for PowerPC pSeries / PowerNV.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.pseries)

(defconstant +em-ppc64+ 21)

(defun be16 (a) (declare (type u32 a)) (mem-read 16 a :be))
(defun be32 (a) (declare (type u32 a)) (mem-read 32 a :be))
(defun be64 (a) (declare (type u32 a)) (mem-read 64 a :be))

(defun load-elf64 (stage size)
  "Load a big-endian ELF64 PowerPC64 image from STAGE of SIZE bytes -> fmt- status."
  (declare (type u32 stage size))
  (cond
    ((< size 64) fmt-e-format)
    ((or (/= (mem-read 8 (+ stage 4)) 2)
         (/= (mem-read 8 (+ stage 5)) 2)
         (/= (be16 (+ stage 18)) +em-ppc64+))
     (say 0 "pseries: ELF is not 64-bit big-endian PowerPC (EM_PPC64)")
     fmt-e-unsupported)
    (t
     (let ((entry (be64 (+ stage 24)))
           (phoff (wrap 32 (be64 (+ stage 32))))
           (phent (be16 (+ stage 54)))
           (phnum (be16 (+ stage 56)))
           (r fmt-ok))
       (declare (type u64 entry) (type u32 phoff phent phnum) (type s32 r))
       (dotimes (i phnum)
         (let ((ph (+ stage phoff (* i phent))))
           (declare (type u32 ph))
           (when (and (= r fmt-ok) (= (be32 ph) 1))
             (let ((off (wrap 32 (be64 (+ ph 8))))
                   (pa (wrap 32 (be64 (+ ph 24))))
                   (filesz (wrap 32 (be64 (+ ph 32))))
                   (memsz (wrap 32 (be64 (+ ph 40)))))
               (declare (type u32 off pa filesz memsz))
               (if (or (> (+ off filesz) size) (> filesz memsz) (> (+ pa memsz) *ram-size*))
                   (setq r fmt-e-format)
                   (progn
                     (guest-move pa (+ stage off) filesz)
                     (guest-zero (+ pa filesz) (- memsz filesz))))))))
       (when (= r fmt-ok)
         (setq *entry* entry)
         (say 1 "pseries: ELF64 loaded, entry " (hex entry 16)))
       r))))

(defun pseries-load-image (arg)
  "Load ELF64 or flat binary image from CLI argument ARG -> fmt- status."
  (declare (type u32 arg))
  (let* ((p (stage-alloc 4096))
         (n (host-arg arg p 4096))
         (h (if (<= n 0) -1 (host-file-open p (wrap 32 n)))))
    (declare (type s64 n) (type s32 h))
    (when (< h 0)
      (say 0 "pseries: cannot open image")
      (return-from pseries-load-image fmt-e-io))
    (let ((sz (host-file-size h)))
      (declare (type s64 sz))
      (when (or (<= sz 0) (> sz *ram-size*))
        (host-file-close h)
        (say 0 "pseries: image size out of range")
        (return-from pseries-load-image fmt-e-space))
      (let* ((u32sz (wrap 32 sz))
             (st (stage-alloc u32sz))
             (got (host-file-read h 0 st u32sz)))
        (declare (type u32 u32sz st) (type s64 got))
        (host-file-close h)
        (when (/= got sz) (return-from pseries-load-image fmt-e-io))
        (if (and (>= u32sz 64) (= (be32 st) #x7F454C46))
            (load-elf64 st u32sz)
            (progn
              (guest-move 0 st u32sz)
              (setq *entry* #x00000100)
              (say 1 "pseries: raw image " (udec u32sz) " bytes at 0, entry 0x100")
              fmt-ok))))))

(defun pseries-load-rom (arg)
  "Load optional PNOR / SLOF firmware image from CLI argument ARG -> fmt- status."
  (declare (type u32 arg))
  (let* ((p (stage-alloc 4096))
         (n (host-arg arg p 4096))
         (h (if (<= n 0) -1 (host-file-open p (wrap 32 n)))))
    (declare (type s64 n) (type s32 h))
    (when (< h 0)
      (say 0 "pseries: cannot open firmware ROM")
      (return-from pseries-load-rom fmt-e-io))
    (let ((sz (host-file-size h)))
      (declare (type s64 sz))
      (when (or (<= sz 0) (> sz +rom-max+))
        (host-file-close h)
        (return-from pseries-load-rom fmt-e-space))
      (let* ((u32sz (wrap 32 sz))
             (got (host-file-read h 0 +rom-base+ u32sz)))
        (declare (type u32 u32sz) (type s64 got))
        (host-file-close h)
        (when (/= got sz) (return-from pseries-load-rom fmt-e-io))
        (setq *rom-size* u32sz)
        (pflash-attach *pnor* +rom-base+ u32sz 0)
        fmt-ok))))

(defun pseries-power-on ()
  "Reset CPU and board devices to power-on state for the active revision."
  (pseries-bus-reset)
  (setq *ticks* 0 *insns* 0 *slices* 0 *hcalls* 0 *rtas-calls* 0 *xscom-ops* 0
        *stop-why* +stop-none+)
  (dotimes (i 32) (setf (aref (ppu-gpr *cpu*) i) 0))
  (setf (ppu-pc *cpu*) *entry*
        (ppu-npc *cpu*) *entry*
        (ppu-exc *cpu*) 0
        ;; 64-bit mode (SF=63), ME=12; HV=60 on PowerNV bare metal
        (ppu-msr *cpu*) (with-machine-model (pseries)
                          (if (model-has :powernv)
                              (logior (ash 1 63) (ash 1 60) (ash 1 12))
                              (logior (ash 1 63) (ash 1 12))))
        ;; Model PVR in SPR 287
        (aref (ppu-spr *cpu*) 287) (with-machine-model (pseries) (model-value :pvr)))
  nil)
