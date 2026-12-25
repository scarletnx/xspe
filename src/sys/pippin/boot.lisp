;;;; boot.lisp - Apple Bandai Pippin 4 MiB ROM, CD-ROM & PowerPC ELF32/binary loader.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.pippin)

(defconstant +em-ppc+ 20)

(declaim (type u8 *rom-loaded*))
(defparameter *rom-loaded* 0)

(defun be16 (a) (declare (type u32 a)) (mem-read 16 a :be))
(defun be32 (a) (declare (type u32 a)) (mem-read 32 a :be))

(defun load-elf32 (stage size)
  (declare (type u32 stage size))
  (cond
    ((< size 52) fmt-e-format)
    ((or (/= (mem-read 8 (+ stage 4)) 1)
         (/= (mem-read 8 (+ stage 5)) 2)
         (/= (be16 (+ stage 18)) +em-ppc+))
     (say 0 "pippin: ELF is not 32-bit big-endian PowerPC (EM_PPC)")
     fmt-e-unsupported)
    (t
     (let ((entry (be32 (+ stage 24)))
           (phoff (be32 (+ stage 28)))
           (phent (be16 (+ stage 42)))
           (phnum (be16 (+ stage 44)))
           (r fmt-ok))
       (declare (type u32 entry phoff phent phnum) (type s32 r))
       (dotimes (i phnum)
         (let ((ph (+ stage phoff (* i phent))))
           (declare (type u32 ph))
           (when (and (= r fmt-ok) (= (be32 ph) 1))
             (let ((off (be32 (+ ph 4)))
                   (pa (be32 (+ ph 12)))
                   (filesz (be32 (+ ph 16)))
                   (memsz (be32 (+ ph 20))))
               (declare (type u32 off pa filesz memsz))
               (if (or (> (+ off filesz) size) (> filesz memsz) (> (+ pa memsz) +ram-size+))
                   (setq r fmt-e-format)
                   (progn
                     (guest-move pa (+ stage off) filesz)
                     (guest-zero (+ pa filesz) (- memsz filesz))))))))
       (when (= r fmt-ok)
         (setq *pip-entry* entry)
         (say 1 "pippin: loaded ELF32, entry " (hex entry 8)))
       r))))

(defun pippin-load-rom (arg)
  "Load 4 MiB Mac/Pippin Boot ROM image into +rom-backing+ (mapped at FFC00000h)."
  (declare (type u32 arg))
  (let* ((p (stage-alloc 4096))
         (n (host-arg arg p 4096))
         (h (if (<= n 0) -1 (host-file-open p (wrap 32 n)))))
    (declare (type u32 p) (type s64 n) (type s32 h))
    (when (< h 0)
      (say 0 "pippin: cannot open Boot ROM")
      (return-from pippin-load-rom fmt-e-io))
    (let ((sz (host-file-size h)))
      (declare (type s64 sz))
      (when (or (<= sz 0) (> sz +rom-size+))
        (host-file-close h)
        (say 0 "pippin: Boot ROM size out of range (max 4 MiB)")
        (return-from pippin-load-rom fmt-e-space))
      (let* ((u32sz (wrap 32 sz))
             ;; Align smaller ROMs to the top of the 4 MiB window so FFF00100h hits reset vector
             (dest (+ +rom-backing+ (- +rom-size+ u32sz)))
             (got (host-file-read h 0 dest u32sz)))
        (declare (type u32 u32sz dest) (type s64 got))
        (host-file-close h)
        (when (/= got sz)
          (return-from pippin-load-rom fmt-e-io))
        (setq *rom-loaded* 1 *pip-entry* #xFFF00100)
        (say 1 "pippin: loaded Boot ROM (" (udec u32sz) " bytes)")
        fmt-ok))))

(defun pippin-load-cdrom (arg)
  "Attach a Pippin ISO 9660 or HFS CD-ROM image to the 4x CD-ROM SCSI target."
  (declare (type u32 arg))
  (io-attach-cdrom arg))

(defun pippin-load-image (arg)
  "Load a PowerPC ELF32 program or raw binary into Pippin RAM."
  (declare (type u32 arg))
  (let* ((p (stage-alloc 4096))
         (n (host-arg arg p 4096))
         (h (if (<= n 0) -1 (host-file-open p (wrap 32 n)))))
    (declare (type u32 p) (type s64 n) (type s32 h))
    (when (< h 0)
      (say 0 "pippin: cannot open image")
      (return-from pippin-load-image fmt-e-io))
    (let ((sz (host-file-size h)))
      (declare (type s64 sz))
      (when (or (<= sz 0) (> sz +sys-ram-size+))
        (host-file-close h)
        (return-from pippin-load-image fmt-e-space))
      (let* ((u32sz (wrap 32 sz))
             (st (stage-alloc u32sz))
             (got (host-file-read h 0 st u32sz)))
        (declare (type u32 u32sz st) (type s64 got))
        (host-file-close h)
        (when (/= got sz) (return-from pippin-load-image fmt-e-io))
        (if (and (>= u32sz 52) (= (be32 st) #x7F454C46))
            (load-elf32 st u32sz)
            (progn
              (guest-move #x00010000 st u32sz)
              (setq *pip-entry* #x00010000)
              fmt-ok))))))

(defun pippin-reset ()
  (setq *now* 0 *insns* 0 *frames* 0 *scanline* 0 *pip-stop* 0 *frame-done* 0
        *rom-loaded* 0 *pip-entry* #xFFF00100)
  (sched-reset)
  (pippin-bus-reset)
  (guest-zero 0 +ram-size+)
  (sched-in ev-scanline +line-cycles+)
  nil)

(defun pippin-power-on ()
  "Initialize PowerPC 603 state (PVR 00030201h, MSR[IP]=1, PC=*pip-entry*)."
  (dotimes (i 32) (setf (aref (ppu-gpr *cpu*) i) 0))
  (setf (ppu-pc *cpu*) *pip-entry*
        (ppu-npc *cpu*) *pip-entry*
        (ppu-exc *cpu*) 0
        (ppu-msr *cpu*) #x00000040                     ; MSR[IP]=1 (vectors at FFF00000h)
        (aref (ppu-spr *cpu*) 287) (with-machine-model (pippin) (model-value :pvr)))
  nil)
