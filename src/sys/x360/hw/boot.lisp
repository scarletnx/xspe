;;;; boot.lisp - Xbox 360 LLE boot chain (1BL/CB/CD/CE + NAND + eFuses) and direct ELF64/flat loader.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Supports two LLE boot paths:
;;;;   1. Cold BootROM boot (--1bl FILE [--nand FILE] [--fuses FILE]):
;;;;      Places the 32 KiB 1BL ROM at PA 0x200_0000_0000, opens the NAND flash image in SFCX
;;;;      (0xEA00C000 / 0xC8000000), loads eFuses into the Security Engine (0x200_0002_0000),
;;;;      and resets Xenon thread 0 at PA 0x200_0000_0100 (HRMOR = 0x200_0000_0000, PC = 0x100,
;;;;      64-bit hypervisor real mode) ([FREE60]; *(unverified: from [XENON-EMU])*).
;;;;   2. Boot-direct payload (--elf FILE or positional IMAGE):
;;;;      Loads a big-endian PPC64 ELF64 (EM_PPC64, e.g. XeLL or ppc64-xenon Linux) or raw flat
;;;;      PPC64 image directly into GDDR3 RAM (PA 0x00000000..0x1FFFFFFF) with HRMOR = 0,
;;;;      PCI BARs pre-initialized, and thread 0 starting at the ELF entry point (or PA 0x100).
;;;;
;;;; Firmware dumps (1BL, NAND, eFuses) and disc/HDD images stay local on the user's machine.

(in-package :sys.x360.hw)

(defconstant +no-arg+        #xFFFFFFFF)
(defconstant +elf-max+       #x04000000) ; 64 MiB max direct payload
(defconstant +reset-vec+     #x100)

(declaim (type u32 *opt-1bl* *opt-nand* *opt-fuses* *opt-hdd* *opt-odd* *opt-elf*
                   *boot-mode* *boot-stage*)
         (type u64 *boot-entry* *boot-hrmor*))
(defparameter *opt-1bl*    +no-arg+)
(defparameter *opt-nand*   +no-arg+)
(defparameter *opt-fuses*  +no-arg+)
(defparameter *opt-hdd*    +no-arg+)
(defparameter *opt-odd*    +no-arg+)
(defparameter *opt-elf*    +no-arg+)
(defparameter *boot-mode*  0)           ; 1: 1BL BootROM, 2: direct ELF64, 3: direct raw binary
(defparameter *boot-stage* 0)
(defparameter *boot-entry* +reset-vec+)
(defparameter *boot-hrmor* 0)

(defun place-elf64 (elf size)
  "Copy all PT_LOAD segments of big-endian PPC64 ELF64 at staging ELF into GDDR3 RAM -> 0 or error."
  (declare (type u32 elf size))
  (unless (= (elf-check elf size em-ppc64) fmt-ok)
    (return-from place-elf64 fmt-e-format))
  (dotimes (i (guest-ref elf64-ehdr phnum elf))
    (let* ((ph (elf-phdr elf i))
           (off (guest-ref elf64-phdr offset ph))
           (pa  (logand (guest-ref elf64-phdr paddr ph) #x1FFFFFFF))
           (fsz (guest-ref elf64-phdr filesz ph))
           (msz (guest-ref elf64-phdr memsz ph)))
      (declare (type u64 off pa fsz msz))
      (when (and (= (guest-ref elf64-phdr type ph) pt-load) (/= msz 0))
        (when (or (> fsz msz) (> off size) (> fsz (- size off))
                  (> pa +ram-size+) (> msz (- +ram-size+ pa)))
          (say 0 "x360: boot: ELF segment " (udec i) " out of GDDR3 bounds (pa " (hex pa 8)
               " memsz " (hex msz 8) ")")
          (return-from place-elf64 fmt-e-format))
        (dotimes (k fsz) (phys-write (+ pa k) 1 (mem-read 8 (wrap 32 (+ elf off k)))))
        (loop for k from fsz below msz do (phys-write (+ pa k) 1 0)))))
  (setq *boot-entry* (guest-ref elf64-ehdr entry elf)
        *boot-hrmor* 0
        *boot-mode* 2)
  0)

(defun load-direct-payload (path-arg)
  (declare (type u32 path-arg))
  (arg-file-load (size path-arg (setq *boot-stage* (stage-alloc (wrap 32 size))) 4 +elf-max+ :name name :len len)
      "x360" "the LLE payload"
    (let ((elf *boot-stage*)
          (sz (wrap 32 size)))
      (declare (type u32 elf sz))
      (if (and (>= sz 64) (= (mem-read 32 elf) #x7F454C46))
          (let ((r (place-elf64 elf sz)))
            (declare (type s32 r))
            (unless (= r 0) (return-from load-direct-payload r))
            (say 1 "x360: boot: ELF64 " (text name len) " entry " (hex *boot-entry* 16))
            0)
          (progn
            (dotimes (k (min sz +ram-size+))
              (phys-write k 1 (mem-read 8 (wrap 32 (+ elf k)))))
            (setq *boot-entry* +reset-vec+
                  *boot-hrmor* 0
                  *boot-mode* 3)
            (say 1 "x360: boot: flat PPC64 image " (text name len) " (" (udec sz) " bytes) at PA 0, pc 0x100")
            0)))))

(defun load-1bl-rom ()
  (arg-file-load (size *opt-1bl* (setq *boot-stage* (stage-alloc (wrap 32 size))) 256 +rom-size+ :name name :len len)
      "x360" "the 1BL Boot ROM (--1bl)"
    (sec-load-1bl *boot-stage* (wrap 32 size))
    (setq *boot-entry* +reset-vec+
          *boot-hrmor* +rom-base+
          *boot-mode* 1)
    (say 1 "x360: boot: 1BL ROM " (text name len) " (" (udec size) " bytes) at PA 0x20000000000")
    0))

(defun load-fuses-file ()
  (arg-file-load (size *opt-fuses* (setq *boot-stage* (stage-alloc (wrap 32 size))) 16 4096 :name name :len len)
      "x360" "the eFuse dump (--fuses)"
    (sec-load-fuses *boot-stage* (wrap 32 size))
    (say 1 "x360: boot: loaded eFuses from " (text name len))
    0))

(defun boot-system (pos-image)
  "Reset all Xbox 360 hardware, attach optional media/NAND/eFuses and boot 1BL or direct payload."
  (declare (type u32 pos-image))
  (setq *hw-stop* 0 *exit-code* 0 *ticks* 0 *insns* 0 *boot-mode* 0)
  (mem-reset)
  (when (/= *opt-fuses* +no-arg+)
    (let ((r (load-fuses-file)))
      (declare (type s32 r))
      (unless (= r 0) (return-from boot-system r))))
  (when (/= *opt-nand* +no-arg+)
    (let ((r (sfcx-load-nand *opt-nand*)))
      (declare (type s32 r))
      (unless (= r 0) (return-from boot-system r))))
  (when (/= *opt-hdd* +no-arg+)
    (let ((r (sata-attach-hdd *opt-hdd*)))
      (declare (type s32 r))
      (unless (= r 0) (return-from boot-system r))))
  (when (/= *opt-odd* +no-arg+)
    (let ((r (sata-attach-odd *opt-odd*)))
      (declare (type s32 r))
      (unless (= r 0) (return-from boot-system r))))
  (let ((r (cond
             ((/= *opt-1bl* +no-arg+) (load-1bl-rom))
             ((/= *opt-elf* +no-arg+) (load-direct-payload *opt-elf*))
             ((/= pos-image +no-arg+) (load-direct-payload pos-image))
             (t
              (say 0 "x360: lle needs --1bl FILE (cold BootROM boot), --elf FILE or a positional PPC64 image")
              fmt-e-io))))
    (declare (type s32 r))
    (unless (= r 0) (return-from boot-system r)))
  ;; Thread 0 starts running at reset vector / entry; threads 1..5 wait in reset until woken via CTRL/IPI
  (cpu-reset *boot-hrmor* *boot-entry* 1)
  0)

(defun say-boot ()
  (say 1 "x360: boot: mode=" (udec *boot-mode*) " rev=" (udec (hw-rev-board-id))
       " hrmor=" (hex *boot-hrmor* 12) " entry=" (hex *boot-entry* 16))
  nil)
