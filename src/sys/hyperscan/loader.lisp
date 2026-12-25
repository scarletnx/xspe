;;;; loader.lisp - Mattel HyperScan ISO9660/HYPER.EXE, S+core ELF32, flat binary, and NOR Flash loaders.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Supports both modes cleanly at build time (`build-case`):
;;;;   - `hle` (default): mounts an ISO9660 CD-ROM image (via `src/lib/iso.lisp`), locates
;;;;     and loads `HYPER.EXE` (ELF32 EM_SCORE=135 or flat S+core7 binary), or loads a
;;;;     standalone ELF32 / raw binary directly into SDRAM.
;;;;   - `lle`: loads the 8 MiB NOR Flash BIOS (`--bios FILE`) into 9F000000h/BF000000h,
;;;;     attaches the CD-ROM ISO to the SPG290 ATAPI controller, and starts at BF000000h.

(in-package :sys.hyperscan)

(defconstant +em-score+ 135)                 ; ELF e_machine for Sunplus S+core (EM_SCORE [BINUTILS])

(declaim (type u32 *entry-pc* *image-size*)
         (type u8 *image-fmt* *bios-loaded* *iso-loaded*))

(defparameter *entry-pc*    +hle-code-base+)
(defparameter *image-fmt*   0)               ; 0=none, 1=ISO/HYPER.EXE, 2=ELF32, 3=raw, 4=Flash ROM
(defparameter *image-size*  0)
(defparameter *bios-loaded* 0)
(defparameter *iso-loaded*  0)

(defun hs-stg-u8 (base off)
  (declare (type u32 base off))
  (mem-read 8 (wrap 32 (+ base off))))

(defun hs-stg-u16 (base off)
  (declare (type u32 base off))
  (logior (hs-stg-u8 base off)
          (ash (hs-stg-u8 base (+ off 1)) 8)))

(defun hs-stg-u32 (base off)
  (declare (type u32 base off))
  (logior (hs-stg-u8 base off)
          (ash (hs-stg-u8 base (+ off 1)) 8)
          (ash (hs-stg-u8 base (+ off 2)) 16)
          (ash (hs-stg-u8 base (+ off 3)) 24)))

(defun hs-elf32-p (base len)
  (declare (type u32 base len))
  (if (and (>= len 52)
           (= (hs-stg-u8 base 0) #x7F)
           (= (hs-stg-u8 base 1) #x45)
           (= (hs-stg-u8 base 2) #x4C)
           (= (hs-stg-u8 base 3) #x46))
      1 0))

(defun hs-load-elf32 (base len)
  "Load a 32-bit little-endian EM_SCORE (135) ELF32 executable from staging buffer BASE."
  (declare (type u32 base len))
  (when (< len 52) (return-from hs-load-elf32 fmt-e-format))
  (when (or (/= (hs-stg-u8 base 4) 1)        ; ELFCLASS32
            (/= (hs-stg-u8 base 5) 1)        ; ELFDATA2LSB
            (/= (hs-stg-u16 base 18) +em-score+))
    (say 0 "hyperscan: ELF32 is not little-endian S+core (e_machine=" (udec (hs-stg-u16 base 18)) ")")
    (return-from hs-load-elf32 fmt-e-unsupported))
  (let ((entry (hs-stg-u32 base 24))
        (phoff (hs-stg-u32 base 28))
        (phentsize (hs-stg-u16 base 42))
        (phnum (hs-stg-u16 base 44))
        (loaded 0))
    (declare (type u32 entry phoff phentsize phnum loaded))
    (dotimes (i phnum)
      (let ((po (wrap 32 (+ phoff (* i phentsize)))))
        (declare (type u32 po))
        (when (<= (+ po 32) len)
          (let ((ptype  (hs-stg-u32 base po))
                (foff   (hs-stg-u32 base (+ po 4)))
                (vaddr  (hs-stg-u32 base (+ po 8)))
                (filesz (hs-stg-u32 base (+ po 16)))
                (memsz  (hs-stg-u32 base (+ po 20))))
            (declare (type u32 ptype foff vaddr filesz memsz))
            (when (and (= ptype 1) (> memsz 0))
              (let ((cp (min filesz (if (<= foff len) (- len foff) 0))))
                (declare (type u32 cp))
                (dotimes (k cp)
                  (hs-bus-write8 (wrap 32 (+ vaddr k)) (hs-stg-u8 base (+ foff k))))
                (loop for k from cp below memsz do
                  (hs-bus-write8 (wrap 32 (+ vaddr k)) 0))
                (setq loaded (wrap 32 (+ loaded memsz)))))))))
    (setq *entry-pc* entry
          *image-fmt* 2
          *image-size* loaded)
    (say 1 "hyperscan: loaded S+core ELF32 entry=" (hex entry 8) " bytes=" (udec loaded)))
  fmt-ok)

(defun hs-load-raw (base len load-addr)
  "Load LEN bytes of raw S+core7 code from staging buffer BASE into SDRAM at LOAD-ADDR."
  (declare (type u32 base len load-addr))
  (let ((n (min len +ram-size+)))
    (declare (type u32 n))
    (dotimes (i n)
      (hs-bus-write8 (wrap 32 (+ load-addr i)) (hs-stg-u8 base i)))
    (setq *entry-pc* load-addr
          *image-fmt* 3
          *image-size* n)
    (say 1 "hyperscan: loaded raw S+core7 binary at " (hex load-addr 8) " bytes=" (udec n)))
  fmt-ok)

(defun hs-load-flash-staged (base len)
  "Copy up to 8 MiB of NOR Flash BIOS from staging buffer BASE into +FLASH-BACKING+."
  (declare (type u32 base len))
  (let ((n (min len +flash-size+)))
    (declare (type u32 n))
    (dotimes (i n)
      (mem-write 8 (wrap 32 (+ +flash-backing+ i)) (hs-stg-u8 base i)))
    (setq *bios-loaded* 1)
    (say 1 "hyperscan: loaded NOR Flash BIOS (" (udec n) " bytes -> 9F000000h/BF000000h)"))
  fmt-ok)

(defun hs-load-bios-file (path-arg)
  "Load a HyperScan NOR Flash BIOS image (up to 8 MiB) from CLI argument PATH-ARG."
  (declare (type u32 path-arg))
  (arg-file-load (size path-arg +stage-file-buf+ 16 +flash-size+) "hyperscan" "the flash BIOS"
    (hs-load-flash-staged +stage-file-buf+ (wrap 32 size))))

(defun hs-load-staged (base len)
  "Detect and load a staged HyperScan executable (ELF32 EM_SCORE or raw flat binary)."
  (declare (type u32 base len))
  (when (= len 0) (return-from hs-load-staged fmt-e-format))
  (if (= (hs-elf32-p base len) 1)
      (hs-load-elf32 base len)
      (hs-load-raw base len +hle-code-base+)))

(defun hs-try-iso-handle (h fsize)
  "Attempt to mount host file handle H (size FSIZE) as an ISO 9660 HyperScan CD-ROM.
   Returns 0 on valid ISO9660 volume (leaving H open for ATAPI), or non-zero if not ISO."
  (declare (type s32 h) (type s64 fsize))
  (when (< fsize (* 17 iso-sector))
    (return-from hs-try-iso-handle fmt-e-format))
  ;; Try standard 2048-byte ISO first, then 2352-byte raw Mode 1/Mode 2 BIN
  (setq *iso-raw-size* iso-sector *iso-raw-skip* 0)
  (iso-attach h)
  (when (/= (iso-read-volume) 0)
    (setq *iso-raw-size* 2352 *iso-raw-skip* 16)
    (iso-attach h)
    (when (/= (iso-read-volume) 0)
      (setq *iso-raw-size* 2352 *iso-raw-skip* 24)
      (iso-attach h)
      (when (/= (iso-read-volume) 0)
        (setq *iso-handle* -1 *iso-raw-size* iso-sector *iso-raw-skip* 0)
        (return-from hs-try-iso-handle fmt-e-format))))
  ;; Valid ISO 9660 disc mounted: attach to SPG290 CD/ATAPI controller
  (setq *iso-loaded* 1)
  (scd-attach-iso (spg-cdide-dev *soc*) *iso-sectors* +stage-cd-buf+)
  (say 1 "hyperscan: mounted ISO9660 disc (" (udec *iso-sectors*) " sectors)")
  ;; In HLE mode (when no flash BIOS was explicitly requested), locate and load HYPER.EXE
  (build-case
    (:lle
     (setq *entry-pc* +reset-vec+ *image-fmt* 1 *image-size* 0)
     fmt-ok)
    (t
     (if (= *bios-loaded* 1)
         (progn
           (setq *entry-pc* +reset-vec+ *image-fmt* 1 *image-size* 0)
           fmt-ok)
         (if (or (= (iso-lookup-literal "HYPER.EXE") 0)
                 (= (iso-lookup-literal "hyper.exe") 0))
             (let ((sz (min *iso-file-size* #x00F00000)))
               (declare (type u32 sz))
               (if (= (iso-read *iso-file-lba* sz +stage-file-buf+) 0)
                   (let ((r (hs-load-staged +stage-file-buf+ sz)))
                     (declare (type s32 r))
                     (when (= r fmt-ok) (setq *image-fmt* 1))
                     r)
                   (progn
                     (say 0 "hyperscan: failed to read HYPER.EXE from disc")
                     fmt-e-io)))
             (progn
               (say 0 "hyperscan: ISO9660 disc has no HYPER.EXE (use --bios in LLE mode)")
               fmt-e-notfound))))))

(defun hs-load-image-file (path-arg)
  "Load IMAGE from command-line path argument: ISO9660 CD-ROM, HYPER.EXE ELF32/raw, or Flash ROM."
  (declare (type u32 path-arg))
  (let* ((name (stage-alloc 4096))
         (nlen (host-arg path-arg name 4000))
         (h (if (< nlen 0) -1 (host-file-open name nlen))))
    (declare (type u32 name) (type s32 nlen h))
    (cond
      ((< nlen 0)
       (say 0 "hyperscan: no image was named (argument " (udec path-arg) ")")
       fmt-e-io)
      ((< h 0)
       (say 0 "hyperscan: cannot open image " (text name nlen))
       fmt-e-io)
      (t
       (let ((fsize (host-file-size h)))
         (declare (type s64 fsize))
         (when (<= fsize 0)
           (host-file-close h)
           (say 0 "hyperscan: image is empty or unreadable")
           (return-from hs-load-image-file fmt-e-io))
         ;; 1. Check if IMAGE is an ISO 9660 CD-ROM disc
         (when (= (hs-try-iso-handle h fsize) fmt-ok)
           (return-from hs-load-image-file fmt-ok))
         ;; 2. Otherwise read into staging buffer (ELF32, raw HYPER.EXE, or 8 MiB Flash ROM)
         (let ((rd (min (wrap 32 fsize) #x01000000)))
           (declare (type u32 rd))
           (when (< (host-file-read h 0 +stage-file-buf+ rd) rd)
             (host-file-close h)
             (say 0 "hyperscan: short read on image")
             (return-from hs-load-image-file fmt-e-io))
           (host-file-close h)
           ;; Exact 8 MiB non-ELF image in LLE mode -> treat as NOR Flash BIOS
           (if (and (= rd +flash-size+) (= (hs-elf32-p +stage-file-buf+ rd) 0))
               (progn
                 (hs-load-flash-staged +stage-file-buf+ rd)
                 (setq *entry-pc* +reset-vec+ *image-fmt* 4 *image-size* rd)
                 fmt-ok)
               (hs-load-staged +stage-file-buf+ rd))))))))
