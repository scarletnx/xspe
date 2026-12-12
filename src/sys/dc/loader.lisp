;;;; loader.lisp - Dreamcast ELF32 (SH-4) and raw 1ST_READ.BIN executable loader, plus optional BIOS/Flash loaders.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Supports:
;;;; - Little-endian ELF32 (e_machine = 42, EM_SH): loads every PT_LOAD segment
;;;;   into 16 MiB Main RAM at (p_paddr & #x00FFFFFF) and sets *ENTRY* = e_entry.
;;;; - Raw 1ST_READ.BIN binary: loaded at physical 0C010000h (virtual 8C010000h)
;;;;   with *ENTRY* = #x8C010000.

(in-package :sys.dc)

(defun elf-parse-sh (buf size)
  "parse little-endian ELF32 (EM_SH=42) staged at BUF (SIZE bytes) into Main RAM -> 0 or fmt-e-format"
  (declare (type u32 buf size))
  (if (< size 52)
      (progn (say 0 "dc: ELF image is smaller than 52-byte header") fmt-e-format)
      (let ((e-class (mem-read 8 (+ buf 4)))
            (e-data (mem-read 8 (+ buf 5)))
            (e-mach (mem-read 16 (+ buf 18) :le))
            (e-entry (mem-read 32 (+ buf 24) :le))
            (e-phoff (mem-read 32 (+ buf 28) :le))
            (e-phentsize (mem-read 16 (+ buf 42) :le))
            (e-phnum (mem-read 16 (+ buf 44) :le))
            (bad 0))
        (declare (type u8 e-class e-data bad) (type u16 e-mach e-phentsize e-phnum)
                 (type u32 e-entry e-phoff))
        (if (or (/= e-class 1) (/= e-data 1) (/= e-mach 42))
            (progn (say 0 "dc: ELF is not little-endian 32-bit SH (class " (udec e-class)
                        ", data " (udec e-data) ", machine " (udec e-mach) ")")
                   fmt-e-format)
            (progn
              (dotimes (i e-phnum)
                (let ((ph (+ e-phoff (* i e-phentsize))))
                  (declare (type u32 ph))
                  (if (> (+ ph 32) size)
                      (setq bad 1)
                      (let ((p-type (mem-read 32 (+ buf ph) :le))
                            (p-off (mem-read 32 (+ buf ph 4) :le))
                            (p-vaddr (mem-read 32 (+ buf ph 8) :le))
                            (p-paddr (mem-read 32 (+ buf ph 12) :le))
                            (p-filesz (mem-read 32 (+ buf ph 16) :le))
                            (p-memsz (mem-read 32 (+ buf ph 20) :le)))
                        (declare (type u32 p-type p-off p-vaddr p-paddr p-filesz p-memsz))
                        (when (= p-type 1) ; PT_LOAD
                          (let* ((pa (logand (if (/= p-paddr 0) p-paddr p-vaddr) #x1FFFFFFF))
                                 (ram-off (if (and (>= pa #x0C000000) (< pa #x10000000))
                                              (logand pa #x00FFFFFF)
                                              #xFFFFFFFF)))
                            (declare (type u32 pa ram-off))
                            (if (or (= ram-off #xFFFFFFFF)
                                    (> (+ p-off p-filesz) size)
                                    (> (+ ram-off p-memsz) +ram-size+))
                                (progn
                                  (say 0 "dc: ELF PT_LOAD segment " (udec i) " (" (hex pa 8)
                                       ", " (udec p-memsz) " bytes) falls outside 16 MiB Main RAM")
                                  (setq bad 1))
                                (progn
                                  (dotimes (k p-filesz)
                                    (mem-write 8 (+ +ram+ ram-off k) (mem-read 8 (+ buf p-off k))))
                                  (loop for k of-type u32 from p-filesz below p-memsz do
                                    (mem-write 8 (+ +ram+ ram-off k) 0))))))))))
              (if (= bad 1)
                  fmt-e-format
                  (progn
                    (setq *entry* e-entry)
                    (say 1 "dc: ELF32 (SH-4) loaded, " (udec e-phnum) " phdrs, entry " (hex *entry* 8))
                    0)))))))

(defun image-parse-bytes (buf size)
  "load an ELF32 or raw 1ST_READ.BIN image staged at BUF (SIZE bytes) into Main RAM -> 0 or fmt-e-format"
  (declare (type u32 buf size))
  (if (and (>= size 52)
           (= (mem-read 8 buf) #x7F)
           (= (mem-read 8 (+ buf 1)) #x45)  ; 'E'
           (= (mem-read 8 (+ buf 2)) #x4C)  ; 'L'
           (= (mem-read 8 (+ buf 3)) #x46)) ; 'F'
      (elf-parse-sh buf size)
      (if (> (+ #x10000 size) +ram-size+)
          (progn (say 0 "dc: 1ST_READ.BIN (" (udec size) " bytes) exceeds 16 MiB Main RAM at 0C010000h")
                 fmt-e-format)
          (progn
            (dotimes (i size)
              (mem-write 8 (+ +ram+ #x10000 i) (mem-read 8 (+ buf i))))
            (setq *entry* #x8C010000)
            (say 1 "dc: 1ST_READ.BIN loaded (" (udec size) " bytes), entry 8C010000")
            0))))

(defun image-load (path-arg)
  "load a Dreamcast ELF or 1ST_READ.BIN from CLI arg PATH-ARG -> 0 or error"
  (declare (type u32 path-arg))
  (let ((buf 0))
    (declare (type u32 buf))
    (arg-file-load (size path-arg (setq buf (stage-alloc size)) 2 +ram-size+) "dc" "the image"
      (image-parse-bytes buf size))))

(defun bios-load (path-arg)
  (declare (type u32 path-arg))
  (arg-file-load (size path-arg +bios+ 4 +bios-max+) "dc" "the Boot ROM"
    (setq *bios-size* size)
    (say 1 "dc: Boot ROM loaded (" (udec size) " bytes)")
    0))

(defun flash-load (path-arg)
  (declare (type u32 path-arg))
  (arg-file-load (size path-arg +flash+ 4 +flash-max+) "dc" "the Flash ROM"
    (setq *flash-size* size)
    (say 1 "dc: Flash ROM loaded (" (udec size) " bytes)")
    0))
