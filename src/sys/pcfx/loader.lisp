;;;; loader.lisp - NEC PC-FX BIOS ROM, ELF32 (EM_V810) and flat V810 binary loader.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.pcfx)

(defconstant +elf32-magic+ #x464C457F)  ; "\x7fELF" little-endian

(defun pcfx-clear-mem ()
  "Zero Main RAM and BIOS ROM backing before loading an image."
  (dotimes (i +ram-size+) (mem-write 8 (+ +ram-base+ i) 0))
  (dotimes (i +bios-size+) (mem-write 8 (+ +bios-base+ i) 0))
  nil)

(defun pcfx-store-load-byte (vaddr b)
  "Store image byte B at guest VADDR (Main RAM or BIOS ROM region)."
  (declare (type u32 vaddr) (type u8 b))
  (cond ((< vaddr +ram-size+) (mem-write 8 (+ +ram-base+ vaddr) b))
        ((>= vaddr #xFFF00000) (pcfx-load-rom-byte vaddr b)))
  nil)

(defun pcfx-load-elf32 (base size)
  "Load a little-endian 32-bit ELF image from staging BASE into Main RAM and/or BIOS ROM."
  (declare (type u32 base size))
  (when (< size 52) (return-from pcfx-load-elf32 fmt-e-format))
  (let ((entry (mem-read 32 (+ base 24) :le))
        (phoff (mem-read 32 (+ base 28) :le))
        (phent (mem-read 16 (+ base 42) :le))
        (phnum (mem-read 16 (+ base 44) :le)))
    (declare (type u32 entry phoff) (type u16 phent phnum))
    (pcfx-clear-mem)
    (dotimes (i phnum)
      (let* ((ph (+ base phoff (* i phent)))
             (ptype (mem-read 32 ph :le))
             (poff (mem-read 32 (+ ph 4) :le))
             (vaddr (mem-read 32 (+ ph 8) :le))
             (filesz (mem-read 32 (+ ph 16) :le))
             (memsz (mem-read 32 (+ ph 20) :le)))
        (declare (type u32 ph ptype poff vaddr filesz memsz))
        (when (and (= ptype 1) (<= (+ poff filesz) size))
          (dotimes (k filesz)
            (pcfx-store-load-byte (wrap 32 (+ vaddr k))
                                  (mem-read 8 (+ base poff k))))
          (loop for k from filesz below memsz do
            (pcfx-store-load-byte (wrap 32 (+ vaddr k)) 0)))))
    (setq *entry-pc* (logand entry #xFFFFFFFE))
    fmt-ok))

(defun pcfx-load-bytes (base size)
  "Load a PC-FX image from staging BASE: ELF32, 1 MiB BIOS ROM (FFF00000h), or flat V810 binary (00000000h)."
  (declare (type u32 base size))
  (when (= size 0) (return-from pcfx-load-bytes fmt-e-format))
  (cond ((and (>= size 52)
              (= (mem-read 32 base :le) +elf32-magic+)
              (= (mem-read 8 (+ base 4)) 1)
              (= (mem-read 8 (+ base 5)) 1))
         (pcfx-load-elf32 base size))
        ((= size +bios-size+)
         (pcfx-clear-mem)
         (dotimes (i +bios-size+)
           (mem-write 8 (+ +bios-base+ i) (mem-read 8 (+ base i))))
         (setq *entry-pc* #xFFFFFFF0)
         fmt-ok)
        (t
         (let ((n (min size +ram-size+)))
           (declare (type u32 n))
           (pcfx-clear-mem)
           (dotimes (i n)
             (mem-write 8 (+ +ram-base+ i) (mem-read 8 (+ base i))))
           (setq *entry-pc* #x00000000)
           fmt-ok))))

(defun pcfx-load-file (path-arg)
  (declare (type u32 path-arg))
  (arg-file-load (size path-arg +stage-base+ 2 +stage-max+) "pcfx" "the PC-FX BIOS, ELF32 or V810 binary"
    (pcfx-load-bytes +stage-base+ size)))
