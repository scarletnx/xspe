;;;; loader.lisp - Zeebo BREW .MOD, ARM ELF32 and flat binary loaders.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.zeebo)

(declaim (type u32 *entry-pc* *image-size*)
         (type u8 *image-fmt*))              ; 0=none, 1=BREW .MOD, 2=ELF32, 3=raw

(defparameter *entry-pc* +code-base+)
(defparameter *image-fmt* 0)
(defparameter *image-size* 0)

(defun stg-u8 (base off)
  (declare (type u32 base off))
  (mem-read 8 (+ base off)))

(defun stg-u16 (base off)
  (declare (type u32 base off))
  (logior (stg-u8 base off) (ash (stg-u8 base (+ off 1)) 8)))

(defun stg-u32 (base off)
  (declare (type u32 base off))
  (logior (stg-u8 base off)
          (ash (stg-u8 base (+ off 1)) 8)
          (ash (stg-u8 base (+ off 2)) 16)
          (ash (stg-u8 base (+ off 3)) 24)))

(defun load-brew-mod (base len)
  "Load a BREW .MOD container ('BREW' magic at offset 0):
   +00 magic 'BREW', +04 classId, +08 codeOff, +0C codeSize, +10 entryOff."
  (declare (type u32 base len))
  (when (< len 32) (return-from load-brew-mod 1))
  (let ((clsid (stg-u32 base 4))
        (code-off (stg-u32 base 8))
        (code-sz (stg-u32 base 12))
        (entry-off (stg-u32 base 16)))
    (declare (type u32 clsid code-off code-sz entry-off))
    (when (or (> code-off len) (= code-sz 0)) (return-from load-brew-mod 1))
    (let ((n (min code-sz (- len code-off))))
      (declare (type u32 n))
      (dotimes (i n)
        (zb-write8 (wrap 32 (+ +code-base+ i)) (stg-u8 base (+ code-off i))))
      (setq *brew-class-id* clsid
            *entry-pc* (wrap 32 (+ +code-base+ entry-off))
            *image-fmt* 1
            *image-size* n)))
  0)

(defun load-elf32 (base len)
  "Load a 32-bit little-endian EM_ARM (40) ELF32 image."
  (declare (type u32 base len))
  (when (< len 52) (return-from load-elf32 1))
  (when (or (/= (stg-u8 base 4) 1) (/= (stg-u8 base 5) 1) (/= (stg-u16 base 18) 40))
    (return-from load-elf32 1))
  (let ((entry (stg-u32 base 24))
        (phoff (stg-u32 base 28))
        (phentsize (stg-u16 base 42))
        (phnum (stg-u16 base 44))
        (loaded 0))
    (declare (type u32 entry phoff phentsize phnum loaded))
    (dotimes (i phnum)
      (let ((po (+ phoff (* i phentsize))))
        (declare (type u32 po))
        (when (<= (+ po 32) len)
          (let ((ptype (stg-u32 base po))
                (foff (stg-u32 base (+ po 4)))
                (vaddr (stg-u32 base (+ po 8)))
                (filesz (stg-u32 base (+ po 16)))
                (memsz (stg-u32 base (+ po 20))))
            (declare (type u32 ptype foff vaddr filesz memsz))
            (when (= ptype 1)
              (let ((cp (min filesz (if (<= foff len) (- len foff) 0))))
                (declare (type u32 cp))
                (dotimes (k cp)
                  (zb-write8 (wrap 32 (+ vaddr k)) (stg-u8 base (+ foff k))))
                (loop for k from cp below memsz do
                  (zb-write8 (wrap 32 (+ vaddr k)) 0))
                (setq loaded (+ loaded memsz))))))))
    (setq *brew-class-id* #x0100BEEF
          *entry-pc* entry
          *image-fmt* 2
          *image-size* loaded))
  0)

(defun zeebo-load-staged (base len)
  "Detect format in staging buffer BASE ('BREW' .MOD, ARM ELF32 or raw flat ARMv6)."
  (declare (type u32 base len))
  (when (= len 0) (return-from zeebo-load-staged 1))
  (cond
    ;; ARM ELF32
    ((and (>= len 52)
          (= (stg-u8 base 0) #x7F) (= (stg-u8 base 1) #x45)
          (= (stg-u8 base 2) #x4C) (= (stg-u8 base 3) #x46))
     (load-elf32 base len))
    ;; BREW .MOD container
    ((and (>= len 32)
          (= (stg-u8 base 0) #x42) (= (stg-u8 base 1) #x52)
          (= (stg-u8 base 2) #x45) (= (stg-u8 base 3) #x57))
     (load-brew-mod base len))
    ;; Raw flat ARMv6 binary at +code-base+
    (t
     (let ((n (min len (- +heap-init+ +code-base+))))
       (declare (type u32 n))
       (dotimes (i n)
         (zb-write8 (wrap 32 (+ +code-base+ i)) (stg-u8 base i)))
       (setq *brew-class-id* #x0100BEEF
             *entry-pc* +code-base+
             *image-fmt* 3
             *image-size* n))
     0)))

(defun zeebo-load-file (path-arg)
  (declare (type u32 path-arg))
  (arg-file-load (size path-arg +stage-base+ 4 #x01000000) "zeebo" "the module"
    (zeebo-load-staged +stage-base+ size)))
