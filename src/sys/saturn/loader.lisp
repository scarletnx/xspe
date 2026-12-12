;;;; loader.lisp - Saturn raw binary, IP.BIN and big-endian SH-2 ELF32 loader.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.saturn)

(defconstant +elf32-magic+ #x7F454C46)
(defconstant +em-sh+ 42)
(defconstant +default-load+ #x06004000)
(defconstant +default-sp+   #x060FF000)

(declaim (type u32 *sat-entry* *sat-load-addr* *sat-image-kind*))
(defparameter *sat-entry* +default-load+)
(defparameter *sat-load-addr* +default-load+)
(defparameter *sat-image-kind* 0)       ; 1: raw binary, 2: ELF32

(defun load-elf32 (base size)
  (declare (type u32 base size))
  (let ((entry (mem-read 32 (+ base 24)))
        (phoff (mem-read 32 (+ base 28)))
        (phent (mem-read 16 (+ base 42)))
        (phnum (mem-read 16 (+ base 44))))
    (declare (type u32 entry phoff) (type u16 phent phnum))
    (when (or (< phent 32) (> (+ phoff (* phnum phent)) size))
      (return-from load-elf32 fmt-e-format))
    (dotimes (i phnum)
      (let* ((ph (+ base phoff (* i phent)))
             (ptype (mem-read 32 ph))
             (poff (mem-read 32 (+ ph 4)))
             (vaddr (mem-read 32 (+ ph 8)))
             (filesz (mem-read 32 (+ ph 16)))
             (memsz (mem-read 32 (+ ph 20))))
        (declare (type u32 ph ptype poff vaddr filesz memsz))
        (when (and (= ptype 1) (> memsz 0))
          (when (or (> (+ poff filesz) size) (> filesz memsz))
            (return-from load-elf32 fmt-e-format))
          (dotimes (k filesz)
            (sat-write8 (wrap 32 (+ vaddr k)) (mem-read 8 (+ base poff k))))
          (when (> memsz filesz)
            (dotimes (k (- memsz filesz))
              (sat-write8 (wrap 32 (+ vaddr filesz k)) 0))))))
    (setq *sat-entry* entry *sat-image-kind* 2)
    fmt-ok))

(defun saturn-load-bytes (base size)
  "Load a big-endian SH-2 ELF32 or raw Saturn binary from staging address BASE."
  (declare (type u32 base size))
  (cond ((= size 0) fmt-e-format)
        ((and (>= size 52)
              (= (mem-read 32 base) +elf32-magic+)
              (= (mem-read 8 (+ base 4)) 1)
              (= (mem-read 8 (+ base 5)) 2)
              (= (mem-read 16 (+ base 18)) +em-sh+))
         (load-elf32 base size))
        (t
         ;; Raw SH-2 binary (or IP.BIN payload) loaded at *sat-load-addr* (default 06004000h)
         (let ((dst *sat-load-addr*))
           (declare (type u32 dst))
           (dotimes (i size)
             (sat-write8 (wrap 32 (+ dst i)) (mem-read 8 (+ base i))))
           (setq *sat-entry* dst *sat-image-kind* 1)
           fmt-ok))))

(defun saturn-load-file (path-arg)
  (declare (type u32 path-arg))
  (arg-file-load (size path-arg +stage-base+ 2 #x00100000) "saturn" "the program"
    (saturn-load-bytes +stage-base+ size)))

(defun saturn-boot ()
  "Start Master SH-2 at *sat-entry* with stack at 060FF000h and VBR at 06000000h."
  (isa.sh::sh2-start *msh2* *sat-entry* +default-sp+)
  (setf (sh-vbr *msh2*) #x06000000)
  (setq *active-sh2* 0 *ssh2-on* 0)
  nil)
