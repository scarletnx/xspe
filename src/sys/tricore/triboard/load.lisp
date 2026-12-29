;;;; load.lisp - Infineon TriCore ELF32 (EM_TRICORE) and raw binary loader.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.tribrd)

(defconstant +em-tricore+ 44)
(defconstant +stage+ #x01000000)
(defconstant +stage-max+ #x00800000)
(defconstant +path-buf+ #x01F00000)
(defconstant +path-max+ #x00010000)

(defun tri-write-byte (pa b)
  "Write byte B to physical PA; the loader also programs the flash and the boot ROM of an AURIX."
  (declare (type u32 pa) (type u8 b))
  (let ((a (if (= (ash pa -28) #xA) (- pa #x20000000) pa)))
    (declare (type u32 a))
    (cond
      ((not (with-machine-model (tribrd) (model-has :aurix))) (tribrd-map-write8 pa b))
      ((and (>= a #x80000000) (< a #x80400000)) (mem-write 8 (+ +pflash-backing+ (- a #x80000000)) b))
      ((and (>= a #x8FFF8000) (< a #x90000000)) (mem-write 8 (+ +brom-backing+ (- a #x8FFF8000)) b))
      (t (tribrd-map-write8 pa b))))
  nil)

(defun tri-load-elf32 (size)
  "Load little-endian ELF32 EM_TRICORE image staged at +stage+."
  (declare (type u32 size))
  (cond
    ((or (< size 52) (/= (mem-read 8 (+ +stage+ 4)) 1) (/= (mem-read 8 (+ +stage+ 5)) 1)
         (/= (le16 (+ +stage+ 18)) +em-tricore+))
     (say 0 "tribrd: unsupported ELF (expected little-endian ELF32 EM_TRICORE)")
     fmt-e-unsupported)
    (t
     (let ((entry (le32 (+ +stage+ 24)))
           (phoff (le32 (+ +stage+ 28)))
           (phent (le16 (+ +stage+ 42)))
           (phnum (le16 (+ +stage+ 44)))
           (r fmt-ok))
       (declare (type u32 entry phoff phent phnum) (type s32 r))
       (dotimes (i phnum)
         (let ((ph (+ +stage+ phoff (* i phent))))
           (when (and (= r fmt-ok) (= (le32 ph) 1) (/= (le32 (+ ph 20)) 0))
             (let ((off (le32 (+ ph 4)))
                   (pa (le32 (+ ph 12)))
                   (filesz (le32 (+ ph 16)))
                   (memsz (le32 (+ ph 20))))
               (declare (type u32 off pa filesz memsz))
               (if (or (> (+ off filesz) size) (> filesz memsz))
                   (progn (say 0 "tribrd: ELF segment out of bounds") (setq r fmt-e-format))
                   (progn
                     (dotimes (k filesz)
                       (tri-write-byte (wrap 32 (+ pa k)) (mem-read 8 (+ +stage+ off k))))
                     (dotimes (k (- memsz filesz))
                       (tri-write-byte (wrap 32 (+ pa filesz k)) 0))))))))
       (when (= r fmt-ok)
         (setq *tc-entry* entry))
       r))))

(defun tri-load-image (arg-idx)
  (declare (type u32 arg-idx))
  (let* ((n (host-arg arg-idx +path-buf+ +path-max+))
         (h (if (or (<= n 0) (>= n +path-max+)) -1 (host-file-open +path-buf+ (wrap 32 n)))))
    (declare (type s32 h))
    (if (< h 0)
        (progn (say 0 "tribrd: cannot open image") fmt-e-io)
        (let ((size (host-file-size h)))
          (if (or (< size 0) (> size +stage-max+)
                  (/= (host-file-read h 0 +stage+ (wrap 32 size)) size))
              (progn (host-file-close h) (say 0 "tribrd: cannot read image") fmt-e-io)
              (progn
                (host-file-close h)
                (let ((sz (wrap 32 size)))
                  (declare (type u32 sz))
                  (if (and (>= sz 4) (= (le32 +stage+) #x464C457F))
                      (tri-load-elf32 sz)
                      (progn
                        (dotimes (k (min sz (with-machine-model (tribrd) (model-value :code-size))))
                          (tri-write-byte (wrap 32 (+ #x80000000 k)) (mem-read 8 (+ +stage+ k))))
                        (setq *tc-entry* #x80000000)
                        fmt-ok)))))))))
