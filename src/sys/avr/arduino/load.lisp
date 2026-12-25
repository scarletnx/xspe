;;;; load.lisp - Arduino AVR firmware loader (ELF32 EM_AVR, Intel HEX, raw flash binary).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.avr.arduino)

(defconstant +em-avr+ 83)
(defconstant +stage+ #x01000000)
(defconstant +stage-max+ #x00400000)
(defconstant +path-buf+ #x00F00000)
(defconstant +path-max+ #x00010000)

(defun hex-nibble (c)
  (declare (type u8 c))
  (cond ((and (>= c 48) (<= c 57)) (- c 48))
        ((and (>= c 65) (<= c 70)) (- c 55))
        ((and (>= c 97) (<= c 102)) (- c 87))
        (t #xFF)))

(defun hex-byte-at (addr)
  (declare (type u32 addr))
  (let ((hi (hex-nibble (mem-read 8 addr)))
        (lo (hex-nibble (mem-read 8 (+ addr 1)))))
    (declare (type u8 hi lo))
    (if (or (= hi #xFF) (= lo #xFF)) 0 (logior (ash hi 4) lo))))

(defun load-ihex (size)
  "Load Intel HEX image of SIZE bytes staged at +stage+ into AVR flash."
  (declare (type u32 size))
  (let ((pos 0) (ext-addr 0) (flash-sz (with-machine-model (arduino) (model-value :flash-bytes))))
    (declare (type u32 pos ext-addr flash-sz))
    (loop while (< pos size) do
      (let ((c (mem-read 8 (+ +stage+ pos))))
        (declare (type u8 c))
        (if (= c 58) ; ':'
            (let* ((reclen (if (<= (+ pos 11) size) (hex-byte-at (+ +stage+ pos 1)) 0))
                   (addr-hi (if (<= (+ pos 11) size) (hex-byte-at (+ +stage+ pos 3)) 0))
                   (addr-lo (if (<= (+ pos 11) size) (hex-byte-at (+ +stage+ pos 5)) 0))
                   (rectype (if (<= (+ pos 11) size) (hex-byte-at (+ +stage+ pos 7)) 1))
                   (off (logior (ash addr-hi 8) addr-lo)))
              (declare (type u8 reclen addr-hi addr-lo rectype) (type u32 off))
              (cond
                ((= rectype 0) ; data
                 (dotimes (i reclen)
                   (let ((fa (+ ext-addr off i)))
                     (when (< fa flash-sz)
                       (mem-write 8 fa (hex-byte-at (+ +stage+ pos 9 (* i 2))))))))
                ((= rectype 1) (setq pos size)) ; EOF
                ((= rectype 2) ; extended segment address
                 (setq ext-addr (ash (logior (ash (hex-byte-at (+ +stage+ pos 9)) 8)
                                             (hex-byte-at (+ +stage+ pos 11))) 4)))
                ((= rectype 4) ; extended linear address
                 (setq ext-addr (ash (logior (ash (hex-byte-at (+ +stage+ pos 9)) 8)
                                             (hex-byte-at (+ +stage+ pos 11))) 16)))
                (t nil))
              (setq pos (+ pos 11 (* reclen 2))))
            (setq pos (+ pos 1))))))
  fmt-ok)

(defun load-avr-elf (size)
  "Load AVR little-endian ELF32 image of SIZE bytes staged at +stage+."
  (declare (type u32 size))
  (cond
    ((or (< size 52) (/= (mem-read 8 (+ +stage+ 4)) 1) (/= (mem-read 8 (+ +stage+ 5)) 1)
         (/= (le16 (+ +stage+ 18)) +em-avr+))
     (say 0 "arduino: unsupported ELF (expected little-endian ELF32 EM_AVR)")
     fmt-e-unsupported)
    (t
     (let ((phoff (le32 (+ +stage+ 28)))
           (phent (le16 (+ +stage+ 42)))
           (phnum (le16 (+ +stage+ 44)))
           (flash-sz (with-machine-model (arduino) (model-value :flash-bytes)))
           (r fmt-ok))
       (declare (type u32 phoff phent phnum flash-sz) (type s32 r))
       (dotimes (i phnum)
         (let ((ph (+ +stage+ phoff (* i phent))))
           (when (and (= r fmt-ok) (= (le32 ph) 1) (/= (le32 (+ ph 16)) 0))
             (let ((off (le32 (+ ph 4)))
                   (pa (le32 (+ ph 12)))
                   (filesz (le32 (+ ph 16))))
               (declare (type u32 off pa filesz))
               (cond
                 ((> (+ off filesz) size)
                  (say 0 "arduino: ELF segment out of file bounds")
                  (setq r fmt-e-format))
                 ((< pa +avr-data-base+)
                  (dotimes (k filesz)
                    (when (< (+ pa k) flash-sz)
                      (mem-write 8 (+ pa k) (mem-read 8 (+ +stage+ off k))))))
                 (t
                  (let ((da (- pa +avr-data-base+)))
                    (dotimes (k filesz)
                      (isa.avr:avr-sram-write-hook *cpu* (+ da k) (mem-read 8 (+ +stage+ off k)))))))))))
       r))))

(defun ard-load-image (arg-idx)
  "Read image from command-line ARG-IDX into AVR flash (ELF32, Intel HEX, or raw binary)."
  (declare (type u32 arg-idx))
  (let* ((n (host-arg arg-idx +path-buf+ +path-max+))
         (h (if (or (<= n 0) (>= n +path-max+)) -1 (host-file-open +path-buf+ (wrap 32 n)))))
    (declare (type s32 h))
    (if (< h 0)
        (progn (say 0 "arduino: cannot open firmware image") fmt-e-io)
        (let ((size (host-file-size h)))
          (if (or (< size 0) (> size +stage-max+)
                  (/= (host-file-read h 0 +stage+ (wrap 32 size)) size))
              (progn (host-file-close h) (say 0 "arduino: cannot read firmware image") fmt-e-io)
              (progn
                (host-file-close h)
                (let ((sz (wrap 32 size))
                      (flash-sz (with-machine-model (arduino) (model-value :flash-bytes))))
                  (declare (type u32 sz flash-sz))
                  ;; Erase flash to 0xFF before programming
                  (dotimes (i flash-sz) (mem-write 8 i #xFF))
                  (cond
                    ((and (>= sz 4) (= (le32 +stage+) #x464C457F))
                     (load-avr-elf sz))
                    ((and (>= sz 11) (= (mem-read 8 +stage+) 58))
                     (load-ihex sz))
                    (t
                     (dotimes (i (min sz flash-sz))
                       (mem-write 8 i (mem-read 8 (+ +stage+ i))))
                     fmt-ok)))))))))
