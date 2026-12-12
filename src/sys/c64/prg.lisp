;;;; prg.lisp - C64 PRG executable loader (with BASIC SYS stub detection) and optional BASIC/KERNAL/CHARGEN ROM loaders.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A .prg file begins with a 2-byte little-endian load address followed by
;;;; raw bytes loaded into C64 RAM. When loaded at $0801 (BASIC start) and a
;;;; BASIC SYS token ($9E) followed by ASCII decimal digits is present, the
;;;; decimal address is parsed as the machine-code entry point; otherwise the
;;;; load address itself is used.

(in-package :sys.c64)

(defun prg-parse-basic-sys (load-addr payload-len)
  "scan a $0801 BASIC stub for token $9E (SYS) + decimal digits -> entry or 0"
  (declare (type u16 load-addr) (type u32 payload-len))
  (if (or (/= load-addr #x0801) (< payload-len 8))
      0
      (let ((limit (min payload-len 64)) (pos 4) (found 0) (val 0))
        (declare (type u32 limit pos) (type u8 found) (type u32 val))
        (loop while (< pos limit) do
          (let ((b (mem-read 8 (+ +ram+ (logand (+ load-addr pos) #xFFFF)))))
            (declare (type u8 b))
            (cond ((= b #x9E)           ; BASIC SYS token
                   (setq found 1 pos (+ pos 1))
                   (return))
                  ((= b 0) (return))
                  (t (setq pos (+ pos 1))))))
        (if (= found 0)
            0
            (progn
              ;; Skip spaces after SYS token
              (loop while (and (< pos limit)
                               (= (mem-read 8 (+ +ram+ (logand (+ load-addr pos) #xFFFF))) #x20))
                    do (setq pos (+ pos 1)))
              (let ((digits 0))
                (declare (type u8 digits))
                (loop while (< pos limit) do
                  (let ((b (mem-read 8 (+ +ram+ (logand (+ load-addr pos) #xFFFF)))))
                    (declare (type u8 b))
                    (if (and (>= b #x30) (<= b #x39))
                        (setq val (+ (* val 10) (- b #x30)) digits 1 pos (+ pos 1))
                        (return))))
                (if (and (= digits 1) (<= val #xFFFF)) val 0)))))))

(defun prg-load-bytes (buf size)
  "load a PRG image staged at BUF (SIZE bytes) into C64 RAM -> 0 or fmt-e-format"
  (declare (type u32 buf size))
  (if (< size 3)
      (progn (say 0 "c64: PRG file is smaller than 3 bytes") fmt-e-format)
      (let* ((load-addr (logior (mem-read 8 buf) (ash (mem-read 8 (+ buf 1)) 8)))
             (len (- size 2)))
        (declare (type u16 load-addr) (type u32 len))
        (if (> (+ load-addr len) #x10000)
            (progn (say 0 "c64: PRG payload (" (hex load-addr 4) " + " (udec len) " bytes) exceeds 64 KiB RAM")
                   fmt-e-format)
            (progn
              (dotimes (i len)
                (mem-write 8 (+ +ram+ load-addr i) (mem-read 8 (+ buf 2 i))))
              (let ((sys-addr (prg-parse-basic-sys load-addr len)))
                (declare (type u32 sys-addr))
                (setq *prg-entry* (if (/= sys-addr 0) sys-addr load-addr)))
              (say 1 "c64: PRG loaded at $" (hex load-addr 4) " (" (udec len) " bytes), entry $"
                   (hex *prg-entry* 4))
              0)))))

(defun prg-load (path-arg)
  "load a .prg file named by CLI arg PATH-ARG -> 0 or error"
  (declare (type u32 path-arg))
  (let ((buf 0))
    (declare (type u32 buf))
    (arg-file-load (size path-arg (setq buf (stage-alloc size)) 3 #x10002) "c64" "the PRG"
      (prg-load-bytes buf size))))

(defun basic-load (path-arg)
  (declare (type u32 path-arg))
  (arg-file-load (size path-arg +basic+ #x2000 #x2000) "c64" "the BASIC ROM"
    (setq *basic-size* size)
    (say 1 "c64: BASIC ROM loaded (" (udec size) " bytes)")
    0))

(defun kernal-load (path-arg)
  (declare (type u32 path-arg))
  (arg-file-load (size path-arg +kernal+ #x2000 #x2000) "c64" "the KERNAL ROM"
    (setq *kernal-size* size)
    (say 1 "c64: KERNAL ROM loaded (" (udec size) " bytes)")
    0))

(defun chargen-load (path-arg)
  (declare (type u32 path-arg))
  (arg-file-load (size path-arg +chargen+ #x1000 #x1000) "c64" "the Character ROM"
    (setq *chargen-size* size)
    (say 1 "c64: Character ROM loaded (" (udec size) " bytes)")
    0))
