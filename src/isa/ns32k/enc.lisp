;;;; enc.lisp - NS32000 instruction header and displacement encoders, plus memory loader.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ns32k)

(defun ns32k-enc-header (name &key (g1 0) (g2 0) (q 0) (preg 0) (mreg 0) (reg 0) (opt 0) (cfg 0))
  "encode the 1-, 2- or 3-byte basic header of NAME into a list of bytes (little-endian)"
  (let* ((e (ns32k-enc-of name))
         (hb (ne-hbytes e))
         (opbits (* hb 8))
         (ops (ne-ops e))
         (w (ne-seed e))
         (bit opbits)
         (gidx 0))
    (loop for i from 0 below (length ops) by 2
          do (let ((kind (char ops (1+ i))))
               (case kind
                 (#\f
                  (decf bit 5)
                  (decf bit 5)
                  (setq w (logior w (ash (logand g2 #x1F) bit))))
                 ((#\B #\W #\D #\F #\L #\I #\Z #\A)
                  (incf gidx)
                  (decf bit 5)
                  (setq w (logior w (ash (logand (if (= gidx 1) g1 g2) #x1F) bit))))
                 ((#\q #\H)
                  (decf bit 4)
                  (setq w (logior w (ash (logand q #xF) bit))))
                 (#\P
                  (decf bit 4)
                  (setq w (logior w (ash (logand preg #xF) bit))))
                 (#\M
                  (decf bit 4)
                  (setq w (logior w (ash (logand mreg #xF) bit))))
                 (#\C
                  (decf bit 4)
                  (setq w (logior w (ash (logand opt #xF) bit))))
                 (#\r
                  (decf bit 3)
                  (setq w (logior w (ash (logand reg #x7) bit))))
                 (#\O
                  (decf bit 9)
                  (setq w (logior w (ash (logand cfg #x1FF) bit))))
                 (#\S
                  (decf bit 8)
                  (setq w (logior w (ash (logand opt #xFF) bit)))))))
    (loop for b from 0 below hb
          collect (logand (ash w (- (* b 8))) #xFF))))

(defun ns32k-enc-disp (val)
  "encode signed integer VAL as a Series 32000 1-, 2- or 4-byte displacement"
  (cond ((and (>= val -64) (<= val 63))
         (list (logand val #x7F)))
        ((and (>= val -8192) (<= val 8191))
         (let ((u (logand val #x3FFF)))
           (list (logior #x80 (logand (ash u -8) #x3F))
                 (logand u #xFF))))
        (t
         (let ((u (logand val #x3FFFFFFF)))
           (list (logior #xC0 (logand (ash u -24) #x3F))
                 (logand (ash u -16) #xFF)
                 (logand (ash u -8) #xFF)
                 (logand u #xFF))))))

(defun ns32k-enc-be (val bytes)
  "encode VAL big-endian in BYTES bytes (for immediate operands)"
  (loop for i from (1- bytes) downto 0
        collect (logand (ash val (- (* i 8))) #xFF)))

(defun ns32k-load (cpu bytes &optional (base 0))
  "load a list or vector of bytes into CPU's memory starting at BASE"
  (let ((addr base))
    (if (listp bytes)
        (dolist (b bytes)
          (ns32k-w8 cpu addr (logand b #xFF))
          (setq addr (n32 (+ addr 1))))
        (dotimes (i (length bytes))
          (ns32k-w8 cpu addr (logand (aref bytes i) #xFF))
          (setq addr (n32 (+ addr 1))))))
  0)
