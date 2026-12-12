;;;; addr.lisp - Series 32000 general addressing mode decoder, reader and writer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Every NS32000 general operand has a 5-bit addressing mode (0..31):
;;;;   00..07  Rn / Fn (register)
;;;;   08..0F  disp(Rn) (register relative)
;;;;   10..12  disp2(disp1(FP/SP/SB)) (memory relative)
;;;;   13      reserved
;;;;   14      immediate (big-endian, width = operand size)
;;;;   15      @disp (absolute)
;;;;   16      EXT(disp1)+disp2 (external via MOD table)
;;;;   17      TOS (top of stack: pop on read, push on write, in-place on rmw)
;;;;   18..1B  disp(FP/SP/SB/PC) (memory space)
;;;;   1C..1F  scaled index [Rn:B/W/D/Q] over a base mode in the index byte
;;;;
;;;; Index bytes (for modes 1C..1F) appear in the stream immediately after the
;;;; basic header, BEFORE any displacements or immediates of either operand.

(in-package :isa.ns32k)

(defun ns32k-mode-indexed-p (mode)
  (declare (type (unsigned-byte 8) mode))
  (>= mode #x1C))

(defun ns32k-fetch-idx1 (cpu g1)
  (declare (type ns32k-cpu cpu) (type (unsigned-byte 8) g1))
  (setf (aref (ns32k-idxb cpu) 0) (if (ns32k-mode-indexed-p g1) (ns32k-stream-u8 cpu) 0))
  0)

(defun ns32k-fetch-idx2 (cpu g1 g2)
  (declare (type ns32k-cpu cpu) (type (unsigned-byte 8) g1 g2))
  (setf (aref (ns32k-idxb cpu) 0) (if (ns32k-mode-indexed-p g1) (ns32k-stream-u8 cpu) 0))
  (setf (aref (ns32k-idxb cpu) 1) (if (ns32k-mode-indexed-p g2) (ns32k-stream-u8 cpu) 0))
  0)

(defun ns32k-resolve-base (cpu slot mode bytes is-float)
  "resolve a non-indexed general mode (0..#x1B) directly into operand slot SLOT of CPU"
  (declare (type ns32k-cpu cpu) (type (unsigned-byte 8) slot mode bytes is-float))
  (cond
    ;; 00..07: register Rn or Fn
    ((< mode 8)
     (setf (aref (ns32k-opk cpu) slot) (if (not (zerop is-float)) +opk-fpr+ +opk-gpr+)
           (aref (ns32k-opl cpu) slot) (the (unsigned-byte 32) mode)
           (aref (ns32k-opi cpu) slot) 0))
    ;; 08..0F: register relative disp(Rn)
    ((< mode #x10)
     (let ((d (ns32k-stream-disp cpu)))
       (setf (aref (ns32k-opk cpu) slot) +opk-mem+
             (aref (ns32k-opl cpu) slot) (n32 (+ (aref (ns32k-r cpu) (logand mode 7)) d))
             (aref (ns32k-opi cpu) slot) 0)))
    ;; 10..12: memory relative disp2(disp1(FP/SP/SB))
    ((<= mode #x12)
     (let* ((d1 (ns32k-stream-disp cpu))
            (d2 (ns32k-stream-disp cpu))
            (base (cond ((= mode #x10) (ns32k-fp cpu))
                        ((= mode #x11) (ns32k-sp cpu))
                        (t             (ns32k-sb cpu))))
            (ptr (ns32k-r32 cpu (n32 (+ base d1)))))
       (setf (aref (ns32k-opk cpu) slot) +opk-mem+
             (aref (ns32k-opl cpu) slot) (n32 (+ ptr d2))
             (aref (ns32k-opi cpu) slot) 0)))
    ;; 13: reserved
    ((= mode #x13)
     (ns32k-raise cpu +exc-illegal+)
     (setf (aref (ns32k-opk cpu) slot) +opk-imm+
           (aref (ns32k-opl cpu) slot) 0
           (aref (ns32k-opi cpu) slot) 0))
    ;; 14: immediate (big-endian in the instruction stream)
    ((= mode #x14)
     (let ((v (cond ((= bytes 1) (the (unsigned-byte 64) (ns32k-stream-u8 cpu)))
                    ((= bytes 2) (the (unsigned-byte 64) (ns32k-stream-be16 cpu)))
                    ((= bytes 4) (the (unsigned-byte 64) (ns32k-stream-be32 cpu)))
                    (t           (ns32k-stream-be64 cpu)))))
       (setf (aref (ns32k-opk cpu) slot) +opk-imm+
             (aref (ns32k-opl cpu) slot) 0
             (aref (ns32k-opi cpu) slot) v)))
    ;; 15: absolute @disp
    ((= mode #x15)
     (setf (aref (ns32k-opk cpu) slot) +opk-mem+
           (aref (ns32k-opl cpu) slot) (ns32k-stream-disp cpu)
           (aref (ns32k-opi cpu) slot) 0))
    ;; 16: external EXT(disp1)+disp2 via MOD table (link base at MOD+4)
    ((= mode #x16)
     (let* ((d1 (ns32k-stream-disp cpu))
            (d2 (ns32k-stream-disp cpu))
            (lb (ns32k-r32 cpu (n32 (+ (ns32k-mod cpu) 4))))
            (ptr (ns32k-r32 cpu (n32 (+ lb (n32 (* d1 4)))))))
       (setf (aref (ns32k-opk cpu) slot) +opk-mem+
             (aref (ns32k-opl cpu) slot) (n32 (+ ptr d2))
             (aref (ns32k-opi cpu) slot) 0)))
    ;; 17: TOS
    ((= mode #x17)
     (setf (aref (ns32k-opk cpu) slot) +opk-tos+
           (aref (ns32k-opl cpu) slot) 0
           (aref (ns32k-opi cpu) slot) 0))
    ;; 18..1B: memory space disp(FP/SP/SB/PC)
    ((<= mode #x1B)
     (let* ((d (ns32k-stream-disp cpu))
            (base (cond ((= mode #x18) (ns32k-fp cpu))
                        ((= mode #x19) (ns32k-sp cpu))
                        ((= mode #x1A) (ns32k-sb cpu))
                        (t             (ns32k-pc cpu)))))
       (setf (aref (ns32k-opk cpu) slot) +opk-mem+
             (aref (ns32k-opl cpu) slot) (n32 (+ base d))
             (aref (ns32k-opi cpu) slot) 0)))
    (t
     (ns32k-raise cpu +exc-illegal+)
     (setf (aref (ns32k-opk cpu) slot) +opk-imm+
           (aref (ns32k-opl cpu) slot) 0
           (aref (ns32k-opi cpu) slot) 0)))
  0)

(defun ns32k-resolve-op (cpu slot mode bytes is-float)
  "resolve general operand MODE into operand slot SLOT (0 or 1) of CPU"
  (declare (type ns32k-cpu cpu) (type (unsigned-byte 8) slot mode bytes is-float))
  (if (ns32k-mode-indexed-p mode)
      (let* ((ib (aref (ns32k-idxb cpu) slot))
             (bmode (logand (ash ib -3) #x1F))
             (ireg (logand ib 7))
             (scale (ash 1 (logand mode 3))))
        (if (or (< bmode 8) (= bmode #x13) (= bmode #x14) (>= bmode #x1C))
            (progn (ns32k-raise cpu +exc-illegal+)
                   (setf (aref (ns32k-opk cpu) slot) +opk-imm+
                         (aref (ns32k-opl cpu) slot) 0
                         (aref (ns32k-opi cpu) slot) 0))
            (progn
              (ns32k-resolve-base cpu slot bmode bytes is-float)
              (let* ((bk (aref (ns32k-opk cpu) slot))
                     (bl (aref (ns32k-opl cpu) slot))
                     (base-ea (if (= bk +opk-tos+) (ns32k-sp cpu) bl))
                     (off (n32 (* (aref (ns32k-r cpu) ireg) scale))))
                (setf (aref (ns32k-opk cpu) slot) +opk-mem+
                      (aref (ns32k-opl cpu) slot) (n32 (+ base-ea off))
                      (aref (ns32k-opi cpu) slot) 0)))))
      (ns32k-resolve-base cpu slot mode bytes is-float))
  0)

(defun ns32k-prep1 (cpu g1 b1 f1)
  (declare (type ns32k-cpu cpu) (type (unsigned-byte 8) g1 b1 f1))
  (ns32k-fetch-idx1 cpu g1)
  (ns32k-resolve-op cpu 0 g1 b1 f1))

(defun ns32k-prep2 (cpu g1 b1 f1 g2 b2 f2)
  (declare (type ns32k-cpu cpu) (type (unsigned-byte 8) g1 b1 f1 g2 b2 f2))
  (ns32k-fetch-idx2 cpu g1 g2)
  (ns32k-resolve-op cpu 0 g1 b1 f1)
  (ns32k-resolve-op cpu 1 g2 b2 f2))

;;; ---- Reading, writing, and taking the effective address of resolved operands ----

(defun ns32k-op-read32 (cpu slot bytes rmw)
  "read an integer operand (1, 2 or 4 bytes) from SLOT; TOS pops unless RMW=1"
  (declare (type ns32k-cpu cpu) (type (unsigned-byte 8) slot bytes rmw))
  (let ((k (aref (ns32k-opk cpu) slot))
        (l (aref (ns32k-opl cpu) slot))
        (mask (ns32k-size-mask bytes)))
    (cond ((= k +opk-gpr+) (logand (aref (ns32k-r cpu) (logand l 7)) mask))
          ((= k +opk-fpr+) (logand (the (unsigned-byte 32) (logand (aref (ns32k-f cpu) (logand l 7)) #xFFFFFFFF)) mask))
          ((= k +opk-imm+) (logand (the (unsigned-byte 32) (logand (aref (ns32k-opi cpu) slot) #xFFFFFFFF)) mask))
          ((= k +opk-tos+)
           (let* ((sp (ns32k-sp cpu))
                  (v (logand (the (unsigned-byte 32) (logand (ns32k-rmem cpu sp bytes) #xFFFFFFFF)) mask)))
             (when (zerop rmw)
               (ns32k-set-sp cpu (n32 (+ sp bytes))))
             v))
          (t (logand (the (unsigned-byte 32) (logand (ns32k-rmem cpu l bytes) #xFFFFFFFF)) mask)))))

(defun ns32k-op-write32 (cpu slot bytes v rmw)
  "write an integer operand (1, 2 or 4 bytes) to SLOT; TOS pushes unless RMW=1;
   writing a byte or word to a GPR preserves upper bits of the 32-bit register"
  (declare (type ns32k-cpu cpu) (type (unsigned-byte 8) slot bytes rmw)
           (type (unsigned-byte 32) v))
  (let ((k (aref (ns32k-opk cpu) slot))
        (l (aref (ns32k-opl cpu) slot))
        (mask (ns32k-size-mask bytes)))
    (cond ((= k +opk-gpr+)
           (let* ((idx (logand l 7))
                  (old (aref (ns32k-r cpu) idx))
                  (keep (logand #xFFFFFFFF (lognot mask))))
             (setf (aref (ns32k-r cpu) idx) (logior (logand old keep) (logand v mask)))))
          ((= k +opk-fpr+)
           (let ((idx (logand l 7)))
             (setf (aref (ns32k-f cpu) idx) (the (unsigned-byte 64) (logand v mask)))))
          ((= k +opk-tos+)
           (let ((sp (if (zerop rmw) (n32 (- (ns32k-sp cpu) bytes)) (ns32k-sp cpu))))
             (when (zerop rmw) (ns32k-set-sp cpu sp))
             (ns32k-wmem cpu sp bytes (the (unsigned-byte 64) (logand v mask)))))
          ((= k +opk-mem+)
           (ns32k-wmem cpu l bytes (the (unsigned-byte 64) (logand v mask))))
          (t (ns32k-raise cpu +exc-illegal+))))
  0)

(defun ns32k-op-read64 (cpu slot bytes rmw)
  "read a 32-bit (bytes=4) or 64-bit (bytes=8) floating-point operand from SLOT"
  (declare (type ns32k-cpu cpu) (type (unsigned-byte 8) slot bytes rmw))
  (let ((k (aref (ns32k-opk cpu) slot))
        (l (aref (ns32k-opl cpu) slot)))
    (cond ((= k +opk-fpr+)
           (let ((v (aref (ns32k-f cpu) (logand l 7))))
             (if (= bytes 4) (logand v #xFFFFFFFF) v)))
          ((= k +opk-gpr+)
           (the (unsigned-byte 64) (aref (ns32k-r cpu) (logand l 7))))
          ((= k +opk-imm+)
           (aref (ns32k-opi cpu) slot))
          ((= k +opk-tos+)
           (let* ((sp (ns32k-sp cpu))
                  (v (ns32k-rmem cpu sp bytes)))
             (when (zerop rmw)
               (ns32k-set-sp cpu (n32 (+ sp bytes))))
             v))
          (t (ns32k-rmem cpu l bytes)))))

(defun ns32k-op-write64 (cpu slot bytes v rmw)
  "write a 32-bit (bytes=4) or 64-bit (bytes=8) floating-point operand to SLOT"
  (declare (type ns32k-cpu cpu) (type (unsigned-byte 8) slot bytes rmw)
           (type (unsigned-byte 64) v))
  (let ((k (aref (ns32k-opk cpu) slot))
        (l (aref (ns32k-opl cpu) slot)))
    (cond ((= k +opk-fpr+)
           (let ((idx (logand l 7)))
             (if (= bytes 4)
                 (setf (aref (ns32k-f cpu) idx)
                       (logior (logand (aref (ns32k-f cpu) idx) #xFFFFFFFF00000000)
                               (logand v #xFFFFFFFF)))
                 (setf (aref (ns32k-f cpu) idx) v))))
          ((= k +opk-tos+)
           (let ((sp (if (zerop rmw) (n32 (- (ns32k-sp cpu) bytes)) (ns32k-sp cpu))))
             (when (zerop rmw) (ns32k-set-sp cpu sp))
             (ns32k-wmem cpu sp bytes v)))
          ((= k +opk-mem+)
           (ns32k-wmem cpu l bytes v))
          (t (ns32k-raise cpu +exc-illegal+))))
  0)

(defun ns32k-op-ea (cpu slot)
  "effective address of an address-class operand in SLOT"
  (declare (type ns32k-cpu cpu) (type (unsigned-byte 8) slot))
  (let ((k (aref (ns32k-opk cpu) slot))
        (l (aref (ns32k-opl cpu) slot)))
    (cond ((= k +opk-mem+) l)
          ((= k +opk-tos+) (ns32k-sp cpu))
          (t (ns32k-raise cpu +exc-illegal+) 0))))
