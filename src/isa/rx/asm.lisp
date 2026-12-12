;;;; asm.lisp - Renesas RX byte-stream test assembler over gen/opcodes.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (rx-assemble model forms org) -> list of bytes (0..255).
;;;; Each form is:
;;;;   - a symbol: label at current byte address
;;;;   - an integer: literal byte (0..255)
;;;;   - (:le16 v) / (:le32 v): literal 16/32-bit little-endian integer (or label)
;;;;   - (:bra.b target) / (:bcnd.b cd target) / (:bsr.w target): PC-relative branch to label
;;;;   - (insn-name field-vals... [:trail byte...]): encodes INSN-NAME's prefix bytes from
;;;;     gen/opcodes.lisp followed by any optional trailing displacement/immediate bytes.

(in-package :isa.rx)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rx-prefix-len (name)
    (let ((e (find name *rx-encodings* :key #'first)))
      (unless e (error "rx-assemble: unknown instruction ~S" name))
      (fourth e)))

  (defun rx-form-size (form)
    (cond
      ((symbolp form) 0)
      ((integerp form) 1)
      ((eq (first form) :le16) 2)
      ((eq (first form) :le32) 4)
      ((eq (first form) :bra.b) 2)
      ((eq (first form) :bcnd.b) 2)
      ((eq (first form) :bsr.w) 3)
      ((eq (first form) :mov.l.i) 6) ; 2-byte prefix (li=0 -> 4B) + 4B LE imm
      (t
       (let* ((trail-pos (position :trail form))
              (trail-n (if trail-pos (- (length form) trail-pos 1) 0)))
         (+ (rx-prefix-len (first form)) trail-n)))))

  (defun rx-resolve (x labels)
    (if (symbolp x)
        (or (cdr (assoc x labels)) (error "rx-assemble: unknown label ~S" x))
        x))

  (defun rx-word-to-bytes (w n)
    (loop for k from 0 below n
          collect (ldb (byte 8 (- 24 (* k 8))) w)))

  (defun rx-encode-form (isa form pc labels)
    (cond
      ((integerp form) (list (logand form #xFF)))
      ((eq (first form) :le16)
       (let ((v (rx-resolve (second form) labels)))
         (list (ldb (byte 8 0) v) (ldb (byte 8 8) v))))
      ((eq (first form) :le32)
       (let ((v (rx-resolve (second form) labels)))
         (list (ldb (byte 8 0) v) (ldb (byte 8 8) v)
               (ldb (byte 8 16) v) (ldb (byte 8 24) v))))
      ((eq (first form) :bra.b)
       (let ((disp (- (rx-resolve (second form) labels) pc)))
         (list #x2E (ldb (byte 8 0) disp))))
      ((eq (first form) :bcnd.b)
       (let ((cd (second form))
             (disp (- (rx-resolve (third form) labels) pc)))
         (list (logior #x20 (logand cd 15)) (ldb (byte 8 0) disp))))
      ((eq (first form) :bsr.w)
       (let ((disp (- (rx-resolve (second form) labels) pc)))
         (list #x39 (ldb (byte 8 0) disp) (ldb (byte 8 8) disp))))
      ((eq (first form) :mov.l.i)
       (let ((rd (second form))
             (v (rx-resolve (third form) labels)))
         (list #xFB (logior (ash (logand rd 15) 4) #x02)
               (ldb (byte 8 0) v) (ldb (byte 8 8) v)
               (ldb (byte 8 16) v) (ldb (byte 8 24) v))))
      (t
       (let* ((trail-pos (position :trail form))
              (main (if trail-pos (subseq form 0 trail-pos) form))
              (trail (if trail-pos (subseq form (1+ trail-pos)) nil))
              (info (find-insn isa (first main)))
              (fields (insn-fields info))
              (vals (rest main))
              (w (insn-match info))
              (n (rx-prefix-len (first main))))
         (unless (= (length vals) (length fields))
           (error "rx-assemble: ~S expects ~D fields (~S), got ~D"
                  (first main) (length fields) (mapcar #'first fields) (length vals)))
         (loop for (nil pos width) in fields
               for v in vals
               do (setq w (logior w (ash (ldb (byte width 0) (rx-resolve v labels)) pos))))
         (append (rx-word-to-bytes w n)
                 (mapcar (lambda (b) (logand (rx-resolve b labels) #xFF)) trail))))))

  (defun rx-assemble (model forms &optional (org 0))
    "assemble FORMS for MODEL (:rxv1/:rxv2/:rxv3) from ORG -> list of bytes"
    (let ((isa (rx-model-isa model))
          (labels nil)
          (pc org))
      (dolist (f forms)
        (if (symbolp f)
            (push (cons f pc) labels)
            (incf pc (rx-form-size f))))
      (let ((out nil) (pc org))
        (dolist (f forms (apply #'append (nreverse out)))
          (unless (symbolp f)
            (push (rx-encode-form isa f pc labels) out)
            (incf pc (rx-form-size f))))))))
