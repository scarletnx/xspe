;;;; enc.lisp - PA-RISC encoding, decoding, and encoder round-trip checks across hppa32 and hppa64.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.hppa)

(defun decoded-name (m w)
  (let ((k (funcall (mfn m "DECODE") w)))
    (if (< k 0) nil (insn-name (nth k (isa-insn-list (hppa-model-isa m)))))))

(defun fields-mask (i)
  (let ((v 0))
    (loop for (nil pos width) in (insn-fields i) do (setq v (dpb -1 (byte width pos) v)))
    v))

(defparameter *known-words*
  ;; (word expected-insn-name description)
  '((#x08000240 or          "nop (or %r0,%r0,%r0)")
    (#x341C0004 ldo         "ldi 2,%r28 (ldo 2(%r0),%r28)")
    (#x20200800 ldil        "ldil L%0x1000,%r1")
    (#x08220603 add         "add %r2,%r1,%r3")
    (#x08220A03 add_l       "add,l %r2,%r1,%r3")
    (#x08220403 sub         "sub %r2,%r1,%r3")
    (#x08220883 cmpclr      "cmpclr %r2,%r1,%r3")
    (#x08220743 hshladd.1   "hshladd %r2,1,%r1,%r3 (sh=1)")
    (#x082207C3 hshladd.0   "hshladd %r2,3,%r1,%r3 (sh=3)")
    (#x08220703 add_c       "add,c %r2,%r1,%r3 (sh=0)")
    (#x48220008 ld.4        "ldw 4(%r1),%r2")
    (#x68220008 st.3        "stw %r2,4(%r1)")
    (#xE8400000 bl.0        "b,l .+8,%r2")
    (#xEAC0C000 bv          "bv %r0(%r2)")
    (#xE840D000 bve.0       "bve (%r2)")
    (#x00000000 break       "break 0,0")
    (#xFFFDEAD0 halt        "QEMU firmware halt")))

(defun enc-model (m)
  (let* ((isa (hppa-model-isa m)) (bad 0) (n 0) (enc-ok 0) (words 0))
    (flet ((fail (fmt &rest args)
             (incf bad) (format t "~(~A~): ~?~%" m fmt args)))
      ;; 1. Every generated table entry decodes cleanly (all-0 fields, all-1 fields, and via hppa-enc/NAME)
      (dolist (e (hppa-encodings))
        (let ((i (find (first e) (isa-insn-list isa) :key #'insn-name)))
          (incf n)
          (cond ((null i) (fail "~(~A~) not in ISA" (first e)))
                ((not (equal (insn-encoding i) (second e)))
                 (fail "~(~A~) encoding mismatch" (first e)))
                (t
                 (let ((w0 (insn-match i))
                       (w1 (logior (insn-match i) (fields-mask i)))
                       (enc-fn (symbol-function (hppa-encoder-name (first e)))))
                   ;; Note: diag_unimp is intentionally shadowed by specific diag_* encodings at their exact match words
                   (unless (eq (first e) 'diag_unimp)
                     (dolist (w (list w0 w1))
                       (unless (eq (decoded-name m w) (first e))
                         (fail "~8,'0X decodes to ~(~A~), not ~(~A~)" w (decoded-name m w) (first e)))))
                   ;; Verify encoder produces w0 on all-0 fields and w1 on all-1 fields
                   (let* ((nf (length (insn-fields i)))
                          (ew0 (apply enc-fn (make-list nf :initial-element 0)))
                          (ew1 (apply enc-fn (make-list nf :initial-element -1))))
                     (if (and (= ew0 w0) (= ew1 w1))
                         (incf enc-ok)
                         (fail "encoder ~(~A~) gave ~8,'0X/~8,'0X, want ~8,'0X/~8,'0X"
                               (first e) ew0 ew1 w0 w1))))))))
      ;; 2. Known PA-RISC machine words
      (loop for (w expect what) in *known-words*
            do (incf words)
               (unless (eq (decoded-name m w) expect)
                 (fail "~A: ~8,'0X decodes to ~(~A~), want ~(~A~)" what w (decoded-name m w) expect)))
      ;; 3. hppa-emit32 big-endian check
      (let ((buf (make-array 16384 :element-type '(unsigned-byte 8) :initial-element 0)))
        (let ((pos (hppa-emit32 buf 0 #x12345678)))
          (unless (and (= pos 4) (= (aref buf 0) #x12) (= (aref buf 1) #x34)
                       (= (aref buf 2) #x56) (= (aref buf 3) #x78))
            (fail "hppa-emit32 big-endian mismatch"))))
      (format t "~(~6A~) ~D encodings (~D encoders ok), ~D known words, ~D wrong~%" m n enc-ok words bad)
      (incf *checks* (+ n words 1))
      (incf *fails* bad))))

(dolist (m (hppa-models)) (enc-model m))
(summary)
