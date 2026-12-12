;;;; enc.lisp - Renesas RX encoding, decoding, and encoder round-trip checks across rxv1/rxv2/rxv3.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rx)

(defun decoded-name (m w)
  (let ((k (funcall (mfn m "DECODE") w)))
    (if (< k 0) nil (insn-name (nth k (isa-insn-list (rx-model-isa m)))))))

(defun fields-mask (i)
  (let ((v 0))
    (loop for (nil pos width) in (insn-fields i) do (setq v (dpb -1 (byte width pos) v)))
    v))

;; Patterns in target/rx/insns.decode overlap groups { A B } where B's all-1
;; field values intentionally collide with the more specific sibling A (e.g.
;; ld=11 -> *_rr, sz=11 -> pop/smovf/smovb/scmpu/smovu, cd=1111 -> bnot_*, cd=1110 -> bra).
(defparameter *shadowed-at-all-ones*
  '(bclr_rm bcnd.1 bmcnd_im bmcnd_ir bnot_rm bset_rm btst_rm
    push_r rmpa sstr suntil swhile xchg_mr.0))

(defparameter *known-words*
  ;; (left-aligned 32-bit fetch word, expected insn name, description)
  '((#x03000000 nop       "nop (0x03)")
    (#x02000000 rts       "rts (0x02)")
    (#x00000000 brk       "brk (0x00)")
    (#x66510000 mov_ir.0  "mov.l #5, r1 (0x66 0x51)")
    (#x62310000 add_irr.0 "add #3, r1 (0x62 0x31)")
    (#x4B120000 add_mr.0  "add r1, r2 (0x4B 0x12)")
    (#xFF231200 add_rrr   "add r1, r2, r3 (0xFF 0x23 0x12)")
    (#x7E510000 rolc      "rolc r1 (0x7E 0x51)")
    (#x7EB20000 pop       "pop r2 (0x7E 0xB2)")
    (#x7EA20000 push_r    "push.l r2 (0x7E 0xA2)")
    (#x7F8F0000 smovf     "smovf (0x7F 0x8F)")
    (#x7F8E0000 rmpa      "rmpa.l (0x7F 0x8E)")
    (#x2E040000 bra.0     "bra.b +4 (0x2E 0x04)")
    (#x20040000 bcnd.1    "beq.b +4 (0x20 0x04)")
    (#x39100000 bsr.0     "bsr.w +16 (0x39 0x10 0x00)")
    (#x7F960000 wait      "wait (0x7F 0x96)")))

(defun enc-model (m)
  (let* ((isa (rx-model-isa m)) (bad 0) (n 0) (enc-ok 0) (words 0))
    (flet ((fail (fmt &rest args)
             (incf bad) (format t "~(~A~): ~?~%" m fmt args)))
      (dolist (e (rx-encodings))
        (let ((i (find (first e) (isa-insn-list isa) :key #'insn-name)))
          (incf n)
          (cond ((null i) (fail "~(~A~) not in ISA" (first e)))
                ((not (equal (insn-encoding i) (second e)))
                 (fail "~(~A~) encoding mismatch" (first e)))
                (t
                 (let ((w0 (insn-match i))
                       (w1 (logior (insn-match i) (fields-mask i)))
                       (enc-fn (symbol-function (rx-encoder-name (first e)))))
                   (unless (eq (decoded-name m w0) (first e))
                     (fail "~8,'0X decodes to ~(~A~), not ~(~A~)" w0 (decoded-name m w0) (first e)))
                   (unless (member (first e) *shadowed-at-all-ones*)
                     (unless (eq (decoded-name m w1) (first e))
                       (fail "~8,'0X decodes to ~(~A~), not ~(~A~)" w1 (decoded-name m w1) (first e))))
                   (let* ((nf (length (insn-fields i)))
                          (ew0 (apply enc-fn (make-list nf :initial-element 0)))
                          (ew1 (apply enc-fn (make-list nf :initial-element -1))))
                     (if (and (= ew0 w0) (= ew1 w1))
                         (incf enc-ok)
                         (fail "encoder ~(~A~) gave ~8,'0X/~8,'0X, want ~8,'0X/~8,'0X"
                               (first e) ew0 ew1 w0 w1))))))))
      (loop for (w expect what) in *known-words*
            do (incf words)
               (unless (eq (decoded-name m w) expect)
                 (fail "~A: ~8,'0X decodes to ~(~A~), want ~(~A~)" what w (decoded-name m w) expect)))
      ;; rx-emit-bytes check
      (let ((buf (make-array 16384 :element-type '(unsigned-byte 8) :initial-element 0)))
        (let ((pos (rx-emit-bytes buf 0 #xFF231200 3)))
          (unless (and (= pos 3) (= (aref buf 0) #xFF) (= (aref buf 1) #x23) (= (aref buf 2) #x12))
            (fail "rx-emit-bytes mismatch"))))
      (format t "~(~5A~) ~D encodings (~D encoders ok), ~D known words, ~D wrong~%" m n enc-ok words bad)
      (incf *checks* (+ n words 1))
      (incf *fails* bad))))

(dolist (m (rx-models)) (enc-model m))
(summary)
