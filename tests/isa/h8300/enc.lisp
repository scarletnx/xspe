;;;; enc.lisp - H8/300 family decode and encoder verification across all four models.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.h8300)

(defun decoder-of (m) (mfn m "DECODE"))

(defun decoded-name (m w)
  (let ((k (funcall (decoder-of m) w)))
    (if (< k 0) nil (insn-name (nth k (isa-insn-list (h8300-model-isa m)))))))

(defun fields-mask (i)
  (let ((v 0))
    (loop for (nil pos width) in (insn-fields i) do (setq v (dpb -1 (byte width pos) v)))
    v))

;; H8SX instructions whose all-zeros field value intentionally matches a more-specific H8 instruction
(defparameter *h8sx-specialised-zero*
  '(add.w.i3nz.rd16 sub.w.i3nz.rd16 cmp.w.i3nz.rd16 mov.w.i3nz.rd16
    ;; @(d:2,ERn) has d = 1 to 3: d = 0 is @ERn
    mov.l.rs32.d2 mov.l.d2.rd32 alu.l.d2.ea rmw.l.d2))

;; Hand-worked instruction words (32-bit big-endian stream window w0<<16 | w1) from Renesas manuals
(defparameter *hand-words*
  '((#x00000000 nop)
    (#x01800000 sleep)
    (#x80050000 add.b.i8.rd8)
    (#x08120000 add.b.rs8.rd8)
    (#x09120000 add.w.rs16.rd16)
    (#x19120000 sub.w.rs16.rd16)
    (#x0B070000 adds.k.rdp)
    (#x1B870000 subs.k.rdp)
    (#xF0420000 mov.b.i8.rd8)
    (#x68010000 mov.b.ind.rd8)
    (#x6C010000 mov.b.pinc.rd8)
    (#x6D810000 mov.w.rs16.pdec)
    (#x70300000 bset.i3.rd8)
    (#x72300000 bclr.i3.rd8)
    (#x73300000 btst.i3.rd8)
    (#x40040000 bra.r8)
    (#x47FE0000 beq.r8)
    (#x55060000 bsr.r8)
    (#x54700000 rts)
    (#x56700000 rte)
    (#x50120000 mulxu.b.rs8.rd16)
    (#x51120000 divxu.b.rs8.rd16)
    ;; H8/300H and up
    (#x79120000 add.w.i16.rd16)
    (#x0A920000 add.l.rs32.rd32)
    (#x7A120000 add.l.i32.rd32)
    (#x01006912 mov.l.ind.rd32)
    (#x01006D92 mov.l.rs32.pdec)
    (#x58000000 bra.r16)
    (#x57100000 trapa.i2)
    (#x01C05012 mulxs.b.rs8.rd16)
    (#x01D05112 divxs.b.rs8.rd16)
    ;; H8S and up
    (#x01A00000 clrmac)
    (#x01606D12 mac.pinc.pinc)
    (#x01E07B1C tas.ind)
    (#x01106D73 ldm.l.2)
    (#x01206DF1 stm.l.34)
    (#x01410705 ldc.i8.exr)
    (#x01007800 mov.l.d32)
    (#x01007890 mov.l.rs32.d32.gas)
    (#x6A100000 bitop.a16.r)
    (#x6A180000 bitop.a16.rw)
    ;; H8SX
    (#x7B940000 movmd.b)
    (#x7BB40000 movmd.l)
    (#x01C25012 muls.w.rs16.rd16)
    (#x01D25312 divs.l.rs32.rd32)
    (#x03610000 ldc.rs32.vbrsbr)
    (#x02610000 stc.vbrsbr.rd32)
    ;; general addressing modes: [H8SX-SM] 2.4
    (#x01788080 mov.b.ea.ea)
    (#x01798058 xor.b.rs8.ea)
    (#x015EC110 add.w.i16.ea)
    (#x7A7C8000 mov.l.i16.ea)
    (#x01046F1C alu.l.d16.ea)
    (#x7C10FA38 bfld.i8.ind.r38)
    (#x7D107057 bset-eq.i3.ind)
    (#x7C105C90 bsr-bs.i3.ind.r16)
    (#x015F81D3 mova-l.l.xw16.ea.r332)))

(defun enc-model (m)
  (let ((isa (h8300-model-isa m)) (bad 0) (n 0) (hand 0))
    (flet ((fail (fmt &rest args)
             (incf bad) (format t "~(~A~): ~?~%" m fmt args)))
      (dolist (i (isa-insn-list isa))
        (when (search "refused" (insn-doc i)) (fail "~(~A~) has no meaning" (insn-name i))))
      (dolist (e (h8300-encodings m))
        (let ((i (find (first e) (isa-insn-list isa) :key #'insn-name)))
          (incf n)
          (cond
            ((null i) (fail "~(~A~) not in ISA" (first e)))
            ((not (equal (insn-encoding i) (second e)))
             (fail "~(~A~) encoding mismatch" (first e)))
            (t
             (let* ((fmask (fields-mask i))
                    (w-all1 (logior (insn-match i) fmask))
                    (w-all0 (insn-match i)))
               (unless (eq (decoded-name m w-all1) (first e))
                 (fail "~8,'0X (all-1) decodes to ~(~A~), want ~(~A~)" w-all1 (decoded-name m w-all1) (first e)))
               (unless (member (first e) *h8sx-specialised-zero*)
                 (unless (eq (decoded-name m w-all0) (first e))
                   (fail "~8,'0X (all-0) decodes to ~(~A~), want ~(~A~)" w-all0 (decoded-name m w-all0) (first e))))
               (let ((enc-w (apply (symbol-function (h8300-encoder-name (first e)))
                                   (mapcar (lambda (f) (1- (ash 1 (third f)))) (insn-fields i)))))
                 (unless (= enc-w w-all1)
                   (fail "h8300-enc/~(~A~) gives ~8,'0X, want ~8,'0X" (first e) enc-w w-all1))))))))
      (loop for (w name) in *hand-words*
            when (h8300-encoding-entry name m)
              do (incf hand)
                 (unless (eq (decoded-name m w) name)
                   (fail "hand ~8,'0X decodes to ~(~A~), want ~(~A~)" w (decoded-name m w) name)))
      (format t "~(~6A~): ~D encodings, ~D hand words, ~D wrong~%" m n hand bad))))

(dolist (m (h8300-models)) (enc-model m))
