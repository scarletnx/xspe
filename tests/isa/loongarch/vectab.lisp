;;;; vectab.lisp - the LoongArch vector instructions as a table for generators, and a runner for one of them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; For whoever compares the semantics with another implementation on random
;;;; inputs (qemu-system-loongarch64): each vector instruction runs alone from
;;;; its encoded word. LA-VEC-TABLE gives a row for each, a plist:
;;;;
;;;;   :name    the mnemonic
;;;;   :mask :match   the word's fixed bits
;;;;   :fields  ((name position width) ...), every value of each valid but for :valid
;;;;   :reads   the fields whose registers it reads: vd vj vk va (vector), rj rk (general)
;;;;   :writes  :vr (bits 127:0 of vd; 255:128 architecturally undefined), :xr (all 256), :gpr (rd),
;;;;            :fcc (cd) or :mem
;;;;   :fcsr    t where it reports in FCSR0 (and rounds by FCSR0.RM, unless its name says how)
;;;;   :bytes   a memory instruction's size; its address is rj + imm, or rj + rk without IMM (LDREPL and
;;;;            STELM: the immediate counts elements); immediates are signed
;;;;   :valid   :vldi (bit 12 clear or bits 11:8 at most 12) or :fcond (bits 4:1 one of 0-8, 10, 12); other
;;;;            encodings are illegal instructions
;;;;
;;;; (LA-VEC-TABLE-PRINT) writes the rows one to a line. LA-VEC-RUN runs a word
;;;; on registers a caller sets. Values left to the implementation, where a
;;;; difference is no error: division by zero (0 here, as in QEMU) and VFRECIPE
;;;; and VFRSQRTE (the rounded quotient, as in QEMU).

(in-package :isa.loongarch)

(defun la-vec-memory-bytes (name width)
  (let ((s (symbol-name name)))
    (flet ((has (x) (search x s)))
      (cond ((or (has "VLDREPL") (has "VSTELM"))
             (ecase (char s (1- (length s))) (#\B 1) (#\H 2) (#\W 4) (#\D 8)))
            ((member s '("VLD" "VLDX" "VST" "VSTX" "XVLD" "XVLDX" "XVST" "XVSTX") :test #'string=) (floor width 8))))))

(defun la-vec-reads-vd-p (name)
  "does the instruction read its old destination? (a store reads only that)"
  (let ((s (string-left-trim "X" (symbol-name name))))
    (or (member (symbol-name name) '("XVINSVE0.W" "XVINSVE0.D" "XVPERMI.Q" "VSHUF4I.D" "XVSHUF4I.D" "VSHUF.H" "VSHUF.W" "VSHUF.D"
                                     "XVSHUF.H" "XVSHUF.W" "XVSHUF.D" "VPERMI.W" "XVPERMI.W" "VBITSELI.B" "XVBITSELI.B")
                :test #'string=)
        (some (lambda (p) (and (>= (length s) (length p)) (string= (subseq s 0 (length p)) p)))
              '("VMADD" "VMSUB" "VEXTRINS" "VFRSTP" "VINSGR2VR" "VST"))
        ;; the narrowing shifts by an immediate: VSRLNI, VSSRARNI ...
        (and (search "NI." s) (or (search "VSR" s) (search "VSSR" s))))))

(defun la-encoding-p (name)
  (and (assoc name *la-encodings*) t))

;; By the name: the four XVADDWOD.wide.unsigned.signed carry :lsx in gen/opcodes.lisp, as [QEMU]'s
;; TRANS lines name LSX for them (insn_trans/trans_vec.c.inc)
(defun la-lasx-p (name)
  (let ((s (symbol-name name)))
    (or (char= (char s 0) #\X) (= 0 (or (search "VEXT2XV" s) -1)))))

(defun la-vec-table ()
  "a plist for each LSX and LASX instruction of the model (the header)"
  (loop for i in (isa-insn-list 'loongarch)
        for name = (insn-name i)
        for args = (la-args name)
        for s = (symbol-name name)
        for lasx = (la-lasx-p name)
        for bytes = (la-vec-memory-bytes name (if lasx 256 128))
        for store = (and bytes (search "VST" s))
        for fp = (and (= 0 (or (search "VF" (string-left-trim "X" s)) -1))
                      (not (search "VFCLASS" s)) (not (search "VFRSTP" s)))
        when (assoc name (la-vector-encodings))
          collect (list :name name
                        :mask (logand #xFFFFFFFF (lognot (loop for (nil pos width) in (insn-fields i) sum (ash (1- (ash 1 width)) pos))))
                        :match (la-vec-word name)
                        :fields (mapcar (lambda (f) (subseq f 0 3)) (insn-fields i))
                        :reads (append (when (la-vec-reads-vd-p name) '(vd))
                                       (remove-if-not (lambda (a) (member a '(vj vk va rj rk))) args))
                        :writes (cond (store :mem) ((member 'rd args) :gpr) ((member 'cd args) :fcc) (lasx :xr) (t :vr))
                        :fcsr (and fp t)
                        :bytes bytes
                        :valid (cond ((search "VLDI" s) :vldi) ((member 'fcond args) :fcond)))))

(defun la-vec-word (name &rest fields)
  "NAME's word with FIELDS (:vd 1 :imm 3 ...), the others 0"
  (apply #'isa-encode 'loongarch name
         (loop for (f) in (insn-fields (find-insn 'loongarch name))
               for key = (intern (symbol-name f) :keyword)
               collect key collect (getf fields key 0))))

(defun la-vec-table-print ()
  (dolist (row (la-vec-table)) (format t "~(~S~)~%" row)))

(defun la-vec-reg (cpu n)
  "the 256 bits of XR N"
  (logior (aref (loongarch-f cpu) n) (ash (aref (loongarch-vh cpu) n) 64) (ash (aref (loongarch-xh cpu) n) 128)))

(defun la-set-vec-reg (cpu n v)
  (setf (aref (loongarch-f cpu) n) (ldb (byte 64 0) v)
        (aref (loongarch-vh cpu) n) (ldb (byte 64 64) v)
        (aref (loongarch-xh cpu) n) (ldb (byte 128 128) v)))

(defun la-vec-run (word &key vregs gprs (fcsr 0))
  "a new machine after WORD, its registers first set from VREGS and GPRS, ((number value) ...)"
  (let ((cpu (make-loongarch)))
    (loop for (n v) in vregs do (la-set-vec-reg cpu n v))
    (loop for (n v) in gprs do (setf (aref (loongarch-r cpu) n) v))
    (setf (loongarch-fcsr cpu) fcsr)
    (la-exec cpu word)
    cpu))
