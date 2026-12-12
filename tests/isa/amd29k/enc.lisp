;;;; enc.lisp - Am29000/Am29050 decode / encode round-trip and model-gating checks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.amd29k)

(defun decoded-name (m w)
  (let ((k (funcall (mfn m "DECODE") w)))
    (if (< k 0) nil (insn-name (nth k (isa-insn-list (amd29k-model-isa m)))))))

;; Verify every generated encoding decodes back to itself on every model that owns it
(dolist (m (amd29k-models))
  (let ((encs (a29k-encodings m))
        (ok 0))
    (dolist (e encs)
      (let* ((w (a29k-enc (ae-name e) :rc 96 :ra 97 :rb 98 :imm 5 :imm16 #x1234
                          :vn #x40 :sa 132 :ce 0 :ctl 1 :id 2 :ui 0 :rnd 0 :fd 2 :fs 1 :func 1 :acn 2))
             (got (decoded-name m w)))
        (when (eq got (ae-name e)) (incf ok))))
    (want m "all-encodings-roundtrip" ok (length encs))))

;; Verify Am29050-only opcodes are absent on Am29000 and present on Am29050
(dolist (nm '(consthz orn orn.i iretinv multm multmu class sqrt fdmul fmac dmac fmsm dmsm mfacc mtacc))
  (let ((w (a29k-enc nm :rc 96 :ra 97 :rb 98 :imm 7 :imm16 #x1234 :fd 1 :fs 1 :func 0 :acn 1)))
    (want :am29000 (format nil "absent-~(~A~)" nm) (if (decoded-name :am29000 w) 1 0) 0)
    (want :am29050 (format nil "present-~(~A~)" nm) (if (eq (decoded-name :am29050 w) nm) 1 0) 1)))

;; Verify nop (#x70400101) decodes as aseq and illegal opcode #xFF000000 decodes as NIL
(dolist (m (amd29k-models))
  (want m "nop-as-aseq" (if (eq (decoded-name m #x70400101) 'aseq) 1 0) 1)
  (want m "illegal-0xff" (if (decoded-name m #xFF000000) 1 0) 0))

(summary)
