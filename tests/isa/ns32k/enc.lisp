;;;; enc.lisp - NS32000 decode / encode round-trip and model-gating checks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ns32k)

(defun header-word (bytes)
  (let ((b0 (or (first bytes) 0))
        (b1 (or (second bytes) 0))
        (b2 (or (third bytes) 0)))
    (logior b0 (ash b1 8) (ash b2 16))))

(defun decoded-name (m w)
  (let ((k (funcall (mfn m "DECODE") w)))
    (if (< k 0) nil (insn-name (nth k (isa-insn-list (ns32k-model-isa m)))))))

;; Verify every generated encoding decodes back to itself on every model that owns it,
;; and that NS32532-only encodings decode as NIL on NS32032.
(dolist (m (ns32k-models))
  (let ((encs (ns32k-encodings m))
        (ok 0))
    (dolist (e encs)
      (let* ((bs (ns32k-enc-header (ne-name e) :g1 3 :g2 5 :q 2 :preg 8 :mreg 9 :reg 4 :opt 3 :cfg 5))
             (w (header-word bs))
             (got (decoded-name m w)))
        (when (eq got (ne-name e)) (incf ok))))
    (want m "all-encodings-roundtrip" ok (length encs))))

;; Verify NS32532-only opcodes are absent on NS32032 and present on NS32532
(dolist (nm '(cinv dotf dotl logbf logbl polyf polyl scalbf scalbl))
  (let ((w (header-word (ns32k-enc-header nm :g1 1 :g2 2 :opt 3))))
    (want :ns32032 (format nil "absent-~(~A~)" nm) (if (decoded-name :ns32032 w) 1 0) 0)
    (want :ns32532 (format nil "present-~(~A~)" nm) (if (eq (decoded-name :ns32532 w) nm) 1 0) 1)))

;; Verify illegal opcode byte #xFF decodes as NIL on both models
(dolist (m (ns32k-models))
  (want m "illegal-0xff" (if (decoded-name m #x0000FF) 1 0) 0))

(summary)
