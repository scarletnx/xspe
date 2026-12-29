;;;; audio.lisp - NDS32 audio extension (v3a model): decoded, and refused by name.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nds32)

(let ((ok t) (cpu (make-nds32)) (rows (nds-extension-encodings :audio)))
  (flet ((check (label got want)
           (unless (eql got want)
             (setq ok nil)
             (format t "FAIL ~A: got ~S want ~S~%" label got want))))
    (check "audio encodings" (length rows) 129)
    (check "v3a instructions" (length (nds-model-encodings)) 515)
    (dolist (e rows)
      (let ((i (find (first e) (isa-insn-list 'nds32) :key #'insn-name)))
        (cond ((null i) (check (first e) :missing :defined))
              (t (nds-emit32 #x1000 (insn-match i))
                 (setf (nds32-pc cpu) #x1000 (nds32-exc cpu) +exc-none+)
                 (nds-step cpu)
                 (check (first e) (nds32-exc cpu) +exc-refused+)
                 (check (list (first e) :pc) (nds32-pc cpu) #x1000)))))
    ;; MSC_CFG.AUDIO is bits 8:7 ([LINUX-NDS32])
    (check "msc_cfg.audio" (ldb (byte 2 7) (nds-sr-read cpu +sr-msc-cfg+)) 1))
  (format t "~A (129 NDS32 audio encodings refused by name)~%" (if ok "PASS" "FAIL"))
  (unless ok (error "nds32_audio failed")))
