;; Every XMM temporary held, as by a plan whose count of its needs fell short, then one more asked for
;; (src/rec/vec.lisp, rec-vtemp): the run must stop and say the instruction and the map's count, never hand
;; out a register still held, whose value the next form would overwrite.
(in-package :rec)

(setq *rec-pos* 0 *rec-insn-pc* #x1234)
(rec-begin-insn)
(rec-vec-begin)
(let ((held nil))
  (dotimes (i +rec-nvscratch+) (push (rec-vtemp) held))
  (format t "held: ~D XMM temporaries~%" (length held))
  (let ((r (rec-vtemp)))
    (format t "NOT STOPPED: one more is xmm~D~:[~;, which is still held~]~%" r (member r held))))
