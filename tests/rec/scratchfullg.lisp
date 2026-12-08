;; The same for the general scratch registers (src/rec/emit.lisp, rec-temp): every one held, then one more
(in-package :rec)

(setq *rec-pos* 0 *rec-insn-pc* #x5678)
(rec-begin-insn)
(let ((held nil))
  (dotimes (i +rec-nscratch+) (push (rec-temp) held))
  (format t "held: ~D general temporaries~%" (length held))
  (let ((r (rec-temp)))
    (format t "NOT STOPPED: one more is register ~D~:[~;, which is still held~]~%" r (member r held))))
