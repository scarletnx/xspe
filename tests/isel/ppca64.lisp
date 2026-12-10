;;;; The PPU onto A64 (src/isel/ppca64.lisp): which of its instructions have an A64 plan. The list is the A64
;;;; recompiler's native set (src/rec/ppca64.lisp); one leaving it is a tile or a front change that lost it.
(in-package :isel)
(let* ((ts (ppu-a64-search))
       (all (isa-insn-list 'isa.ppc::ppu))
       (with (sort (loop for x in ts when (cdr x) collect (string-downcase (symbol-name (car x)))) #'string<)))
  (format t "the PPU's instructions ~D, with an A64 plan ~D~%" (length all) (length with))
  (loop for rest on with by (lambda (l) (nthcdr 12 l))
        do (format t "~{~A~^ ~}~%" (subseq rest 0 (min 12 (length rest))))))
