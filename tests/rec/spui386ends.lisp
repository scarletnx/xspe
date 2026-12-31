;; Where the SPU's blocks end on IA-32 (src/rec/spui386.lisp, the PS3 on MS-DOS): every instruction
;; that writes npc, that writes the status (a stop, a halt: the run loop reads it after the block) or
;; that calls into the machine (a channel) ends its block, as on x86-64 (spux86.lisp); a stop or a
;; halt the block went past would run the next instructions of a stopped SPU.
(in-package :rec)

(let ((npc (getf (find-control 'isa.spu::spu) :npc))
      (status (core::exct-place (find-exceptions 'isa.spu::spu)))
      (isel::*pure-fns* (isel::guest-readers 'isa.spu::spu))
      (ends nil))
  (dolist (i (isa-insn-list 'isa.spu::spu))
    (when (spu-ends-block-p i)
      (let ((places (loop for p in (isel::guest-writes i (isel::guest-assumptions i))
                          when (and (consp (car p)) (eq (caar p) :place)) collect (second (car p)))))
        (push (format nil "~(~A~): ~{~A~^, ~}" (insn-name i)
                      (remove nil (list (and (member npc places :test #'equal) "npc")
                                        (and (member status places :test #'equal) "status")
                                        (and (spu-machine-call-p i) "a call into the machine"))))
              ends))))
  (format t "~D of ~D SPU instructions end a block on IA-32~%" (length ends) (length (isa-insn-list 'isa.spu::spu)))
  (dolist (e (sort ends #'string<)) (format t "  ~A~%" e)))

;; a guest's barrier (src/core/order.lisp), for each mask of pairs: a locked OR of 0 where a store and a later load stay in order
(dotimes (m 15)
  (setq *rec-pos* 0)
  (rec-emit-order (+ m 1))
  (format t "order ~D:~{ ~2,'0X~}~%" (+ m 1) (loop for p from 0 below *rec-pos* collect (aref *rec-code* p))))

;; IA-32 rec-emit-host-store: 8/16/32-bit stores emit bytes cleanly; 64-bit signals a clear error (exit status 3)
(let ((ok 1))
  (dolist (w '(8 16 32))
    (dolist (bs '(0 1))
      (setq *rec-pos* 0 core:*ref-exit-status* 0)
      (rec-emit-host-store 0 w 1 bs)
      (unless (and (> *rec-pos* 0) (= core:*ref-exit-status* 0)) (setq ok 0))))
  (dolist (bs '(0 1))
    (setq *rec-pos* 0 core:*ref-exit-status* 0)
    (rec-emit-host-store 0 64 1 bs)
    (unless (and (= *rec-pos* 0) (= core:*ref-exit-status* 3)) (setq ok 0)))
  (setq core:*ref-exit-status* 0)
  (unless (= ok 1) (error "IA-32 rec-emit-host-store check failed"))
  (format t "i386 rec-emit-host-store: 8/16/32 ok, 64 errors cleanly~%"))
