;;;; alu.lisp - BPF integer operations and comparisons [RFC9669] section 4 [PCAP105].
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.bpf)

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; Operands lhs and rhs are unsigned bit patterns of the operation width.
  (defun bpf-math (op w mode classic)
    (let ((signed (eq mode :sdivmod))
          (shift (if classic 'rhs `(logand rhs ,(1- w)))))
      (ecase op
        (:add '(+ lhs rhs)) (:sub '(- lhs rhs)) (:mul '(* lhs rhs))
        (:or '(logior lhs rhs)) (:and '(logand lhs rhs)) (:xor '(logxor lhs rhs))
        (:neg '(- lhs))
        (:mov (ecase mode ((nil) 'rhs) (:movs8 '(sext 8 rhs)) (:movs16 '(sext 16 rhs))
                     (:movs32 '(sext 32 rhs))))
        ((:lsh :rsh :arsh)
         (let ((expr (ecase op (:lsh `(ash lhs ,shift)) (:rsh `(ash lhs (- ,shift)))
                            (:arsh `(ash (sext ,w lhs) (- ,shift))))))
           (if classic `(if (>= rhs 32) 0 ,expr) expr)))
        ((:div :mod)
         `(cond ((= rhs 0) ,(if (eq op :div) 0 'lhs))
                ,@(when signed
                    `(((and (= lhs ,(ash 1 (1- w))) (= rhs ,(ones w))) ,(if (eq op :div) 'lhs 0))))
                (t (,(if (eq op :div) 'truncate 'rem)
                    ,(if signed `(sext ,w lhs) 'lhs) ,(if signed `(sext ,w rhs) 'rhs))))))))

  (defun bpf-test (op w)
    (ecase op
      (:jeq '(= lhs rhs)) (:jne '(/= lhs rhs)) (:jset '(/= (logand lhs rhs) 0))
      (:jlt '(< lhs rhs)) (:jle '(<= lhs rhs)) (:jgt '(> lhs rhs)) (:jge '(>= lhs rhs))
      ((:jslt :jsle :jsgt :jsge)
       `(,(ecase op (:jslt '<) (:jsle '<=) (:jsgt '>) (:jsge '>=)) (sext ,w lhs) (sext ,w rhs)))))

  (defun ebpf-operands (w source body)
    `(let ((lhs (wrap ,w (reg r dst)))
           (rhs (wrap ,w ,(if (eq source :x) '(reg r src) '(sext 32 imm)))))
       ,body))

  (defun ebpf-alu (class op source mode)
    (if (eq op :end)
        (let ((w (ecase mode ((:end16 :bswap16) 16) ((:end32 :bswap32) 32) ((:end64 :bswap64) 64))))
          `(set-reg r dst (wrap 64 ,(if (and (eq class :alu) (eq source :k))
                                        `(wrap ,w (reg r dst)) `(bswap ,w (reg r dst))))))
        (let ((w (if (eq class :alu64) 64 32)))
          (ebpf-operands w source `(set-reg r dst (wrap 64 (wrap ,w ,(bpf-math op w mode nil))))))))

  (defun cbpf-alu (op source)
    (let ((expr `(set-reg a (wrap 32 ,(bpf-math op 32 nil t)))))
      `(let ((lhs (reg a)) (rhs ,(if (eq source :x) '(reg x) 'k)))
         ,(if (member op '(:div :mod))
              `(if (= rhs 0) (progn (setf (cbpf-result cpu) 0) (raise :reject)) ,expr) expr)))))
