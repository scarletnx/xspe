;;;; flow.lisp - BPF jumps, calls and returns [RFC9669] section 4.3 [PCAP105].
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.bpf)

;; Each local call saves the return slot, R6..R9 and the caller's frame pointer.
(defun ebpf-call-local (cpu target)
  (declare (type ebpf cpu) (type u64 target))
  (with-isa (ebpf)
    (let* ((d (ebpf-depth cpu)) (p (* d 6)) (frames (ebpf-frames cpu)))
      (cond ((>= target (ebpf-size cpu)) (raise :bounds))
            ((>= d 64) (raise :depth))
            ((< (reg r 10) 512) (raise :bounds))
            (t (setf (aref frames p) (ebpf-npc cpu))
               (dotimes (i 5) (setf (aref frames (+ p 1 i)) (reg r (+ 6 i))))
               (setf (ebpf-depth cpu) (wrap 8 (1+ d)))
               (set-reg r 10 (wrap 64 (- (reg r 10) 512)))
               (branch-to target))))))

(defun ebpf-leave (cpu)
  (declare (type ebpf cpu))
  (with-isa (ebpf)
    (if (= (ebpf-depth cpu) 0)
        (progn (setf (ebpf-result cpu) (reg r 0)) (raise :exit))
        (let* ((d (1- (ebpf-depth cpu))) (p (* 6 d)) (frames (ebpf-frames cpu)))
          (dotimes (i 5) (set-reg r (+ 6 i) (aref frames (+ p 1 i))))
          (setf (ebpf-depth cpu) (wrap 8 d))
          (branch-to (aref frames p))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ebpf-jump (class op source)
    (let ((w (if (eq class :jmp32) 32 64)))
      (case op
        (:exit '(ebpf-leave cpu))
        (:call
         (if (eq source :x) '(ebpf-call-local cpu (reg r dst))
             '(case src
                (1 (ebpf-call-local cpu (wrap 64 (+ (ebpf-npc cpu) (sext 32 imm)))))
                ((0 2) (setf (ebpf-kind cpu) src (ebpf-request cpu) imm)
                 (if (= src 0) (raise :helper) (raise :btf)))
                (t (raise :illegal)))))
        (:ja `(branch-to (+ (ebpf-npc cpu) ,(if (= w 32) '(sext 32 imm) '(sext 16 off)))))
        (t (ebpf-operands w source
             `(when ,(bpf-test op w) (branch-to (+ (ebpf-npc cpu) (sext 16 off)))))))))

  (defun cbpf-effect (key)
    (destructuring-bind (class &optional op source) key
      (ecase class
        (:ret `(progn (setf (cbpf-result cpu) ,(if (eq op :a) '(reg a) 'k)) (raise :exit)))
        (:misc (ecase op (:tax '(set-reg x (reg a))) (:txa '(set-reg a (reg x)))))
        (:jmp (if (eq op :ja) '(branch-to (+ (cbpf-npc cpu) k))
                  `(let ((lhs (reg a)) (rhs ,(if (eq source :x) '(reg x) 'k)))
                     (branch-to (+ (cbpf-npc cpu) (if ,(bpf-test op 32) jt jf))))))
        (:alu (cbpf-alu op source))
        ((:ld :ldx :st :stx) (cbpf-memory class op source)))))

  (defun ebpf-effect (key)
    (destructuring-bind (class op mode &optional sub) key
      (ecase class
        ((:alu :alu64) (ebpf-alu class op mode sub))
        ((:jmp :jmp32) (ebpf-jump class op mode))
        ((:ldx :st :stx) (ebpf-memory class op mode sub))
        (:ld (if (eq mode :imm) '(ebpf-wide cpu dst src imm)
                 (bpf-packet 'ebpf op
                             (ecase mode (:abs 'imm) (:ind '(wrap 32 (+ imm (reg r src))))) :r0)))))))

(defmacro defbpf (isa name key pattern)
  `(definsn ,isa ,name ,pattern
     ,(if (eq isa 'cbpf) (cbpf-effect key)
          `(if (or (> dst 10) (> src 10)) (raise :illegal) ,(ebpf-effect key)))))
