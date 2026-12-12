;;;; memory.lisp - BPF memory, atomic accesses and packet loads [RFC9669] section 5 [PCAP105].
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.bpf)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun bpf-width (kind)
    (ecase kind (:b 8) (:h 16) (:w 32) (:dw 64)))

  ;; Packet offsets refer to captured bytes. LEN reports the original
  ;; length on the wire. Multi-byte packet fields use network order.
  (defun bpf-packet (isa kind offset target)
    (let* ((n (floor (bpf-width kind) 8))
           (packet (bpf-id isa 'packet)) (cap (bpf-id isa 'cap))
           (value `(logior ,@(loop for i below n
                                   collect `(ash (aref (,packet cpu) (+ pos ,i)) ,(* 8 (- n 1 i)))))))
      `(let ((pos ,offset))
         (if (or (> pos ,(- 65536 n)) (> (+ pos ,n) (,cap cpu)))
             (progn (setf (,(bpf-id isa 'result) cpu) 0) (raise :reject))
             ,(ecase target
                (:a `(set-reg a (wrap 32 ,value)))
                (:x `(set-reg x (wrap 32 (ash (logand ,value 15) 2))))
                (:r0 `(set-reg r 0 (wrap 64 ,value))))))))

  (defun cbpf-memory (class kind mode)
    (let ((file (if (member class '(:ldx :stx)) 'x 'a)))
      (cond ((or (member class '(:st :stx)) (eq kind :mem))
             `(if (>= k 16) (raise :bounds)
                  ,(if (eq kind :mem) `(set-reg ,file (reg m k)) `(set-reg m k (reg ,file)))))
            ((eq kind :imm) `(set-reg ,file k))
            ((eq mode :len) `(set-reg ,file (cbpf-wire cpu)))
            ((eq kind :msh) (bpf-packet 'cbpf :b 'k :x))
            (t (bpf-packet 'cbpf kind (ecase mode (:abs 'k) (:ind '(+ (wrap 64 k) (reg x)))) :a)))))

  (defun ebpf-atomic (w mode)
    (let* ((op (ecase mode ((:aadd :afadd) :add) ((:aand :afand) :and)
                      ((:aor :afor) :or) ((:axor :afxor) :xor) (:axchg :swap) (:acmp :cas)))
           (expr `(rmw-mem ,w addr ,op (reg r src) ,@(when (eq op :cas) '(:cmp (reg r 0))))))
      `(if (/= 0 (logand addr ,(1- (floor w 8)))) (raise :alignment)
           ,(cond ((eq op :cas) `(set-reg r 0 (wrap 64 ,expr)))
                  ((member mode '(:afadd :afand :afor :afxor :axchg))
                   `(set-reg r src (wrap 64 ,expr)))
                  (t expr)))))

  (defun ebpf-memory (class kind mode atomic)
    (let* ((w (bpf-width kind)) (load (eq class :ldx))
           (read `(mem ,w addr)))
      `(let ((addr (wrap 64 (+ (reg r ,(if load 'src 'dst)) (sext 16 off)))))
         (if (> addr ,(- (ash 1 39) (floor w 8))) (raise :bounds)
             ,(cond (load `(set-reg r dst (wrap 64 ,(if (eq mode :smem) `(sext ,w ,read) read))))
                    ((eq mode :atomic) (ebpf-atomic w atomic))
                    (t `(set-mem ,w addr (wrap ,w ,(if (eq class :st) '(sext 32 imm) '(reg r src)))))))))))

;; The second slot of a wide load contributes its high immediate only.
;; The embedding resolves map handles, values and platform variables.
(defun ebpf-wide (cpu dst src imm)
  (declare (type ebpf cpu) (type u8 dst src) (type u32 imm))
  (with-isa (ebpf)
    (let ((p (ebpf-npc cpu)))
      (if (or (>= p (ebpf-size cpu)) (>= p 8192)) (raise :truncated)
          (let* ((next (aref (ebpf-code cpu) p)) (high (wrap 32 (ash next -32))))
            (cond ((or (/= (wrap 32 next) 0) (> src 6)) (raise :illegal))
                  (t (branch-to (1+ p))
                     (case src
                       (0 (set-reg r dst (wrap 64 (logior imm (ash high 32)))))
                       (4 (set-reg r dst (wrap 64 (+ p (sext 32 imm)))))
                       (t (setf (ebpf-request cpu) imm (ebpf-kind cpu) src (ebpf-extra cpu) high)
                          (raise :relocation))))))))))
