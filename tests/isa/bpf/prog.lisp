;;;; prog.lisp - BPF checks [RFC9669] [PCAP105].
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.bpf)

(defvar *e* (make-ebpf))
(defvar *c* (make-cbpf))
(declaim (type ebpf *e*) (type cbpf *c*))

(defmacro method-slots (isa cpu &rest forms)
  (let ((words (loop for form in forms append (apply #'bpf-assemble isa form))))
    `(progn
       ,@(loop for v in words for i from 0 collect `(setf (aref (,(bpf-id isa 'code) ,cpu) ,i) ,v))
       (setf (,(bpf-id isa 'size) ,cpu) ,(length words)))))

(define-entry main "main" ()
  (host-wmem-reserve 39)
  (method-slots ebpf *e* (movi :dst 1 :imm 10) (addr :dst 0 :src 1)
                (subi :dst 1 :imm 1) (jnei :dst 1 :off -3) (exit))
  (host-write-dec (ebpf-run *e* 100))
  (host-write-string " ")
  (host-write-dec (ebpf-result *e*))
  (host-newline)
  ;; Fetch-add returns the old value. The next load reads the sum.
  (setf (ebpf-pc *e*) 0 (ebpf-exc *e*) 0)
  (method-slots ebpf *e* (movi :dst 1 :imm 5) (movi :dst 2 :imm #x2000)
                (stxdwi :dst 2 :imm 4) (afadd :dst 2 :src 1)
                (ldxdw :src 2) (addr :src 1) (exit))
  (host-write-dec (ebpf-run *e* 10))
  (host-write-string " ")
  (host-write-dec (ebpf-result *e*))
  (host-newline)
  (method-slots cbpf *c* (ld-h-abs :k 0) (jmp-jeq-k :k #x1234 :jf 1) (ret-k :k 42) (ret-k))
  (setf (cbpf-cap *c*) 2 (aref (cbpf-packet *c*) 0) #x12 (aref (cbpf-packet *c*) 1) #x34)
  (host-write-dec (cbpf-run *c* 10))
  (host-write-string " ")
  (host-write-dec (cbpf-result *c*))
  (host-newline))
