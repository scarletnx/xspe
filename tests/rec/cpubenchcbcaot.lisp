;;;; cpubenchcbcaot.lisp - emit standalone CBCEXE04 images for the 5 synthesized CBC workloads
;;;; so tests/rec/cpubench.cmake can benchmark cbcaot --march=native AOT (aot_warm).
;;;; Zero hardcoded opcodes: prologue and workloads are synthesized via cpubench.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun cb-write-le64 (s v)
    (dotimes (i 8)
      (write-byte (ldb (byte 8 (* 8 i)) v) s)))

  (defun cb-emit-cbcexe04 (path base code-words data-words &key (bss #x10000))
    "Write a valid native-mode CBCEXE04 image (flags=1) to PATH."
    (let* ((ncode (length code-words))
           (ndata (length data-words))
           (words (+ ncode ndata))
           (head 112)
           (symoff (+ head (* 8 words))))
      (with-open-file (s path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
        (cb-write-le64 s #x3430455845434243) ; magic "CBCEXE04"
        (cb-write-le64 s base)               ; base
        (cb-write-le64 s base)               ; entry
        (cb-write-le64 s words)              ; total 8-byte words
        (cb-write-le64 s 1)                  ; flags = 1 (native memory mode)
        (cb-write-le64 s 0)                  ; tls_size
        (cb-write-le64 s 0)                  ; tls_init
        (cb-write-le64 s 0)                  ; tls_init_size
        (cb-write-le64 s bss)                ; bss bytes
        (cb-write-le64 s 0)                  ; hosts
        (cb-write-le64 s 0)                  ; nhosts
        (cb-write-le64 s ncode)              ; ncode
        (cb-write-le64 s symoff)             ; symoff
        (cb-write-le64 s 0)                  ; nisy
        (dolist (w code-words) (cb-write-le64 s w))
        (dolist (w data-words) (cb-write-le64 s w))))))

(let* ((out-dir (or (cl::%setting "AOT_OUT") "."))
       (base #x10000)
       (d (cb-discover-isa 'isa.cbc::cbc :abi 'core::xcc))
       (syn (cb-synth-workloads 'isa.cbc::cbc :abi 'core::xcc))
       (regs (getf syn :regs))
       (r0 (nth 0 regs)) (r1 (nth 1 regs)) (r2 (nth 2 regs)) (r3 (nth 3 regs))
       (r4 (nth 4 regs)) (r5 (nth 5 regs)) (r6 (nth 6 regs)) (r7 (nth 7 regs))
       (warm 5000000))
  (flet ((emit-one (name body-words iters insns-per-iter &key target-offs fp-seeds)
           (let* ((pro-len 8)
                  (ncode (+ pro-len (length body-words)))
                  (data-addr (+ base (* 8 ncode)))
                  (body-base (+ base (* 8 pro-len)))
                  (pro (if fp-seeds
                           ;; Load 64-bit IEEE-754 double seeds from data-addr via discovered :ld-ptr
                           (list (cb-enc-mov-imm d r0 iters)
                                 (cb-enc-mov-imm d r1 data-addr)
                                 (cb-enc-mov-imm d r2 (+ data-addr #x10000))
                                 (cb-enc-mov-imm d r3 #x13579BDF)
                                 (cb-enc-ld-ptr d r4 r1 0)
                                 (cb-enc-ld-ptr d r5 r1 8)
                                 (cb-enc-ld-ptr d r6 r1 16)
                                 (cb-enc-ld-ptr d r7 r1 24))
                           (list (cb-enc-mov-imm d r0 iters)
                                 (cb-enc-mov-imm d r1 data-addr)
                                 (cb-enc-mov-imm d r2 (+ data-addr #x10000))
                                 (cb-enc-mov-imm d r3 #x13579BDF)
                                 (cb-enc-mov-imm d r4 #x2468ACE1)
                                 (cb-enc-mov-imm d r5 #x0F1E2D3C)
                                 (cb-enc-mov-imm d r6 #x55AA33CC)
                                 (cb-enc-mov-imm d r7 #x1E3779B9))))
                  (data-words (cond
                                (target-offs (mapcar (lambda (off) (+ body-base off)) target-offs))
                                (fp-seeds (list #x3FF0000000000000 #x3FF00068DB8BAC71
                                                #x3FEFFF2E48E8A71E #x3FF000D1B71758E2))
                                (t (list 0 0 0 0)))))
             (cb-emit-cbcexe04 (format nil "~A/aot_~A.cbc" out-dir name)
                               base (append pro body-words) data-words :bss #x40000)
             (format t "AOT_META,~A,~D~%" name (* iters insns-per-iter)))))
    (emit-one "alu"      (getf syn :alu)      warm 10)
    (emit-one "pc_const" (getf syn :pc-const) warm 11)
    (emit-one "mem_copy" (getf syn :mem-copy) 65536 6)
    (let ((ci (getf syn :call-ind)))
      (when ci (emit-one "call_ind" (car ci) (floor warm 5) 26 :target-offs (cdr ci))))
    (let ((fp (getf syn :vec-fp)))
      (when fp (emit-one "vec_fp" fp warm 10 :fp-seeds t)))))
