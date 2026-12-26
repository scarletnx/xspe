;;;; cpubenchcbcaot.lisp - emit standalone CBCEXE04 images for the 6 synthesized CBC workloads
;;;; so tests/rec/cpubench.cmake can benchmark cbcaot --march=native AOT (aot_warm) and verify
;;;; exact 64-bit final state checksum parity against verified JIT output (AOT_EXPECT_*).
;;;; Zero hardcoded opcodes: prologue, workloads, and checksum epilogue are synthesized via cpubench.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun cb-write-le64 (s v)
    (dotimes (i 8)
      (write-byte (ldb (byte 8 (* 8 i)) v) s)))

  (defun cb-emit-cbcexe04 (path base code-words data-words &key (bss #x20000))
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
       (halt-w (cb-enc-halt d))
       (warm 5000000))
  (labels ((parse-hex (s)
           (if (and s (> (length s) 0)) (parse-integer s :radix 16) nil))
         (build-verify-epilogue (data-addr kind expect-val)
           ;; Fold address-independent final state into r0, compare full 64-bit hash against
           ;; [data-addr + 32], exit 0 on exact match or 1 on mismatch (zero hardcoded opcodes).
           (if (null expect-val)
               (list halt-w)
               (cb-assemble d
                 (append
                   (list (list :word (cb-enc-rr d :xor-rr r0 r0 r3))
                         (list :word (cb-enc-rr d :xor-rr r0 r0 r4))
                         (list :word (cb-enc-rr d :xor-rr r0 r0 r5))
                         (list :word (cb-enc-rr d :xor-rr r0 r0 r7)))
                   (when (/= kind 2)
                     (list (list :word (cb-enc-rr d :xor-rr r0 r0 r2))))
                   (when (and (/= kind 2) (/= kind 3))
                     (list (list :word (cb-enc-rr d :xor-rr r0 r0 r6))))
                   (list (list :word (cb-enc-mov-imm d r1 data-addr)))
                   (when (= kind 2)
                     ;; Hash dst[0], dst[127], dst[255] written by mem_copy (dst starts at data-addr + #x100)
                     (list (list :word (cb-enc-add-ri d r2 r1 #x100))
                           (list :word (cb-enc-ld8 d r3 r2))
                           (list :word (cb-enc-rr d :xor-rr r0 r0 r3))
                           (list :word (cb-enc-add-ri d r2 r1 (+ #x100 127)))
                           (list :word (cb-enc-ld8 d r3 r2))
                           (list :word (cb-enc-rr d :xor-rr r0 r0 r3))
                           (list :word (cb-enc-add-ri d r2 r1 (+ #x100 255)))
                           (list :word (cb-enc-ld8 d r3 r2))
                           (list :word (cb-enc-rr d :xor-rr r0 r0 r3))))
                   (list (list :word (cb-enc-ld-ptr d r3 r1 32))
                         (list :word (cb-enc-rr d :xor-rr r0 r0 r3))
                         (list :br-nz r0 :bad)
                         ;; Write exit status to architectural reg 0 (read by tools/cbcaot/runtime-main.lisp)
                         (list :word (cb-enc-mov-imm d 0 0))
                         (list :word halt-w)
                         '(:label :bad)
                         (list :word (cb-enc-mov-imm d 0 1))
                         (list :word halt-w))))))
         (emit-one (name kind body-words iters insns-per-iter &key target-offs fp-seeds)
           (let* ((expect-val (parse-hex (cl::%setting (format nil "AOT_EXPECT_~A" name))))
                  (halt-pos (position halt-w body-words))
                  (pre-halt (if halt-pos (subseq body-words 0 halt-pos) body-words))
                  (post-halt (if halt-pos (subseq body-words (+ halt-pos 1)) nil))
                  (epil-len (length (build-verify-epilogue base kind expect-val)))
                  (use-skip (and target-offs (> epil-len 1)))
                  (pro-len (if (= kind 2) 16 8))
                  (body-len (+ (length pre-halt) (if use-skip 1 0) (length post-halt) epil-len))
                  (ncode (+ pro-len body-len))
                  (data-addr (+ base (* 8 ncode)))
                  (dst-addr (+ data-addr #x100))
                  (src-addr (+ data-addr #x10100))
                  (body-base (+ base (* 8 pro-len)))
                  (epil (build-verify-epilogue data-addr kind expect-val))
                  (pro (cond
                         (fp-seeds
                          (list (cb-enc-mov-imm d r0 iters)
                                (cb-enc-mov-imm d r1 data-addr)
                                (cb-enc-mov-imm d r2 #x01234567)
                                (cb-enc-mov-imm d r3 #x13579BDF)
                                (cb-enc-ld-ptr d r4 r1 0)
                                (cb-enc-ld-ptr d r5 r1 8)
                                (cb-enc-ld-ptr d r6 r1 16)
                                (cb-enc-ld-ptr d r7 r1 24)))
                         ((= kind 2)
                          ;; Seed src[i] = (i*37 + 0x5A) & 0xFF for i = 0..iters-1 (16 words total)
                          (append
                            (cb-assemble d
                              (list (list :word (cb-enc-mov-imm d r0 iters))
                                    (list :word (cb-enc-mov-imm d r2 src-addr))
                                    (list :word (cb-enc-mov-imm d r3 #x5A))
                                    '(:label :seed)
                                    (list :word (cb-enc-st8 d r3 r2))
                                    (list :word (cb-enc-add-ri d r2 r2 1))
                                    (list :word (cb-enc-add-ri d r3 r3 37))
                                    (list :word (cb-enc-sub-ri d r0 r0 1))
                                    (list :br-nz r0 :seed)))
                            (list (cb-enc-mov-imm d r0 iters)
                                  (cb-enc-mov-imm d r1 dst-addr)
                                  (cb-enc-mov-imm d r2 src-addr)
                                  (cb-enc-mov-imm d r3 #x13579BDF)
                                  (cb-enc-mov-imm d r4 #x2468ACE1)
                                  (cb-enc-mov-imm d r5 #x0F1E2D3C)
                                  (cb-enc-mov-imm d r6 #x55AA33CC)
                                  (cb-enc-mov-imm d r7 #x1E3779B9))))
                         (t
                          (list (cb-enc-mov-imm d r0 iters)
                                (cb-enc-mov-imm d r1 data-addr)
                                (cb-enc-mov-imm d r2 #x01234567)
                                (cb-enc-mov-imm d r3 #x13579BDF)
                                (cb-enc-mov-imm d r4 #x2468ACE1)
                                (cb-enc-mov-imm d r5 #x0F1E2D3C)
                                (cb-enc-mov-imm d r6 #x55AA33CC)
                                (cb-enc-mov-imm d r7 #x1E3779B9)))))
                  (final-body
                    (if use-skip
                        (append pre-halt (list (first (cb-enc-b-rel-words d 0 (+ 1 (length post-halt)))))
                                post-halt epil)
                        (append pre-halt epil post-halt)))
                  (data-words (append
                                (cond
                                  (target-offs (mapcar (lambda (off) (+ body-base off)) target-offs))
                                  (fp-seeds (list #x3FF0000000000000 #x3FF00068DB8BAC71
                                                  #x3FEFFF2E48E8A71E #x3FF000D1B71758E2))
                                  (t (list 0 0 0 0)))
                                (list (or expect-val 0)))))
             (assert (= (length pro) pro-len))
             (assert (= (+ (length pro) (length final-body)) ncode))
             (cb-emit-cbcexe04 (format nil "~A/aot_~A.cbc" out-dir name)
                               base (append pro final-body) data-words :bss #x40000)
             (format t "AOT_META,~A,~D~%" name (* iters insns-per-iter)))))
    (emit-one "alu"       0 (getf syn :alu)      warm 10)
    (emit-one "pc_const"  1 (getf syn :pc-const) warm 11)
    (emit-one "mem_copy"  2 (getf syn :mem-copy) 65536 6)
    (let ((ci (getf syn :call-ind)))
      (when ci (emit-one "call_ind" 3 (car ci) (floor warm 4) 26 :target-offs (cdr ci))))
    (let ((fp (getf syn :vec-fp)))
      (when fp (emit-one "vec_fp" 4 fp warm 10 :fp-seeds t)))
    (let ((hop (getf syn :block-hop)))
      (when hop (emit-one "block_hop" 5 hop warm 12)))))
