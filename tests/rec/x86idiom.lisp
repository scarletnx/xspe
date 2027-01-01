;;;; x86idiom.lisp - declarative emitidiom.lisp x86-64 tier and byte-exactness regression test.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies that unified src/rec/emitidiom.lisp derives SSE2 (0), AVX2 (1), and AVX-512 (2)
;;;; tiers, alias widths, guard rejections, and bit-exact x86-64 machine code across copy/fill,
;;;; loop instruction counts (1, 2, 4, 6, 8), and pre-increment modes.

(in-package :rec)

(defun x86id-fnv64 (n)
  (let ((h #xCBF29CE484222325))
    (dotimes (i n h)
      (setq h (ldb (byte 64 0) (* (logxor h (aref *rec-code* i)) #x100000001B3))))))

(defun x86id-has-seq (n seq)
  (let ((m (length seq)))
    (loop for i from 0 to (- n m)
          thereis (loop for j from 0 below m
                        for b in seq
                        always (= (aref *rec-code* (+ i j)) b)))))

(defun x86id-emit (feat op insns pre-d pre-s)
  (setq *rec-host-features* feat *rec-pos* 0 *rec-exit* 64
        *rec-chain* 1 *rec-aot* 0 *rec-gpr-bytes* 8 *rec-gpr-stride* 8
        *rec-gpr-base* 0 *rec-pc-at* 512 *rec-npc-at* 520 *rec-pc-bytes* 8
        *rec-idiom-ram-limit* #x10000000
        *jid-op* op *jid-dst* 0 *jid-src* 1 *jid-val* 1 *jid-cnt* 2 *jid-tmp* 3
        *jid-has-tmp* (if (= op +jid-copy+) 1 0) *jid-has-val* (if (= op +jid-fill+) 1 0)
        *jid-pre-dst* pre-d *jid-pre-src* pre-s *jid-flags-written* 0
        *jid-insns* insns *jid-loop-pc* #x1000 *jid-exit-pc* #x1030)
  (dotimes (g *rec-gprs-held*) (setf (aref *rec-alias* g) +no-reg+))
  (rec-jit-emit-idiom-fastpath))

(let* ((f-sse 0)
       (f-avx2 (logior (ash 1 (rec-x86-feature-bit :avx))
                       (ash 1 (rec-x86-feature-bit :avx2))))
       (f-avx512 (logior f-avx2
                         (ash 1 (rec-x86-feature-bit :avx512f))
                         (ash 1 (rec-x86-feature-bit :avx512bw))))
       (sysv-regs (and (= (rec-reg :membase) 9) (= (rec-reg :context) 10)))
       (cases
         `((,f-sse    0 32  ,+jid-copy+ 1 0 0 380 #xD42EB9596B773345)
           (,f-sse    0 32  ,+jid-copy+ 2 0 0 384 #x4E47A7B14A23587C)
           (,f-sse    0 32  ,+jid-copy+ 4 0 0 384 #xA5941D636949EDDD)
           (,f-sse    0 32  ,+jid-copy+ 6 0 0 396 #x8A7EFC719F9B9917)
           (,f-sse    0 32  ,+jid-copy+ 8 0 0 384 #x5C79DA50934DF3F4)
           (,f-sse    0 32  ,+jid-copy+ 6 1 1 404 #x45D5B250E57C8E25)
           (,f-sse    0 32  ,+jid-fill+ 1 0 0 322 #xCED15136CCCBC1DC)
           (,f-sse    0 32  ,+jid-fill+ 4 0 0 326 #x54418244F73C1678)
           (,f-sse    0 32  ,+jid-fill+ 5 1 0 342 #x9A9524E45E6A649E)
           (,f-avx2   1 64  ,+jid-copy+ 1 0 0 414 #xA4CB2DE667E2F67A)
           (,f-avx2   1 64  ,+jid-copy+ 2 0 0 418 #xE7E2A250EF6F3BBB)
           (,f-avx2   1 64  ,+jid-copy+ 4 0 0 418 #x4EC4CAD48E333BBA)
           (,f-avx2   1 64  ,+jid-copy+ 6 0 0 430 #x869A43642B43266C)
           (,f-avx2   1 64  ,+jid-copy+ 8 0 0 418 #x089E7819B776A7B3)
           (,f-avx2   1 64  ,+jid-copy+ 6 1 1 438 #x90A1ED12888F80CE)
           (,f-avx2   1 64  ,+jid-fill+ 1 0 0 340 #xA8AC6C7B764917C0)
           (,f-avx2   1 64  ,+jid-fill+ 4 0 0 344 #xB8327DA49A736E60)
           (,f-avx2   1 64  ,+jid-fill+ 5 1 0 360 #x3ABDFA81CE23206A)
           (,f-avx512 2 128 ,+jid-copy+ 1 0 0 478 #xBB90287CF5E93E49)
           (,f-avx512 2 128 ,+jid-copy+ 2 0 0 482 #x92BF7786812A1F44)
           (,f-avx512 2 128 ,+jid-copy+ 4 0 0 482 #xB46BB8ABB2A22475)
           (,f-avx512 2 128 ,+jid-copy+ 6 0 0 494 #x40A90AC26AEFA5E7)
           (,f-avx512 2 128 ,+jid-copy+ 8 0 0 482 #xF423E46B6713166C)
           (,f-avx512 2 128 ,+jid-copy+ 6 1 1 502 #x6A698AF95F300A99)
           (,f-avx512 2 128 ,+jid-fill+ 1 0 0 378 #x154D74ED22CD351C)
           (,f-avx512 2 128 ,+jid-fill+ 4 0 0 382 #xCEBAC62BC6ABB4D8)
           (,f-avx512 2 128 ,+jid-fill+ 5 1 0 398 #xFA223E5CE59A041A))))
  (dolist (c cases)
    (destructuring-bind (feat want-tier want-alias op insns pre-d pre-s want-len want-fnv) c
      (unless (x86id-emit feat op insns pre-d pre-s)
        (error "x86idiom: expected T for tier ~D op ~D insns ~D" want-tier op insns))
      (let ((got-tier (jid-host-tier))
            (got-alias (jid-alias-width (jid-host-tier))))
        (unless (and (= got-tier want-tier) (= got-alias want-alias))
          (error "x86idiom: tier/alias mismatch got=(~D ~D) want=(~D ~D)"
                 got-tier got-alias want-tier want-alias)))
      (let ((has-vzu (x86id-has-seq *rec-pos* '(#xC5 #xF8 #x77)))
            (has-evex (x86id-has-seq *rec-pos* '(#x62 #xD1 #xFE #x48))))
        (unless (eq has-vzu (>= want-tier 1))
          (error "x86idiom: vzeroupper mismatch tier=~D has=~A" want-tier has-vzu))
        (unless (eq has-evex (= want-tier 2))
          (error "x86idiom: EVEX ZMM store mismatch tier=~D has=~A" want-tier has-evex)))
      (when sysv-regs
        (let ((got-fnv (x86id-fnv64 *rec-pos*)))
          (unless (and (= *rec-pos* want-len) (= got-fnv want-fnv))
            (error "x86idiom: byte mismatch tier=~D op=~D insns=~D pre=(~D ~D) len=~D/~D fnv=#x~16,'0X/#x~16,'0X"
                   want-tier op insns pre-d pre-s *rec-pos* want-len got-fnv want-fnv))))))
  ;; Guard rejections must return NIL and emit 0 bytes
  (dolist (guard '((:chain 0) (:aot 1) (:op 0) (:ram 0)))
    (setq *rec-host-features* f-avx2 *rec-pos* 0 *rec-exit* 64
          *rec-chain* (if (eq (first guard) :chain) 0 1)
          *rec-aot* (if (eq (first guard) :aot) 1 0)
          *rec-idiom-ram-limit* (if (eq (first guard) :ram) 0 #x10000000)
          *jid-op* (if (eq (first guard) :op) +jid-none+ +jid-copy+)
          *jid-flags-written* 0)
    (when (or (rec-jit-emit-idiom-fastpath) (/= *rec-pos* 0))
      (error "x86idiom: guard ~S should reject with 0 bytes, got pos=~D" guard *rec-pos*)))
  ;; Peel-1 path allows *jid-flags-written* = 1 (scalar tail sets final flags)
  (setq *rec-host-features* f-avx2 *rec-pos* 0 *rec-exit* 64
        *rec-chain* 1 *rec-aot* 0 *rec-idiom-ram-limit* #x10000000
        *jid-op* +jid-copy+ *jid-flags-written* 1)
  (unless (and (rec-jit-emit-idiom-fastpath) (> *rec-pos* 0))
    (error "x86idiom: flags-written=1 peel-1 should emit >0 bytes, got pos=~D" *rec-pos*))
  ;; Pre-loop plain-memory check emission (#5514): non-zero *rec-idiom-check-addr* emits CALL RAX guard
  (dolist (op (list +jid-copy+ +jid-fill+))
    (setq *rec-idiom-check-addr* 0)
    (unless (x86id-emit f-avx2 op 4 0 0)
      (error "x86idiom: baseline emit failed op=~D" op))
    (let ((base-len *rec-pos*))
      (setq *rec-idiom-check-addr* #x112233445566)
      (unless (x86id-emit f-avx2 op 4 0 0)
        (error "x86idiom: plain-check emit failed op=~D" op))
      (setq *rec-idiom-check-addr* 0)
      (unless (and (> *rec-pos* base-len)
                   (x86id-has-seq *rec-pos* '(#x48 #xB8 #x66 #x55 #x44 #x33 #x22 #x11 #x00 #x00))
                   (x86id-has-seq *rec-pos* '(#xFF #xD0)))
        (error "x86idiom: plain-check call missing op=~D len=~D base=~D" op *rec-pos* base-len))))
  (format t "rec_x86_idiom: ~D tier/mode cases + 4 guard + 1 flags-peel checks PASS~%" (length cases)))
