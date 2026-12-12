;;;; enc.lisp - Altera/Intel Nios II R1 & R2/CDX encoding/decoding round-trips.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nios2)

(defun check-eq (label got want)
  (unless (eql got want)
    (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun round-trip-set (rev bits decoder-fn)
  (let ((count 0) (seen nil))
    (dolist (e (nios2-encodings rev bits))
      (let* ((name (second e))
             (enc (third e)))
        (multiple-value-bind (mask match fields) (parse-encoding enc bits)
          (declare (ignore mask match))
          (let ((args nil))
            (loop for f in fields
                  for k from 1
                  do (let ((fname (first f)) (width (third f)))
                       (setq args (append args (list (intern (symbol-name fname) :keyword)
                                                     (logand (+ k 3) (1- (ash 1 width))))))))
            (multiple-value-bind (word len) (apply #'nios2-encode rev name args)
              (check-eq (format nil "len-~A-~A" rev name) len (/ bits 8))
              (let ((idx (funcall decoder-fn word)))
                (when (< idx 0)
                  (error "FAIL decode ~A ~A: word #x~X returned ~D" rev name word idx))
                (pushnew idx seen)
                (incf count)))))))
    (check-eq (format nil "distinct-~A-~D" rev bits) (length seen) count)
    count))

(defun run-enc-tests ()
  (let ((n-r1-32 (round-trip-set :r1 32 #'r1-decode32))
        (n-r2-32 (round-trip-set :r2 32 #'r2-decode32))
        (n-r2-16 (round-trip-set :r2 16 #'r2-decode16)))
    (check-eq "count-r1-32" n-r1-32 87)
    (check-eq "count-r2-total" (+ n-r2-32 n-r2-16) 139)

    ;; Spot-check canonical Nios II machine words against runtime encoders
    ;; R1 ADD r3, r1, r2: a=1 (bits 31..27), b=2 (26..22), c=3 (21..17), opx=0x31 (16..11), imm5=0, op=0x3A
    ;; = (1<<27)|(2<<22)|(3<<17)|(0x31<<11)|0x3A = #x0887883A
    (check-eq "r1-add-asm" (nios2-encode :r1 'add :a 1 :b 2 :c 3) #x0887883A)
    (check-eq "r1-add-rt"  (r1-enc/add 1 2 3) #x0887883A)
    ;; R1 RET: a=31, opx=5, op=0x3A -> #xF800283A
    (check-eq "r1-ret-asm" (nios2-encode :r1 'ret) #xF800283A)
    (check-eq "r1-ret-rt"  (r1-enc/ret) #xF800283A)
    ;; R2 ADD r3, r1, r2: opx=0x31 (31..26), imm5=0 (25..21), c=3 (20..16), b=2 (15..11), a=1 (10..6), op=0x20
    ;; = (0x31<<26)|(3<<16)|(2<<11)|(1<<6)|0x20 = #xC4031060
    (check-eq "r2-add-asm" (nios2-encode :r2 'add :a 1 :b 2 :c 3) #xC4031060)
    (check-eq "r2-add-rt"  (r2-enc/add 3 2 1) #xC4031060)
    ;; R2 RET: opx=5, a=31, op=0x20 -> #x140007E0
    (check-eq "r2-ret-asm" (nios2-encode :r2 'ret) #x140007E0)
    (check-eq "r2-ret-rt"  (r2-enc/ret) #x140007E0)
    ;; R2 CDX RET.N: op=0x09, x=14 -> #xE009
    (check-eq "r2-retn-asm" (nios2-encode :r2 'ret.n) #xE009)
    (check-eq "r2-retn-rt"  (r2-enc/ret.n) #xE009)

    ;; Check unallocated encodings decode to -1
    (check-eq "r1-illegal32" (r1-decode32 #x00000002) -1)
    (check-eq "r2-illegal32" (r2-decode32 #x0000000A) -1)
    (check-eq "r2-illegal16" (r2-decode16 #x0031) -1)

    (format t "nios2_enc: ~D R1 + ~D R2-32 + ~D R2-16 encodings OK~%"
            n-r1-32 n-r2-32 n-r2-16)))

(run-enc-tests)
