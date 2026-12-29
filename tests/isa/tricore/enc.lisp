;;;; enc.lisp - Infineon TriCore encoding/decoding round-trips against gen/opcodes.lisp & gen/csfr.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.tricore)

(defun check-eq (label got want)
  (unless (eql got want)
    (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun run-enc-tests ()
  ;; 1. The CSFRs of QEMU's target/tricore/csfr.h.inc (gen/csfr.lisp) and of the manual (manenc.lisp)
  (let ((csfrs (tc-csfrs)))
    (check-eq "csfr-count" (length csfrs) 156)
    (check-eq "csfr-pcxi"   (tc-csfr-offset 'pcxi)   #xFE00)
    (check-eq "csfr-pc"     (tc-csfr-offset 'pc)     #xFE08)
    (check-eq "csfr-syscon" (tc-csfr-offset 'syscon) #xFE14)
    (check-eq "csfr-cpu-id" (tc-csfr-offset 'cpu-id) #xFE18)
    (check-eq "csfr-fcx"    (tc-csfr-offset 'fcx)    #xFE38)
    (check-eq "csfr-lcx"    (tc-csfr-offset 'lcx)    #xFE3C))

  ;; 2. Round-trip every 16-bit and 32-bit encoding in gen/opcodes.lisp and manenc.lisp through tc162 decoders
  (let ((n16 0) (n32 0) (seen-idx16 nil) (seen-idx32 nil))
    (dolist (e (tc-encodings 16))
      (let* ((name (first e))
             (enc (second e)))
        (multiple-value-bind (mask match fields) (parse-encoding enc 16)
          (declare (ignore mask match))
          ;; Populate each field with a deterministic non-zero pattern (or 0 if width 0)
          (let ((args nil))
            (loop for f in fields
                  for k from 1
                  do (let ((fname (first f)) (width (third f)))
                       (setq args (append args (list (intern (symbol-name fname) :keyword)
                                                     (logand (+ k 3) (1- (ash 1 width))))))))
            (multiple-value-bind (word len) (apply #'tc-encode name args)
              (check-eq (format nil "len16-~A" name) len 2)
              (let ((idx (tc162-decode16 word)))
                (when (< idx 0)
                  (error "FAIL decode16 ~A: word #x~4,'0X returned ~D" name word idx))
                (pushnew idx seen-idx16)
                (incf n16)))))))
    (dolist (e (tc-encodings 32))
      (let* ((name (first e))
             (enc (second e)))
        (multiple-value-bind (mask match fields) (parse-encoding enc 32)
          (declare (ignore mask match))
          (let ((args nil))
            (loop for f in fields
                  for k from 1
                  do (let ((fname (first f)) (width (third f)))
                       (setq args (append args (list (intern (symbol-name fname) :keyword)
                                                     (logand (+ k 5) (1- (ash 1 width))))))))
            (multiple-value-bind (word len) (apply #'tc-encode name args)
              (check-eq (format nil "len32-~A" name) len 4)
              (let ((idx (tc162-decode32 word)))
                (when (< idx 0)
                  (error "FAIL decode32 ~A: word #x~8,'0X returned ~D" name word idx))
                (pushnew idx seen-idx32)
                (incf n32)))))))
    (check-eq "count16" n16 113)
    (check-eq "count32" n32 718)
    (check-eq "distinct16" (length seen-idx16) 113)
    (check-eq "distinct32" (length seen-idx32) 718)

    ;; 3. Spot-check canonical TriCore machine words against runtime encoders
    ;; 16-bit NOP: SR op1=#x00, op2=#x00, s1d=0 -> #x0000
    (check-eq "word-sr-nop" (tc-encode 'sr.nop :s1d 0) #x0000)
    (check-eq "rt-sr-nop"   (tc-enc/sr.nop 0) #x0000)
    ;; 16-bit RET: SR op1=#x00, op2=#x09, s1d=0 -> #x9000
    (check-eq "word-sr-ret" (tc-encode 'sr.ret :s1d 0) #x9000)
    (check-eq "rt-sr-ret"   (tc-enc/sr.ret 0) #x9000)
    ;; 16-bit MOV D[15], #0x2A (SC op1=#xDA, const8=#x2A) -> #x2ADA
    (check-eq "word-sc-mov" (tc-encode 'sc.mov :const8 #x2A) #x2ADA)
    (check-eq "rt-sc-mov"   (tc-enc/sc.mov #x2A) #x2ADA)
    ;; 32-bit NOP: SYS op1=#x0D, op2=#x00, s1d=0 -> #x0000000D
    (check-eq "word-sys-nop" (tc-encode 'sys.nop :s1d 0) #x0000000D)
    (check-eq "rt-sys-nop"   (tc-enc/sys.nop 0) #x0000000D)
    ;; 32-bit ADD D[3], D[1], D[2] (RR op1=#x0B, op2=#x00, d=3, s2=2, s1=1) -> #x3000210B
    (check-eq "word-rr-add" (tc-encode 'rr.add :d 3 :s2 2 :s1 1 :n 0) #x3000210B)

    ;; 4. Check illegal encoding returns -1
    (check-eq "illegal16" (tc162-decode16 #x000A) -1)
    (check-eq "illegal32" (tc162-decode32 #x00000021) -1)

    (format t "tricore_enc: ~D 16-bit + ~D 32-bit encodings + ~D CSFRs OK~%"
            n16 n32 (length (tc-csfrs)))))

(run-enc-tests)
