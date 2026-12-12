;;;; enc.lisp - WebAssembly enc checks [WASM3] [WASMTH].
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.wasm)

(defun sample-field (k)
  (case k
    (:i32 -2147483648) (:i64 -9223372036854775808) (:blocktype -64) (:heaptype -18)
    (:memarg '(2 128 0)) (:labels '(2 128 0)) (:types '(-1)) (:catches '((0 2 0) (2 1)))
    (:lanes '(0 16 1 17 2 18 3 19 4 20 5 21 6 22 7 23))
    ((:castop :laneidx :reserved) 0) (t 129)))

(unless (= 566 (length *productions*)) (error "incomplete Wasm grammar"))
(loop for row in (reverse *productions*) for i from 0 do
  (let* ((args (mapcar #'sample-field (fourth row)))
         (bytes (apply #'wasm-assemble (car row) args)))
    (multiple-value-bind (name operands end word) (wasm-read bytes)
      (unless (and (equal name (car row)) (equal operands args) (= end (length bytes))
                   (= (wasm-decode word) i))
        (error "WebAssembly round trip ~S ~S ~S ~S" row bytes name operands)))))

;; Independent byte strings from the binary rules, including a non-minimal
;; u32 and the first relaxed SIMD opcode above the single-byte range.
(defun check-bytes (bytes name &rest args)
  (multiple-value-bind (actual operands end) (wasm-read bytes)
    (unless (and (equal name actual) (equal args operands) (= end (length bytes)))
      (error "unexpected binary production ~S ~S" actual operands))))
(check-bytes #(#x41 #x9b #xf1 #x59) "i32.const" -624485)
(check-bytes #(#x28 #x42 1 #x80 1) "i32.load" '(2 128 1))
(check-bytes #(#xfb #x1c) "ref.i31")
(check-bytes #(#xfd #x80 2) "i8x16.relaxed_swizzle")
(check-bytes #(#xfd #x80 #x82 0) "i8x16.relaxed_swizzle")
(check-bytes #(#xfe #x1e 2 0) "i32.atomic.rmw.add" '(2 0 0))
