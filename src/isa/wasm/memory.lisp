;;;; memory.lisp - little-endian accesses, bulk memory and atomic effects [WASM3] [WASMTH].
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Before 3.0 an instance has one memory, of 32-bit addresses: its index is the constant 0 and its address type
;;;; is not read. The state holds +WASM-MEMORIES+; one past them is an instance exit.

(in-package :isa.wasm)

(defmacro memory-address (m value)
  "the operand VALUE as an address of memory M"
  `(feature-case (:wasm30 (if (logbitp 0 (aref (wasm-mem-type cpu) ,m)) (wrap 64 ,value) (wrap 32 ,value)))
                 (t (wrap 32 ,value))))

(defmacro with-memory ((m index &optional (other '(raise :instance))) &body body)
  "BODY with M the memory of INDEX, or OTHER when the state does not hold it"
  (if (wasm-has :wasm30)
      `(let ((,m ,index)) (if (>= ,m +wasm-memories+) ,other (progn ,@body)))
      `(let ((,m 0)) ,@body)))

(defmacro memory-end (m) `(aref (wasm-bytes cpu) ,m))

(defun wasm-bulk (cpu dm dst sm src count kind)
  "COUNT bytes to DST of memory DM: SRC's low byte (KIND 0), those at SRC of memory SM (1) or of the data segment (2)"
  (declare (type wasm cpu) (type u32 dm sm) (type u64 dst src count) (type u8 kind))
  (with-isa (wasm)
    (if (or (> dst (memory-end dm))
            (> count (- (memory-end dm) dst))
            (and (= kind 1) (or (> src (memory-end sm)) (> count (- (memory-end sm) src))))
            (and (= kind 2) (or (> src (wasm-data-size cpu)) (> count (- (wasm-data-size cpu) src)))))
        (raise :bound)
        (let ((to (wrap 32 (+ (aref (wasm-mem-base cpu) dm) dst)))
              (from (wrap 32 (+ (if (= kind 2) (wasm-data-base cpu) (aref (wasm-mem-base cpu) sm)) src)))
              (i 0))
          (declare (type u32 to from) (type u64 i))
          (loop while (< i count) do
            (let ((j (if (and (= kind 1) (> dst src)) (- count 1 i) i)))
              (declare (type u64 j))
              (set-mem 8 (wrap 32 (+ to j)) (if (= kind 0) (wrap 8 src) (mem 8 (wrap 32 (+ from j))))))
            (setq i (1+ i)))))))

(defun wasm-grow (cpu m delta)
  "memory M grown by DELTA pages, those zero -> its pages before, all ones when it cannot"
  (declare (type wasm cpu) (type u32 m) (type u64 delta))
  (with-isa (wasm)
    (let* ((old (wrap 32 (ash (memory-end m) -16))) (cap (min (aref (wasm-limit cpu) m) 65536)))
      (declare (type u32 old cap))
      (if (or (> old cap) (> delta (- cap old))) (memory-address m #xffffffffffffffff)
          (let ((rem (wrap 32 delta)) (at (wrap 32 (+ (aref (wasm-mem-base cpu) m) (ash old 16)))))
            (declare (type u32 rem at))
            (loop while (> rem 0) do
              (let ((chunk (min rem 32768)))
                (declare (type u32 chunk))
                (host-mem-zero at (wrap 32 (ash chunk 16)))
                (setq at (wrap 32 (+ at (ash chunk 16))) rem (- rem chunk))))
            (setf (memory-end m) (ash (+ old delta) 16))
            old)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; The memory is at its MEM-BASE in guest memory. Check the full sum
  ;; before truncating the address. Only atomics require natural alignment
  ;; (MEM-BASE is 64 KiB aligned).
  (defun wasm-access (bits atomic vars writep expr)
    (let ((size (floor bits 8)))
      `(effect ,vars ,@(when writep '(:void))
         (with-memory (m (reg idx) (trap-value :instance))
           (let* ((base (memory-address m a)) (off (wrap 64 (reg imm))) (end (memory-end m))
                  (p (wrap 32 (+ (aref (wasm-mem-base cpu) m) base off))))
             (cond ((or (< end ,size) (> base (- end ,size)) (> off (- (- end ,size) base))) (trap-value :bound))
                   ,@(when atomic `(((/= (logand p ,(1- size)) 0) (trap-value :alignment))))
                   (t ,expr)))))))

  (defun wasm-atomic (key)
    (when (eq (third key) :fence)
      (return-from wasm-atomic '(setf (wasm-epoch cpu) (wrap 32 (1+ (wasm-epoch cpu))))))
    (let* ((op (fourth key)) (name (symbol-name op)) (start (position-if #'digit-char-p name))
           (w (cond (start (parse-integer name :start start :junk-allowed t))
                    ((eq op :notify) 32) (t (wasm-width (second key)))))
           (rmw (fifth key)) (cmp (member rmw '(:cmpxchg :cmpxchg_u)))
           (read `(mem ,w p)))
      (cond
        (rmw
         (wasm-access w t (if cmp '(a b c) '(a b)) nil
           `(let ((old ,read) (v (wrap ,w b)))
              ,(if cmp
                   `(when (= old v) (set-mem ,w p (wrap ,w c)))
                   `(set-mem ,w p (wrap ,w ,(ecase rmw
                                            ((:add :add_u) '(+ old v)) ((:sub :sub_u) '(- old v))
                                            ((:and :and_u) '(logand old v)) ((:or :or_u) '(logior old v))
                                            ((:xor :xor_u) '(logxor old v)) ((:xchg :xchg_u) 'v)))))
              old)))
        ((eq op :notify) (wasm-access w t '(a b) nil 0))
        ((member op '(:wait32 :wait64))
         (wasm-access w t '(a b c) nil
           `(cond ((not (logbitp 1 (aref (wasm-mem-type cpu) m))) (trap-value :unshared))
                  ((/= ,read (wrap ,w b)) 1) ((= c 0) 2) (t (trap-value :wait)))))
        ((eql 0 (search "STORE" name)) (wasm-access w t '(a b) t `(set-mem ,w p (wrap ,w b))))
        ((eql 0 (search "LOAD" name)) (wasm-access w t '(a) nil read))
        (t (error "unknown atomic ~S" key)))))

  (defun wasm-memory (key)
    (let* ((op (first key)) (ty (second key)) (mode (third key))
           (width (wasm-width ty))
           (w (cond ((null mode) width) ((eq mode :shape) 64)
                    (t (parse-integer (symbol-name (if (member mode '(:splat :zero)) (fourth key) mode))))))
           (read `(mem ,w p)))
      (ecase op
        ((:store :vstore :vstore_lane)
         (wasm-access w nil '(a b) t
           (if (eq op :vstore_lane) `(set-mem ,w p (lane-le ,w b (reg lane-id))) `(set-mem ,w p (wrap ,w b)))))
        (:vload_lane (wasm-access w nil '(a b) nil `(set-lane-le ,w b (reg lane-id) ,read)))
        ((:load :vload)
         (wasm-access w nil '(a) nil
           (cond ((eq mode :splat) `(let ((v ,read)) (vlanes-le ,w ,(floor 128 w) (i) v)))
                 ((eq mode :shape)
                  (let ((sw (parse-integer (symbol-name (fourth key)))))
                    `(let ((v ,read))
                       (vlanes-le ,(* 2 sw) ,(floor 64 sw) (i)
                         ,(if (member :s key) `(sext ,sw (lane-le ,sw v i)) `(lane-le ,sw v i))))))
                 ((member :s key) `(wrap ,width (sext ,w ,read)))
                 (t read))))))))
