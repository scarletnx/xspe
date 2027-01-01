;;;; main.lisp - SUBLEQ as a program: load number files, run them, the output to the console.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The machine of XSPE_MACHINE=subleq: kit [options] IMAGE [-- FILES...].
;;;; IMAGE and FILES are programs in [SQRUN]'s form, decimal numbers (a minus
;;;; sign allowed; taken mod 2^64, then to the word) separated by anything else, loaded one after another from
;;;; cell 0, as "sqrun si hw3" loads the self-interpreter and then the program
;;;; it runs ([MZSQ]). The CPU is the build's first model of
;;;; XSPE_SUBLEQ_MODELS (src/isa/subleq/model.lisp), from pc 0, the cells not
;;;; loaded zero. Its output (the model's I/O convention) is the console's;
;;;; its input is the bytes of --input FILE, then the end of the input (-1),
;;;; or at once the end without --input (the platform reads its files with
;;;; pread, which a pipe does not take: standard input is not a source yet).
;;;;
;;;; The run ends when the program halts (a jump to a negative address): the
;;;; exit status is 0. An address error stops it as a fault, said with the pc
;;;; and the address. A "frame" is a slice of +SLICE+ instructions, for the
;;;; watchdog and --frames. No display: it runs as with --no-gpu.
;;;;
;;;; The idioms of src/isa/subleq/idiom.lisp (an add, a move, a product
;;;; loop ...) are done in one go where they apply, with the same results and
;;;; the same instruction count; --no-idioms steps every instruction.

(defpackage :sys.subleq.main
  (:use :cl :core :lib :isa.subleq :run))

(in-package :sys.subleq.main)

(declaim (type u32 *opt-more* *opt-input* *opt-no-idioms* *opt-cells*))
(defparameter *opt-cells* arg-none)
(defparameter *opt-more* arg-none)
(defparameter *opt-input* arg-none)
(defparameter *opt-no-idioms* 0)

(define-machine-options "IMAGE: a program, numbers separated by spaces ([SQRUN]'s form)"
  (:flag "--no-idioms" *opt-no-idioms* "step every instruction: no idiom (src/isa/subleq/idiom.lisp) done in one go")
  (:number "--cells" *opt-cells* "ADDR" "at the end: the 64 cells from ADDR, as signed numbers (default: none)")
  (:path "--input" *opt-input* "FILE" "the program's input: FILE's bytes, then the end of the input (default: none)")
  (:rest "--" *opt-more* "FILES" "more programs, loaded after IMAGE (\"kit si -- hw3\": the self-interpreter runs hw3)"))

(defconstant +stage+ #x1000)              ; a path
(defconstant +stage-room+ #xF000)
(defconstant +text+ #x01000000)           ; a file's bytes, below the cells (+sq-base+)
(defconstant +text-room+ #x0F000000)
(defconstant +slice+ 1000000)

;; the build's model: the first of XSPE_SUBLEQ_MODELS
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun model () (first (subleq-models)))
  (defun model-fn (suffix) (subleq-sym (model) suffix)))

(defmacro cpu-run (cpu n)
  `(if (= *opt-no-idioms* 1) (,(model-fn 'run) ,cpu ,n) (,(model-fn 'run-idioms) ,cpu ,n)))
(defmacro word-bits () (subleq-model-value (model) :word))
(defmacro mem-words () (subleq-model-value (model) :mem-words))
(defmacro set-cell (a v) `(subleq-set-word ,(subleq-model-value (model) :word) ,a (wrap (word-bits) ,v)))
(defmacro get-cell (a) `(subleq-word ,(subleq-model-value (model) :word) ,a))

(defvar *cpu* (make-subleq))
(declaim (type subleq *cpu*) (type u64 *sq-insns* *sq-slices* *sq-loaded* *in-at* *in-size*)
         (type s32 *in-handle*))
(defparameter *sq-insns* 0)
(defparameter *sq-slices* 0)
(defparameter *sq-loaded* 0)              ; the cells the files gave
(defparameter *in-handle* -1)
(defparameter *in-at* 0)
(defparameter *in-size* 0)

(define-state :packages (:sys.subleq.main))

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3) *opt-no-gpu* 1))

;; the virtual clock: 1000 instructions a microsecond (a nominal rate: SUBLEQ has no timing)
(define-machine-counters :frames *sq-slices* :insns *sq-insns* :clock (floor *sq-insns* 1000)
                         :loaded ((apply-options)))
(defun machine-peek (address) (declare (type u32 address)) (wrap 32 (get-cell address)))

;;; ---- I/O: the model's calls (src/isa/subleq/state.lisp) ---------------------------------

(defun subleq-output (cpu v)
  (declare (type subleq cpu) (type (unsigned-byte 8) v) (ignore cpu))
  (host-write-char v)
  nil)

(defun subleq-input (cpu)
  (declare (type subleq cpu) (ignore cpu))
  (if (or (< *in-handle* 0) (>= *in-at* *in-size*))
      (the (signed-byte 32) -1)
      (progn
        (host-file-read (wrap 32 *in-handle*) *in-at* +stage+ 1)
        (setq *in-at* (+ *in-at* 1))
        (the (signed-byte 32) (mem-read 8 +stage+)))))

;;; ---- loading ---------------------------------------------------------------------------

(defun open-arg (i)
  "host argument I as a file -> its handle, or a negative number"
  (declare (type u32 i))
  (let ((n (host-arg i +stage+ +stage-room+)))
    (if (or (<= n 0) (>= n +stage-room+))
        -1
        (host-file-open +stage+ (wrap 32 n)))))

(defun load-numbers (i)
  "the numbers of host argument I's file to the cells from *sq-loaded* -> a fmt- status"
  (declare (type u32 i))
  (let ((h (open-arg i)))
    (if (< h 0)
        (progn (say 0 "subleq: argument " (udec i) " is no file that opens") fmt-e-io)
        (let ((size (host-file-size h)))
          (if (or (< size 0) (> size +text-room+) (/= (host-file-read h 0 +text+ (wrap 32 size)) size))
              (progn (host-file-close h)
                     (say 0 "subleq: argument " (udec i) " does not read whole (at most " (udec +text-room+) " bytes)")
                     fmt-e-io)
              (let ((v 0) (neg 0) (in 0) (bad 0))
                (declare (type u64 v) (type u8 neg in bad))
                (host-file-close h)
                ;; one byte past the end closes the last number
                (dotimes (k (1+ size))
                  (let ((c (if (< k size) (mem-read 8 (+ +text+ k)) 32)))
                    (cond ((and (>= c 48) (<= c 57))
                           (setq v (wrap 64 (+ (* v 10) (- c 48))) in 1))
                          ((and (= c 45) (= in 0) (= neg 0)) (setq neg 1))
                          (t (when (= in 1)
                               (if (>= *sq-loaded* (mem-words))
                                   (setq bad 1)
                                   (progn (set-cell *sq-loaded* (if (= neg 1) (- v) v))
                                          (setq *sq-loaded* (+ *sq-loaded* 1)))))
                             (setq v 0 in 0 neg (if (= c 45) 1 0))))))
                (if (= bad 1)
                    (progn (say 0 "subleq: the programs have more than " (udec (mem-words)) " cells, the memory's")
                           fmt-e-space)
                    fmt-ok)))))))

(defun machine-boot ()
  (apply-options)
  (setq *sq-loaded* 0)
  (let ((r (load-numbers *opt-image*)))
    (when (and (= r fmt-ok) (/= *opt-more* arg-none))
      (let ((i *opt-more*))
        (loop
          (when (or (/= r fmt-ok) (<= (host-arg i +stage+ +stage-room+) 0)) (return))
          (setq r (load-numbers i) i (1+ i)))))
    (when (and (= r fmt-ok) (/= *opt-input* arg-none))
      (let ((h (open-arg *opt-input*)))
        (if (< h 0)
            (progn (say 0 "subleq: --input does not open") (setq r fmt-e-io))
            (setq *in-handle* h *in-at* 0 *in-size* (wrap 64 (host-file-size h))))))
    (when (= r fmt-ok)
      (say 1 "subleq: " (udec *sq-loaded*) " cells loaded")
      (setf (subleq-pc *cpu*) 0 (subleq-exc *cpu*) +exc-none+))
    r))

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (let* ((cpu *cpu*) (k (cpu-run cpu +slice+)))
    (setq *sq-insns* (+ *sq-insns* k) *sq-slices* (+ *sq-slices* 1))
    (cond ((= (subleq-exc cpu) +exc-none+) +run-go+)
          ((= (subleq-exc cpu) +exc-halt+) +run-exit+)
          (t (say 0 "subleq: address error at pc " (udec (subleq-pc cpu)) ": address "
                  (udec (subleq-bad cpu)) " is outside the " (udec (mem-words)) " cells")
             +run-fault+))))

(defun machine-exit-status () 0)

(defun machine-state-check (r)
  (declare (type (signed-byte 32) r))
  (if (= r 0)
      (progn (say 0 "subleq: no state loads: the input file's place is not in a state") -4)
      r))

(defun machine-status ()
  (say 0 "ok frame " (udec *sq-slices*) " insns " (udec *sq-insns*) " pc " (udec (subleq-pc *cpu*))))

(defun machine-summary (real-us)
  (declare (type u64 real-us) (ignorable real-us))
  (say 1 "run: instructions " (udec *sq-insns*))
  (unless (= *opt-cells* arg-none)
    (dotimes (i 64)
      (let ((a (+ *opt-cells* i)))
        (when (< a (mem-words))
          (host-write-string "cell ") (host-write-udec a) (host-write-string " ")
          (host-write-dec (sext (word-bits) (get-cell a))) (host-newline))))))

(define-machine-entry)
