;;;; mode.lisp - the mode in a block's key: what writes it, and one emitter for the variants of several modes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A writer ends its block (src/rec/guest.lisp, REC-MODE-WRITER-P), so an instruction that only raises a flag beside
;;;; the field must not count as one: each float would end its block. The codes to merge (src/rec/merge.lisp) are made
;;;; up: what counts is that the merged one does in each mode what that mode's own does, and that it asks for the mode
;;;; no more often than they differ. A code runs by writing its calls into *LOG*.

(in-package :rec)

;; what a block's key has of the PPU's registers in an HLE and in an MLE, in the form found for this host, and what writes
;; it. An LLE has all the bits there are: 34, more than a key has room for beside an address
(let ((isa 'isa.ppc::ppu))
  (flet ((key (mode expect)
           (multiple-value-bind (form places) (rec-mode-form isa mode)
             (format t "~A: ~S~%" mode form)
             (unless (equal (mapcar (lambda (p) (cons (symbol-name (first p)) (rest p))) places) expect)
               (error "the PPU's mode in an ~A build: ~S" mode places)))))
    (key :hle '(("FPSCR" #x3 0) ("VSCR" #x10000 0)))
    (key :mle '(("FPSCR" #xFF 0) ("VSCR" #x10000 0))))
  (unless (equal (mapcar #'third (rec-mode-parts isa :lle)) '(#xFFFFFFFF #x10001)) (error "the LLE's ~S" (rec-mode-parts isa :lle)))
  (let ((fields (rec-mode-fields isa)))
    (unless (equal (mapcar #'cdr fields) '((#xFF 0 0) (#x10000 0 0))) (error "the PPU's fields: ~S" fields))
    (loop for (slot pos width at) in '((isel::fpscr 0 2 0) (isel::fpscr 3 5 3) (isel::vscr 16 1 16) (isel::fpscr 6 4 nil)
                                       (isel::msr 13 1 nil))
          for s = (mode-seed fields (list 'core::seed slot pos width 1))
          unless (equal (fifth s) at) do (error "the seed of ~S's ~D bits at ~D: ~S" slot width pos s)))
  ;; what a fault inside a block may show stale: in an MLE what describes one result, none of the sticky bits; in an HLE
  ;; what it doesn't record; in an LLE nothing
  (loop for (mode . expect) in '((:hle ("FPSCR" . #x9A07F000)) (:mle ("FPSCR" . #x7F000)) (:lle))
        for stale = (mapcar (lambda (e) (cons (symbol-name (car e)) (cdr e))) (core:float-mode-stale-at-fault isa mode))
        unless (equal stale expect)
          do (error "stale at a fault in an ~A build: ~S" mode stale))
  ;; a declaration that names a register twice, or bits that it has not, is refused
  (loop for (fault slots) in '((nil ((isel::fpscr (rn 0 2) (enables 3 5)) (isel::vscr (nj 16 1)))) (nil ((isel::fpscr t)))
                               (isel::fpscr ((isel::fpscr (rn 0 2)) (isel::vscr t) (isel::fpscr (ni 2 1))))
                               ((isel::fpscr (rn 31 2)) ((isel::fpscr (rn 31 2)))) ((isel::vscr (nj 16 0)) ((isel::vscr (nj 16 0)))))
        unless (equal fault (core::float-mode-fault isa slots))
          do (error "~S: ~S and not ~S" slots (core::float-mode-fault isa slots) fault))
  (flet ((writers (fields) (sort (loop for i in (isa-insn-list isa) when (rec-mode-writer-p i fields) collect (symbol-name (insn-name i)))
                                 #'string<)))
    (unless (equal (rec-mode-runs isa) '((isel::fpscr 0 8) (isel::vscr 16 1)))
      (error "the runs of the PPU's mode: ~S" (rec-mode-runs isa)))
    (unless (equal (writers (rec-mode-runs isa)) '("MCRFS" "MTFSB0" "MTFSB1" "MTFSF" "MTFSFI" "MTVSCR"))
      (error "what writes the PPU's mode: ~S" (writers (rec-mode-runs isa)))))
  ;; the forms that leave a register's field as it is, and those that only look so
  (let ((r '(:slot isel::fpscr)))
    (loop for (kept x) in `((t ,r) (t (wrap 8 ,r)) (nil (wrap 4 ,r))
                            (t (logior ,r 256)) (t (logior 256 512 ,r)) (nil (logior ,r 256 1)) (nil (logior ,r other 0))
                            (t (logand ,r 255)) (t (logand 511 ,r -257)) (nil (logand ,r 127)) (nil (logand ,r other -1))
                            (t (dpb v (byte 1 8) ,r)) (nil (dpb v (byte 2 7) ,r)) (nil (dpb v place ,r))
                            (t (if c ,r (logior ,r 256))) (nil (if c ,r 0)) (nil (:slot isel::vscr))
                            (t (let* ((a ,r) (b (logior a 256))) b)) (nil (let* ((a ,r) (b (logior a c))) b)))
          unless (eq kept (and (rec-field-kept-p x '(isel::fpscr 0 8)) t))
            do (error "~S ~:[leaves~;does not leave~] FPSCR's low 8 bits as they are" x kept)))
  ;; the flag beside the vectors' mode is raised by many of them, and is no mode
  (let ((sat (loop for i in (isa-insn-list isa) when (rec-mode-writer-p i '((isel::vscr 0 1))) count t)))
    (unless (> sat 10) (error "~D instructions write VSCR's SAT" sat)))
  ;; a register's constant bits (DEFREGS :keep) stay 0 whatever an instruction writes: the bits that may be 1 in each value,
  ;; the register's own among them
  (let ((writes 0))
    (dolist (i (isa-insn-list isa))
      (dolist (f (core::find-regs isa))
        (when (core:rf-keep f)
          (let ((memo (make-hash-table :test 'eq)) (reg (core::rf-name f)))    ; a form that is read in many places is looked at once
          (labels ((ones (x env)
                     (cond ((integerp x) x)
                           ((symbolp x) (let ((b (assoc x env))) (if b (ones (cdr b) (cdr (member b env))) -1)))
                           (t (or (gethash x memo) (setf (gethash x memo) (ones-of x env))))))
                   (ones-of (x env)
                     (case (car x)
                       ((:rf :slot) (if (core::same-name-p (second x) reg) (core:rf-keep f) -1))
                       (logand (reduce #'logand (mapcar (lambda (y) (ones y env)) (cdr x))))
                       (logior (reduce #'logior (mapcar (lambda (y) (ones y env)) (cdr x))))
                       (wrap (ldb (byte (second x) 0) (ones (third x) env)))
                       (if (logior (ones (third x) env) (ones (fourth x) env)))
                       (dpb (let ((at (third x))) (logior (ones (fourth x) env) (ash (1- (ash 1 (second at))) (third at)))))
                       (t -1))))
            (isel::seed-walk (cons 'progn (isel::insn-canon i)) nil
                             (lambda (x env)
                               (when (eq (car x) 'setf)
                                 (loop for (place v) on (cdr x) by #'cddr
                                       when (and (consp place) (member (car place) '(:rf :slot :flag))
                                                 (core::same-name-p (second place) reg))
                                         do (incf writes)
                                            (unless (= (logandc2 (if (eq (car place) :flag)
                                                                     (multiple-value-bind (w at) (core:field-position isa place)
                                                                       (ash (1- (ash 1 w)) at))
                                                                     (ones v env))
                                                                 (core:rf-keep f))
                                                       0)
                                              (error "~A may set a bit of ~A that its :keep #x~X has not: ~S"
                                                     (insn-name i) reg (core:rf-keep f) v)))))))))))
    (when (= writes 0) (error "no write of a register with a :keep was seen"))
    (format t "~D writes of registers with constant bits~%" writes)))

(defvar *log* nil)
(defvar *mode* 0)
(defun mt-op (name &rest args) (push (cons name args) *log*) (length *log*))
(defmacro mt-form (name) `',name)

(defun mt-run (code mode)
  "CODE's value and calls in MODE"
  (setq *log* nil *mode* mode)
  (let ((v (eval code))) (list v (reverse *log*))))

(defun mt-count (x form)
  "how often FORM stands in X"
  (cond ((equal x form) 1) ((consp x) (+ (mt-count (car x) form) (mt-count (cdr x) form))) (t 0)))

(defun mt-code (a b form &key more expect swap)
  "an emitter's code with the variables A and B, bound in the other order with SWAP: FORM's instruction with a register
   MORE (a gensym) that another form does without, and a test against EXPECT"
  `(when (and (= 1 1) (mt-op 'fit ,(if more 3 2)))
     (let ,(append (if swap `((,b 0) (,a 0)) `((,a 0) (,b 0))) (and more `((,more 0))))
       (declare (type u8 ,a) (type u8 ,b) ,@(and more `((type u8 ,more))) (ignorable ,a ,b ,@(and more (list more))))
       (mt-op 'begin)
       (setq ,a (mt-op 'temp))
       ,@(and more `((setq ,more (mt-op 'move ,a))))
       (setq ,b (mt-op 'load ,a 0))
       (if (= 0 (mt-op 'seed ,(or expect 0)))
           (mt-op 'never)
           (mt-op (mt-form ,form) ,b ,(or more 255) ,a))
       (mt-op 'free ,a))
     t))

(defun mt-merged (codes)
  (mode-code (merge-by-mode codes) (mapcar #'car codes) '*mode*))

(defun mt-check (what codes tests)
  "each of CODES ((mode . code) ...) and the merged one alike in its mode; the merged one asks TESTS times at most"
  (let* ((m (mt-merged codes)) (asks (mt-count m '*mode*)))
    (loop for (mode . code) in codes
          do (let ((own (mt-run code mode)) (got (mt-run m mode)))
               (unless (equal own got) (error "~A, mode ~D: ~S and not ~S" what mode got own))))
    (unless (<= asks tests) (error "~A: the merged code reads the mode ~D times, more than ~D: ~S" what asks tests m))
    (format t "~A: ~D conses for ~D, the mode read ~D times~%" what (merge-cost m)
            (reduce #'+ (mapcar (lambda (c) (merge-cost (cdr c))) codes)) asks)))

(flet ((g () (gensym "R")))
  ;; another instruction in the same place, the variables bound in another order: one choice of four
  (mt-check "an instruction"
            (loop for f in '(near zero up down) for k from 0
                  collect (cons k (mt-code (g) (g) f :swap (oddp k))))
            3)
  ;; the number a seed must have goes by the mode with no choice
  (mt-check "a seed" (loop for k from 0 below 4 collect (cons k (mt-code (g) (g) 'near :expect k))) 1)
  (mt-check "a seed whose start is 1" (list (cons 0 (mt-code (g) (g) 'near :expect 65536)) (cons 1 (mt-code (g) (g) 'near :expect 0))) 1)
  ;; a form that needs one more register
  (mt-check "a register more"
            (list* (cons 0 (mt-code (g) (g) 'near))
                   (loop for f in '(zero up down) for k from 1 collect (cons k (mt-code (g) (g) f :more (g) :expect k))))
            12)
  ;; codes with little in common are each their own
  (let* ((a (g)) (b (g))
         (codes (list (cons 0 (mt-code a b 'near))
                      (cons 2 `(when (mt-op 'other) (mt-op 'nothing (+ 1 2)) nil)))))
    (mt-check "two codes" codes 6))
  ;; a macro's arguments are not looked into, a quoted form is no code
  (mt-check "a quoted form" (list (cons 0 '(when t (mt-op 'x '(near 1)))) (cons 1 '(when t (mt-op 'x '(near 2))))) 1))

;; what is merged is checked: a variable that stood for two is no merged code of theirs
(unless (merged-same-p '(let ((a 0) (b 0)) (f a b)) '(let ((b 0) (a 0)) (f a b))) (error "the order of two bindings counts"))
(when (merged-same-p '(let ((a 0)) (declare (type u32 a)) (f a)) '(let ((a 0)) (declare (type u8 a)) (f a))) (error "a variable's other type is not seen"))
(when (merged-same-p '(let ((a 0)) (f a a)) '(let ((a 0) (b 0)) (f a b))) (error "a lost variable is not seen"))
;; the clauses of an instruction's variants, one for each of some modes, as a COND: the one of the block's mode runs, none
;; where there is none, where the enables that it asks for differ, or past 32 bits, whose key has no room for a mode
(let* ((isa 'isa.ppc::ppu) (*rec-mode-p* t) (enables '(core::seed isel::fpscr 3 5 0)) (ran 0))
  (destructuring-bind (slot pos width value at) (mode-seed (rec-mode-fields isa) '(core::seed isel::fpscr 0 2 0))
    (flet ((variant (k also) (list nil (cons (list 'core::seed slot pos width (logxor k value)) also) (list (cons (list :slot slot 32) 0))))
           (clause (k) `((and (= 1 1)) (mt-op 'begin) (mt-op 'round ,k) t)))
      (dotimes (have 32)
        (let* ((also (and (logbitp 4 have) (list enables))) (all (loop for k below 4 when (logbitp k have) collect k))
               (clauses (mode-clauses isa (loop for k in all collect (variant k also)) (loop for k in all collect (clause k)))))
          (dotimes (k 4)
            (loop for (on pc) in '((0 0) (0 #xFFFFFFFC) (16 0) (0 #x100000000))
                  do (let* ((*rec-blk-key-hi* (ash (+ (ash k at) on) 32)) (*rec-insn-pc* pc)
                            (expect (and (member k all) (or (= on 0) (null also)) (< pc #x100000000) `((begin) (round ,k)))))
                       (setq *log* nil)
                       (let ((v (eval (cons 'cond clauses))))
                         (unless (and (equal (reverse *log*) expect) (eq (and v t) (and expect t)))
                           (error "variants ~S~:[~; without the enables~], mode ~D + ~D, at #x~X: ~S, not ~S" all also k on pc (reverse *log*) expect)))
                       (setq ran (+ ran 1)))))))
      ;; a clause for every mode between two of one mode each: the second of these stays behind it
      (let* ((all (list (variant 0 nil) (list nil (list '(= 0 0)) nil) (variant 1 nil)))
             (clauses (mode-clauses isa all (mapcar #'clause '(0 9 1)))))
        (loop for (k expect) in '((0 0) (1 9) (2 9))
              do (let ((*rec-blk-key-hi* (ash (ash k at) 32)) (*rec-insn-pc* 0))
                   (setq *log* nil)
                   (eval (cons 'cond clauses))
                   (unless (equal (first *log*) `(round ,expect)) (error "mode ~D's first clause is ~D: ~S" k expect *log*)))))
      ;; what the key holds is tested by no code, what it does not is
      (let ((left (variant-seed-tests isa (variant 1 (list enables '(core::seed isel::msr 13 1 1))))))
        (unless (equal left '((core::seed isel::msr 13 1 1))) (error "seeds that the code tests: ~S" left)))
      (format t "variants by the block's mode: ~D ways~%" ran))))
(format t "rec_mode ok~%")
