;;;; fpsingle.lisp - a guest's single computed in doubles, as one operation on singles where the numbers are ordinary.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A guest whose singles are not IEEE's says so twice: in its instructions, which compute each in doubles and cut it
;;;; to a single, and in its DEFFLOAT-MODE (fmode.lisp). Where the numbers are ordinary, one operation on singles
;;;; gives the same bits, when the control register of the machine that runs it selects what the guest's mode says:
;;;; the rounding, denormals read and written as zeros. That mode is a SPEC, (:rounding M [:flush t]), and a plan that
;;;; needs it has the guard (host-mode SPEC).
;;;;
;;;; Here is what follows from the forms alone: the SPEC of a guest's mode (GUEST-HOST-MODE), a register's value that
;;;; selects one (FLOAT-MODE-WORD), and an instruction's writes in the ordinary case with the test of that case
;;;; (MODE-ORDINARY-WRITES). Which operations a machine has, the caller says (TILES); the selector searches, proves
;;;; and samples what comes out (src/isel/hostmode.lisp), so a wrong guess here costs a plan and never a result.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(guest-host-mode float-mode-word host-mode-guard-spec variant-in-its-mode mode-ordinary-items kept-writes
            variant-all-writes leaving-variants trap-place-p without-traps same-places-p known-lanes-bit lanes-known-p
            trap-plan-width writes-exceptions-p lanes-known-behind tested-lanes-known known-lanes-proof))

  ;; ---- the mode and its word ---------------------------------------------------------

  (defun guest-host-mode (isa)
    "the SPEC (:rounding M [:flush t]) of a host's register under which its operations round and flush as ISA's
     float mode does; nil where that mode is in a register of the guest, flushes one way only, or is IEEE's"
    (let* ((keys (float-mode isa)) (rm (getf keys :rounding)) (daz (getf keys :daz)) (ftz (getf keys :ftz)))
      (when (and (keywordp rm) (member daz '(nil t)) (eq daz ftz) (or daz (not (eq rm :rne))))
        `(:rounding ,rm ,@(and daz '(:flush t))))))

  (defun float-mode-word (keys spec)
    "the value of a control register that selects SPEC, its other bits as at reset, from KEYS, a float mode's (:reset,
     :rounding's :field and :codes, :daz, :ftz); nil where they have no such mode"
    (let* ((reset (getf keys :reset)) (r (getf keys :rounding)) (field (second (member :field r))))
      (when (and reset field (consp spec))
        (destructuring-bind (&key (rounding :rne) flush) spec
          (let ((code (position rounding (second (member :codes r)))) (word reset))
            (when (and code (or (not flush) (and (consp (getf keys :daz)) (consp (getf keys :ftz)))))
              (setq word (dpb code (byte (second field) (first field)) word))
              (dolist (k '(:daz :ftz) word)
                (when (consp (getf keys k))
                  (setq word (dpb (if flush 1 0) (byte 1 (first (getf keys k))) word))))))))))

  (defun host-mode-guard-spec (guards)
    "the SPEC of the (host-mode SPEC) guard among a variant's GUARDS, or nil"
    (second (find-if (lambda (g) (and (consp g) (eq (car g) 'host-mode))) guards)))

  (defun variant-in-its-mode (variant)
    "VARIANT without its (host-mode SPEC) guard: what VARIANT-HOST's table and a test of the guest's state leave"
    (destructuring-bind (cost guards writes assume) variant
      (list cost (remove-if (lambda (g) (and (consp g) (eq (car g) 'host-mode))) guards) writes assume)))

  (defun kept-writes (writes effects)
    "WRITES, a variant's, with each place of EFFECTS, the instruction's own, that the variant leaves as it is"
    (append (loop for (place) in effects
                  collect (or (assoc place writes :test #'equal)
                              (cons place `(:leaf ,(case (car place)
                                                     (:gpr (list :reg (second place)))
                                                     (:slot (list :slot (second place)))
                                                     (t place))))))
            (remove-if (lambda (w) (assoc (car w) effects :test #'equal)) writes)))

  (defun variant-all-writes (guards writes effects)
    "WRITES of a variant with GUARDS, whole: one in a mode of the host's does not name the places of EFFECTS that it
     leaves as they are (KEPT-WRITES)"
    (if (host-mode-guard-spec guards) (kept-writes writes effects) writes))

  (defun leaving-variants (exact search)
    "the variants of an instruction's ordinary results that SEARCH (plain) gives, the cheapest first, where they are
     cheaper than EXACT, those of every case, else nil. First those that a zero leaves too (MODE-ORDINARY-WRITES, PLAIN),
     where they are cheaper still: the others are their next case (src/rec/gen.lisp)"
    (flet ((cheaper (vs than) (and vs (< (caar vs) (caar than)) vs)))
      (let ((vs (cheaper (funcall search nil) exact)))
        (and vs (append (cheaper (funcall search t) vs) vs)))))

  ;; ---- the ordinary case of a guest's single ------------------------------------------------

  (defun mode-lane-operand (arg params)
    "-> the parameter of PARAMS of which ARG, an operand in doubles, is the value, and whether negated; nil for
     another. A guess, which the proof holds the plan to: the one parameter it reads, its sign that of ARG at 1"
    (let ((ps (remove-if-not (lambda (p) (free-mention-p arg (list p))) params)))
      (when (= (length ps) 1)
        (values (first ps) (logbitp 63 (eval (subst (ash 127 23) (first ps) arg)))))))

  (defun mode-lane-core (body params rm)
    "the one binary64 operation rounded RM that BODY, a single's lane of PARAMS, cuts to a single ->
     (OP (param . negated) ...); nil for another body"
    (let ((found nil))
      (labels ((walk (x)
                 (cond ((or (atom x) (eq (car x) 'quote)) nil)
                       ((member (car x) '(fadd fsub fmul fdiv fsqrt ffma)) (pushnew x found :test #'equal))
                       (t (mapc #'walk x)))))
        (walk body))
      (when (and (= (length found) 1) (eq (second (first found)) :f64) (eq (third (first found)) rm))
        (let ((args (mapcar (lambda (a) (multiple-value-bind (p neg) (mode-lane-operand a params) (and p (cons p neg))))
                            (cdddr (first found)))))
          (and (notany #'null args) (cons (car (first found)) args))))))

  (defun mode-lane-value (op args tiles rm)
    "OP of ARGS ((param . negated) ...) as a lane of singles on the host's own operation in TILES, a mode's; nil
     where it has none"
    (dolist (tl tiles nil)
      (let ((b (getf tl :body)))
        (when (and (eq (getf tl :rkind) :v128) (consp b) (eq (car b) 'vmap) (eql (second b) 32) (consp (third b)))
          (let ((ps (second (third b))) (lane (third (third b))) (core nil))
            (labels ((walk (x) (cond ((or core (atom x) (eq (car x) 'quote)) nil)
                                     ((and (eq (car x) op) (eq (second x) :f32) (eq (third x) rm)) (setq core x))
                                     (t (mapc #'walk x)))))
              (walk lane))
            (let ((as (mapcar (lambda (a) (let ((p (remove-if-not (lambda (p) (free-mention-p a (list p))) ps)))
                                            (and (= (length p) 1) (cons (first p) (mentions-name-p a "FNEG")))))
                              (cdddr core))))
              (when (and core (= (length as) (length args)) (notany #'null as)
                         (= (length (remove-duplicates (mapcar #'car as))) (length ps))
                         (every (lambda (a b) (eq (and (cdr a) t) (and (cdr b) t))) as args))
                (return (sublis (loop for a in as for b in args collect (cons (car a) (car b))) lane)))))))))

  (defun mode-exact-zero (op args)
    "the test that OP of ARGS, singles that are no denormals, is a zero and no small number, where the host's flushed
     result is a zero: a sum's of numbers of one magnitude, a product's of a zero, a fused one's of both, or of an addend
     of 2^-63 and up. That product, less than twice the addend and more than half of it, is a multiple of 2^-111, so
     what is left of the two is a zero or no less than that (core's FP-BV-ARITH-FACTS says it for any addend)"
    (labels ((mag (a) `(logand ,(car a) #x7FFFFFFF))
             (zero (a) `(= ,(mag a) 0)))
      (ecase op
        ((fadd fsub) `(= ,(mag (first args)) ,(mag (second args))))
        (fmul `(or ,@(mapcar #'zero args)))
        (ffma `(or (/= (logand ,(car (third args)) #x60000000) 0)
                   (and (or ,(zero (first args)) ,(zero (second args))) ,(zero (third args))))))))

  (defun mode-denormal-test (x)
    "the test that a lane X, a single, is a denormal"
    `(and (/= (logand ,x #x7FFFFFFF) 0) (= (logand ,x #x7F800000) 0)))

  (defun mode-leave-tests (op args params r flags)
    "why a lane of OP of ARGS, singles of PARAMS, with the host's result R is not ordinary: ((REASON test ...) ...), one
     test true. :large, the result at the greatest single or past it, so an operand of the exponent 255 too (the host's
     infinity or NaN is one of the result) and what overflows; and where the instruction keeps FLAGS :denormal, an
     operand is one, and :small, a result flushed"
    (let ((mag `(logand ,r #x7FFFFFFF)))
      `((:large (<= #x7F7FFFFF ,mag))
        ,@(when flags
            `((:denormal ,@(mapcar #'mode-denormal-test params))
              (:small (and (= ,mag 0) (not ,(mode-exact-zero op args)))))))))

  (defun mode-lane-map (writes isa)
    "WRITES, an instruction's ((place . value) ...), where one is a lane map of singles each computed as one operation
     in doubles in ISA's mode and no other but the exceptions' register's -> (place op args params vectors flags),
     FLAGS true where it writes that register; nil for other writes"
    (let* ((slot (getf (float-mode-key isa :exceptions) :slot))
           (flags (find-if (lambda (w) (and slot (eq (caar w) :slot) (same-name-p (second (car w)) slot))) writes))
           (values (remove flags writes)) (w (first values)) (x (cdr w)))
      (when (and (= (length values) 1) (consp x) (eq (car x) 'vmap) (eql (second x) 32)
                 (consp (third x)) (eq (car (third x)) 'lambda))
        (destructuring-bind (params body) (cdr (third x))
          (let ((core (mode-lane-core body params (float-mode-key isa :rounding))))
            (when (member (first core) '(fadd fsub fmul ffma))
              (list (car w) (first core) (rest core) params (cdddr x) (and flags t))))))))

  (defun mode-lane-traps (place vecs params test)
    "the (:trap) write PLACE by lanes of VECS, all ones where TEST of PARAMS is true"
    (cons place `(vmap 32 (lambda ,params (if ,test #xFFFFFFFF 0)) ,@vecs)))

  (defun trap-place-p (place)
    "is PLACE, a write's, a trap condition: (:trap), or (:trap R), that of register R alone?"
    (eq (car place) :trap))

  (defun without-traps (writes)
    "WRITES ((place . value) ...) without their trap conditions"
    (remove-if (lambda (w) (trap-place-p (car w))) writes))

  (defun same-places-p (places targets)
    "are PLACES those of TARGETS, in order, with or without the trap conditions among these?"
    (or (equal places targets) (equal places (remove-if #'trap-place-p targets))))

  (defun mode-ordinary-writes (writes isa tiles &optional plain)
    "WRITES, an instruction's of singles (MODE-LANE-MAP), as they are where every lane is ordinary, on the host's
     operation of TILES, a mode's: that value, the exceptions' register left out (none is raised), and the (:trap)
     write, by lanes all ones where one is not ordinary (MODE-LEAVE-TESTS). PLAIN: where a lane that is a zero leaves
     too, so the result alone says it, and what a denormal operand raises is a write of its own for
     each register read, (:trap R): one test serves every instruction that reads the register after it
     (LANES-KNOWN-P), and it is for instructions that keep those flags. A product has none: an operand that is one, a
     zero in the mode, makes it a zero, which leaves. nil for other writes"
    (destructuring-bind (&optional place op args params vecs flags) (mode-lane-map writes isa)
      (let* ((rm (float-mode-key isa :rounding)) (value (and op (mode-lane-value op args tiles rm)))
             (r (gensym "R")) (z (gensym "Z")))
        (when value
          (let ((raw `(vmap 32 (lambda ,params ,value) ,@vecs)))
            (if plain
                (when (and flags (known-lanes-bit isa) (every (lambda (v) (and (consp v) (eq (car v) :reg))) vecs))
                  (let ((leaves (mode-leave-tests op args params r t)))
                    (list* (cons place raw)
                           (mode-lane-traps '(:trap) (list raw) (list r)
                                            `(or (= (logand ,r #x7FFFFFFF) 0) ,@(rest (assoc :large leaves))))
                           (loop for v in vecs for p in params for test in (rest (assoc :denormal leaves)) for k from 0
                                 unless (or (eq op 'fmul) (find v vecs :test #'equal :end k))
                                   collect (mode-lane-traps (list :trap (second v)) (list v) (list p) test)))))
                (let* (;; a zero of either sign is the guest's one zero: the sum with +0, which the mode's rounding keeps +0
                       (sum (and (eq (float-mode-key isa :zero) :positive)
                                 (mode-lane-value 'fadd (list (list r) (list z)) tiles rm)))
                       (result (cond ((not (eq (float-mode-key isa :zero) :positive)) raw)
                                     (sum `(vmap 32 (lambda (,r ,z) ,sum) ,raw 0)))))
                  (when result
                    (list (cons place result)
                          (mode-lane-traps '(:trap) (append vecs (list raw)) (append params (list r))
                                           `(or ,@(mapcan (lambda (why) (copy-list (rest why)))
                                                          (mode-leave-tests op args params r flags)))))))))))))

  (defun mode-ordinary-items (items isa spec tiles simp-fn &optional plain)
    "ITEMS, an instruction's cases ((assume writes guards seed-guards) ...), those of ordinary results in the host's
     mode SPEC with its TILES (MODE-ORDINARY-WRITES, PLAIN its), the mode among their guards; a case without them is left
     out"
    (loop for (assume writes guards seeds) in items
          for ordinary = (mode-ordinary-writes writes isa tiles plain)
          when ordinary
            collect (list assume (mapcar (lambda (w) (cons (car w) (funcall simp-fn (cdr w)))) ordinary) guards
                          (append seeds `((host-mode ,spec))))))

  ;; ---- what a test of a register is good for ------------------------------------------------
  ;; A denormal operand raises a sticky bit of its lane and no more. So once a register was tested, or an instruction
  ;; that read it has raised that bit, it raises nothing new until it or the exceptions' register is written.

  (defun known-lanes-bit (isa)
    "-> the slot of ISA's exceptions' register, 128 bits, and the bit of each 32-bit lane that a denormal operand raises,
     or nil where ISA has no such register"
    (let* ((x (float-mode-key isa :exceptions)) (bit (second (assoc :different (getf x :sticky)))))
      (and bit (eql (getf x :slices) 32) (values (getf x :slot) bit))))

  (defun lanes-known-p (isa value &optional (sticky (list :slot (known-lanes-bit isa))))
    "the test that VALUE, four singles, is one of which ISA's exceptions' register, at STICKY, knows every denormal"
    (let ((bit (nth-value 1 (known-lanes-bit isa))))
      `(= (vmap 32 (lambda (x s) (if (and ,(mode-denormal-test 'x) (= (bit-at s ,bit) 0)) #xFFFFFFFF 0)) ,value ,sticky) 0)))

  (defun trap-plan-width (plan)
    "the bits of the value of PLAN, a (:trap) write's: a vector's, or a word's"
    (if (and (consp plan) (eq (third plan) :v128)) 128 32))

  (defun known-lanes-place (effects isa)
    "the leaf of the exceptions' register that EFFECTS, an instruction's writes, name (KNOWN-LANES-BIT)"
    (let ((slot (known-lanes-bit isa)))
      (list :slot (or (loop for ((kind name)) in effects when (and (eq kind :slot) (same-name-p name slot)) return name)
                      slot))))

  (defun writes-exceptions-p (writes isa)
    "do WRITES ((place . value) ...), an instruction's, write the exceptions' register of ISA (KNOWN-LANES-BIT)? One that a
     build leaves the flags out of writes none, and nothing is known behind it"
    (let ((slot (known-lanes-bit isa)))
      (and slot (some (lambda (w) (and (eq (caar w) :slot) (same-name-p (second (car w)) slot))) writes) t)))

  (defun lanes-known-behind (writes isa)
    "the registers whose lanes are known (LANES-KNOWN-P) behind a variant of WRITES, one of an instruction that writes the
     exceptions' register (WRITES-EXCEPTIONS-P), that runs in ISA's mode and leaves by a (:trap) of its lanes: each that it
     reads, (:reg R), and each that it writes, (:gpr R)"
    (let ((trap (cdr (assoc '(:trap) writes :test #'equal))) (read nil))
      (when (and trap (= (trap-plan-width trap) 128) (known-lanes-bit isa))
        (labels ((walk (x)
                   (when (consp x)
                     (if (eq (car x) :reg) (pushnew x read :test #'equal) (progn (walk (car x)) (walk (cdr x)))))))
          (walk (mapcar #'cdr writes)))
        (append (reverse read) (remove :gpr (mapcar #'car writes) :test-not #'eq :key #'car)))))

  (defun known-lanes-claims (isa effects writes assume tests)
    "what must hold for the recompiler to test a register once: ((claim . assumption) ...), of a variant of WRITES of an
     instruction whose own writes are EFFECTS, one of the exceptions' register among them, under ASSUME; TESTS ((R . value)
     ...), its (:trap R). No sticky bit is cleared, so the lanes that were known are still; where a test is 0, R's are; and
     after the instruction those of each of LANES-KNOWN-BEHIND are, whatever they were before and whichever way it was run"
    (let ((place (known-lanes-place effects isa)) (sticky (cdr (find-if (lambda (w) (writes-exceptions-p (list w) isa)) effects))))
      (append (list (cons `(= (logand ,place (logxor ,sticky ,(1- (ash 1 128)))) 0) assume))
              (loop for (r . value) in tests collect (cons (lanes-known-p isa `(:reg ,r) place) `(and ,assume (= ,value 0))))
              (loop for r in (lanes-known-behind writes isa)
                    collect (cons (lanes-known-p isa (if (eq (car r) :gpr) (cdr (assoc r effects :test #'equal)) r) sticky) assume)))))

  (defun tested-lanes-known (isa effects writes)
    "what a variant of WRITES may take from its (:trap R), each 0: the tests that those registers' lanes are known"
    (loop for ((kind r)) in writes when (and (eq kind :trap) r)
          collect (lanes-known-p isa `(:reg ,r) (known-lanes-place effects isa))))

  (defun known-lanes-proof (isa effects writes assume value-of prove)
    "the proof of KNOWN-LANES-CLAIMS of a variant of WRITES, by PROVE (claim assumption) -> (:proved ...) or why not;
     VALUE-OF (plan) -> its value as an expression, or (:unsupported why)"
    (let ((tests (loop for ((kind r) . plan) in writes when (and (eq kind :trap) r)
                       collect (list* r (trap-plan-width plan) (funcall value-of plan))))
          (keeps (writes-exceptions-p effects isa)) (answer (list :proved 0)))
      (cond ((not (or tests (and keeps (lanes-known-behind writes isa)))) answer)
            ((not keeps) (list :unsupported "tests of single registers, and no write of the exceptions' register"))
            ((loop for (nil nil . x) in tests when (and (consp x) (eq (car x) :unsupported)) return x))
            (t (loop for (claim . under) in (known-lanes-claims isa effects writes assume
                                                                (loop for (r w . x) in tests collect (cons r `(wrap ,w ,x))))
                     while (eq (car answer) :proved)
                     do (setq answer (static-sides-proved answer (funcall prove claim under))))
               answer)))))
