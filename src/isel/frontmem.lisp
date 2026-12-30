;;;; frontmem.lisp - the generic front's address translations: a declared range as the identity plus an offset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A guest's load or store reaches memory through its own translation function (the VR4300's
;;;; VR4300-TRANSLATE: the TLB, the segments, the address errors), which symexec cannot follow: the
;;;; front refused every load and store of such a guest. A build declares what it knows of such a
;;;; function (DEFINE-GUEST-ADDRESS-MAP): in a range of virtual addresses the translation is an
;;;; expression of the address alone (the identity plus an offset, or a mask: the VR4300's KSEG0 and
;;;; KSEG1 are the low 512 MiB, unmapped), with no effect, for an access aligned to its size. The front
;;;; reads each call of the function as
;;;;
;;;;   (let ((va ADDRESS)) (if (not (and IN-A-RANGE ALIGNED)) (raise :address-map) PHYSICAL))
;;;;
;;;; and the trap conditions of the generic front (*TRAP-GUESTS*, docs/norm.md "Trap conditions in isel")
;;;; make the test a guard: the recompiled code tests it and leaves the access to the interpreter, which
;;;; runs the function (an address error, a TLB miss, an address of another segment). The proof holds the
;;;; plans to the guest's semantics with each call so read: the declaration is the build's axiom, not
;;;; proved here. At the start of an instruction no exception is pending, so the exceptions' place reads
;;;; 0 (the front's prefix), as GUEST-FLOW reads it.
;;;;
;;;; A guest with an MMU has no such range: which page is where is the run's. Its interpreter keeps the pages it
;;;; walked in a table, and a build declares that table (DEFINE-GUEST-PAGE-MAP): of two 64-bit words an entry in the
;;;; wide space, the page's virtual address (all ones in an empty entry) and what makes a virtual address of that page
;;;; its physical one when added. An access that finds its page there is one of the wide space at that address, with no
;;;; other effect; each other one (another page, an address that is not a multiple of the size) is left as above. The
;;;; alignment is part of the look-up's one comparison: the low bits of the address that must be 0 are kept in what
;;;; the page's word is compared with. Who fills the table answers for what an entry says

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(define-guest-address-map guest-address-maps guest-address-map-body guest-address-map-writes
            guest-address-map-sampling define-guest-page-map
            define-guest-left-call)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defmacro define-guest-page-map (isa function &key (address 1) (size 2) value at (entries 64) (page-bits 12) (order :le))
    "declare that a call (FUNCTION cpu ...) of ISA's is an access of SIZE bytes at the virtual address ADDRESS (the
     arguments' positions, 0 the CPU), a store of the argument VALUE or, without it, a load, whose page of 2^PAGE-BITS
     bytes is looked up in the table of ENTRIES (a power of 2) at AT, an expression of the state (the header)"
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (setq *guest-address-maps*
             (cons (list ',isa ',function ,address ,size
                         '(:pages :value ,value :at ,at :entries ,entries :page-bits ,page-bits :order ,order))
                   (remove-if (lambda (m) (and (eq (first m) ',isa) (eq (second m) ',function)))
                              *guest-address-maps*)))
       ',function))

  (defmacro define-guest-left-call (isa function)
    "declare that an instruction of ISA's that calls FUNCTION is the interpreter's: what leads to the call is a guard"
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (setq *guest-address-maps*
             (cons (list ',isa ',function 0 nil :left)
                   (remove-if (lambda (m) (and (eq (first m) ',isa) (eq (second m) ',function)))
                              *guest-address-maps*)))
       ',function))

  (defun guest-page-map-expr (va bytes value guard &key at entries page-bits order &allow-other-keys)
    "the access of BYTES at VA (a store of VALUE, or nil) through the table of DEFINE-GUEST-PAGE-MAP"
    (let ((v (intern "VA" :isel)) (e (intern "ENTRY" :isel)) (n (* 8 bytes)))
      `(let* ((,v ,va)
              (,e (wrap 64 (+ ,at (logand (ash ,v ,(- 4 page-bits)) ,(* 16 (1- entries)))))))
         ,(let ((access (let ((pa `(wrap 64 (+ ,v (wmem-read 64 (wrap 64 (+ ,e 8)) :le)))))
                          (if value `(wmem-write ,n ,pa (wrap ,n ,value) ,order) `(wmem-read ,n ,pa ,order)))))
            (if guard
                `(if (not (= (wmem-read 64 ,e :le) (logand ,v ,(logior (- (ash 1 64) (ash 1 page-bits)) (1- bytes)))))
                     (core::raise :address-map)
                     ,access)
                access)))))

  (defun guest-address-map-call (map form &optional env (guard t))
    "FORM, a call of MAP's function, as the header's guarded expression, or nil when its size is not a
     constant or its address is the translator's (below). ENV: ((variable . form) ...), the LET
     bindings in scope, for what a variable address reads"
    (destructuring-bind (isa fn address size ranges &optional (when t)) map
      (declare (ignore fn))
      (let* ((args (cdr form))
             (va (nth address args))
             (bytes (and size (nth size args))))
        (when (eq ranges :left) (return-from guest-address-map-call (and guard '(core::raise :address-map))))
        (when (eq (car ranges) :pages)
          (return-from guest-address-map-call
            (and va (integerp bytes)
                 (apply #'guest-page-map-expr va bytes (and (getf (cdr ranges) :value) (nth (getf (cdr ranges) :value) args))
                        guard (cdr ranges)))))
        ;; an address of the pc and the fields alone (a branch's target) is the translator's: the call stays,
        ;; and the translator runs it (frontflow.lisp)
        (when (and va (or (null size) (integerp bytes))
                   (or size (flow-reads-state-p (sublis env va) (flow-control-names (find-control isa nil)))))
          (guest-address-map-expr va bytes ranges when guard (intern "VA" :isel))))))

  (defun guest-address-map-body (isa body &optional (guard t))
    "BODY (forms) with each call (or :mem access) of ISA's declared address maps read as its guarded
     expression; BODY itself when ISA declares none or no form is rewritten. A second value: true when one was"
    (let* ((maps (guest-address-maps isa)) (mem-map (find :mem maps :key #'second)) (hit nil))
      (if (null maps)
          (values body nil)
          (labels ((walk (x env)
                     (cond ((atom x) x)
                           ((eq (car x) 'quote) x)
                           ;; a LET's bindings: each variable's form in scope after it (what an address
                           ;; read through a variable reads)
                           ((and (member (car x) '(let let*)) (listp (second x)))
                            (let ((inner env) (bs nil))
                              (dolist (b (second x))
                                (if (consp b)
                                    (let ((f (walk (second b) (if (eq (car x) 'let*) inner env))))
                                      (push (list (first b) f) bs)
                                      (push (cons (first b) (sublis inner f)) inner))
                                    (push b bs)))
                              (list* (car x) (nreverse bs) (mapcar (lambda (y) (walk y inner)) (cddr x)))))
                           (t (let* ((x (cons (walk (car x) env)
                                              (if (listp (cdr x)) (mapcar (lambda (y) (walk y env)) (cdr x)) (cdr x))))
                                     (m (and (symbolp (car x)) (find (car x) maps :key #'second)))
                                     (r (and m (guest-address-map-call m x env guard))))
                                (cond (r (setq hit t) r)
                                      ((and mem-map (member (car x) '(mem-read mem-write)) (integerp (second x)) (third x))
                                       (setq hit t)
                                       (list* (car x) (second x)
                                              (guest-address-map-expr (third x) (ash (second x) -3)
                                                                      (fifth mem-map) (if (nthcdr 5 mem-map) (sixth mem-map) t)
                                                                      guard (intern "VA" :isel))
                                              (cdddr x)))
                                      ;; what follows a call that is left never runs
                                      ((and (eq (car x) 'when)
                                            (position '(core::raise :address-map) x :test #'equal))
                                       (subseq x 0 (1+ (position '(core::raise :address-map) x :test #'equal))))
                                      (t x)))))))
            (let ((out (mapcar (lambda (y) (walk y nil)) body)))
              (values out hit))))))

  (defun guest-address-map-canon (isa canon)
    "-> (values body mapped-p): GUEST-ADDRESS-MAP-BODY of an instruction's body CANON; one with such a call starts
     with no exception pending"
    (multiple-value-bind (body hit) (guest-address-map-body isa canon)
      (let ((exc (and hit (find-exceptions isa nil))))
        (values (if exc (cons `(setf ,(core::exct-place exc) 0) body) body) hit))))

  (defun guest-address-map-writes (isa w)
    "W (symexec's writes) without the exceptions' place's write of 0, the front's prefix (header)"
    (let* ((exc (find-exceptions isa nil))
           (place (and exc (list :place (core::exct-place exc)))))
      (if place
          (remove-if (lambda (p) (and (equal (car p) place) (eql (cdr p) 0))) w)
          w)))

  (defun guest-address-map-sampling (isa insn)
    "-> (values canon base) for the samples of INSN (VERIFY-PLANS's :canon and *VERIFY-BASE*) when ISA
     declares address maps: its body with each call its physical address (where the accesses are), and an
     address in the first range, so that the samples' addresses are ones the plans take; nil otherwise"
    (let ((maps (guest-address-maps isa)))
      (when maps
        (multiple-value-bind (canon hit) (guest-address-map-body isa (insn-canon insn) nil)
          (when hit
            (let ((ranges (fifth (or (find-if #'fourth maps) (first maps)))))
              (values canon (+ (if (consp (car ranges)) (first (first ranges)) 0) #x1000)))))))))
