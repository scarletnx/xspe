;;;; bufplan.lisp - zero copy as a solver strategy: buffers described by their facts, each flow's strategy derived.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A backend does not write its zero-copy paths by hand. It declares facts: its memories (where bytes are, how
;;;; the CPU and the GPU reach them), the rates of its accesses, the layouts a producer can write and the layouts a
;;;; consumer accepts, each with its price; and the run-time facts it learns at open (its classes). The solver
;;;; derives, for every class, which way each consumer takes a flow's bytes: in the producer's own (native) layout,
;;;; through a conversion the consumer forces, or as today. The backend's code then keeps only the branch the plan
;;;; chose (BUFPLAN-CASE). The method is the recompiler fold's: describe facts, let the solver derive.
;;;;
;;;; The core names no vendor concept. A memory is :host or :device memory; the CPU sees it :cached, :wc
;;;; (write-combined) or :none; the GPU reaches it :local or :remote. A vendor's quirks (a BAR's size, a
;;;; write-combining flag, which copy engine is cheap) enter as a backend's facts and rates: numbers.
;;;;
;;;; ---- The declarations (a backend's file) ---------------------------------------------------------------------
;;;;
;;;; (define-buffer-host HOST
;;;;   :memories ((NAME :where :host|:device :cpu :cached|:wc|:none :gpu :local|:remote|:none) ...)
;;;;   :rates    ((KEY RATE) ...)        ; KEY a list such as (:cpu :read :cached) or (:call :ffi); RATE femtoseconds
;;;;                                     ; a byte (a call, for :call keys), (:fit MODEL COMMAND GROUP) for the :bytes
;;;;                                     ; term of a measured Vulkan fit (src/core/cost.lisp), or nil: not measured
;;;;   :classes  (FACT ...)              ; booleans the run learns at open (at most 8): one plan for each combination
;;;;   :in-flight N)                     ; submissions the GPU may have in flight
;;;;
;;;; (define-buffer HOST NAME :memory MEM :writer :gpu|:cpu :ring DEPTH
;;;;   :layouts ((LAYOUT TERM ...) ...)) ; the layouts the writer can produce, each with the price of producing it
;;;;
;;;; (define-buffer-flow HOST FLOW :from BUFFER :bytes N
;;;;   :consumers ((CONSUMER :when FACT              ; active only in the classes where FACT holds (omit: always)
;;;;                 :options ((OPTION :via :in-place|:copy|:import
;;;;                                   :layouts (LAYOUT ...)          ; taken as they are
;;;;                                   :convert ((LAYOUT TERM ...) ...) ; taken through a conversion, priced
;;;;                                   :terms (TERM ...)              ; what the option costs
;;;;                                   :reads-source t                ; the CPU reads the source in place (fusable)
;;;;                                   :hold FRAMES                   ; how long it keeps the source's slot
;;;;                                   :when FACT :available nil)      ; nil: its mechanism is not written yet
;;;;                           ...))
;;;;                ...)
;;;;   :today ((PASS :when FACT TERM ...) ...)   ; the passes the code makes now, priced the same way
;;;;   :intermediates (BUFFER ...))              ; buffers today's passes copy through
;;;;
;;;; A LAYOUT is (FOURCC MODIFIER), keywords: (:xr24 :linear), (:xb24 :ubwc), (:rgba8 :optimal). A TERM is
;;;; (KEY UNIT FACTOR): UNIT :bytes (the flow's bytes), :words (bytes / 4) or :n (a count), times FACTOR.
;;;;
;;;; ---- The plan ------------------------------------------------------------------------------------------------
;;;;
;;;; For each class (a combination of the host's facts) the solver tries every layout the producer can write and,
;;;; for each active consumer, every option: legal when its mechanism is available, its :when holds, and the
;;;; producer's layout is one it takes or converts; a CPU read of :wc memory is never legal. Two consumers that
;;;; both read the source in place on the CPU are fused: one read pass (its :read and :call terms counted once).
;;;; Today's passes are a candidate too. A price is a sum of terms; a term whose rate is not measured is kept as
;;;; a symbol. Two prices compare by their numbers when every rate is known, else by dominance (one is no more
;;;; than the other in every unknown term and in the known sum); a choice that needs a rate nobody measured is not
;;;; made: today's way stays, and the plan says which rate is missing. A cost in speed, never a wrong result.
;;;;
;;;; Strategies, per consumer: native (the consumer takes the producer's layout, in place or by import: no copy),
;;;; copy (a copy into the consumer in the same layout), convert (a copy that changes the layout), fused (a read
;;;; folded into another consumer's pass), today. Buffers of :intermediates the plan does not use are elided.
;;;;
;;;; ---- The check -----------------------------------------------------------------------------------------------
;;;;
;;;; BUFPLAN-CHECK proves a plan's ordering for a bounded run: every interleaving of the GPU's writes, its
;;;; retirements, the consumers' reads and releases over DEPTH + 2 frames of a ring of DEPTH slots, with N in
;;;; flight. It fails a read before the GPU's write retired (unless the plan waits on the fence), and a write into
;;;; a slot a consumer of an older frame still holds (unless the plan waits for its release). The obligations a
;;;; plan carries: :fence-before-read when a consumer reads what the GPU wrote, :release-before-reuse when one
;;;; holds the slot past its read.
;;;;
;;;; ---- What a backend's code writes -----------------------------------------------------------------------------
;;;;
;;;; (bufplan-case (HOST FLOW CONSUMER) (OPTION form ...) ... (:fused form ...) (:today form ...))
;;;;   expands to the clause of the option the plan chose; :fused is taken when the consumer's read is fused into
;;;;   another's pass; :today when the plan keeps today's passes. When the choice differs between classes, it
;;;;   expands to a switch on the class the run set; else to the one clause, with no test.
;;;; (bufplan-set-class HOST FACT VALUE)   at open: the run's fact (VALUE 0 or 1)
;;;;
;;;; docs/zerocopy.md is not written yet: the design is in the PR that adds this file.

(in-package :core)

(declaim (type (simple-array u8 (16)) *bufplan-classes*))
(defvar *bufplan-classes* (make-array 16 :element-type 'u8 :initial-element 0)
  "each host's class (by its index): the bits of its facts the run set at open")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *bufplan-hosts* nil "((host :index I :memories ... :rates ... :classes ... :buffers ... :flows ...) ...)")

  (defun bufplan-host (host)
    (or (cdr (assoc host *bufplan-hosts*)) (error "bufplan: no host ~S (define-buffer-host)" host)))

  (defun register-buffer-host (host props)
    (let ((old (cdr (assoc host *bufplan-hosts*))))
      (when (> (length (getf props :classes)) 8)
        (error "define-buffer-host ~S: at most 8 classes" host))
      (dolist (m (getf props :memories))
        (unless (member (getf (cdr m) :where) '(:host :device))
          (error "define-buffer-host ~S: memory ~S is not :where :host or :device" host (car m)))
        (unless (member (getf (cdr m) :cpu) '(:cached :wc :none))
          (error "define-buffer-host ~S: memory ~S's :cpu is not :cached, :wc or :none" host (car m))))
      (setq *bufplan-hosts*
            (cons (cons host (list* :index (if old (getf old :index) (length *bufplan-hosts*))
                                    :buffers nil :flows nil props))
                  (remove host *bufplan-hosts* :key #'car)))
      (when (> (length *bufplan-hosts*) 16)
        (error "bufplan: at most 16 hosts"))
      host))

  (defun bufplan-put (host key name props)
    (let* ((h (bufplan-host host)) (l (remove name (getf h key) :key #'car)))
      (setf (getf (cdr (assoc host *bufplan-hosts*)) key) (append l (list (cons name props))))
      name))

  (defun bufplan-memory (host name)
    (or (cdr (assoc name (getf (bufplan-host host) :memories)))
        (error "bufplan ~S: no memory ~S" host name)))

  (defun bufplan-buffer (host name)
    (or (cdr (assoc name (getf (bufplan-host host) :buffers)))
        (error "bufplan ~S: no buffer ~S" host name)))

  (defun bufplan-flow (host name)
    (or (cdr (assoc name (getf (bufplan-host host) :flows)))
        (error "bufplan ~S: no flow ~S" host name)))

  ;; ---- prices ----------------------------------------------------------------------------------------------

  (defun bufplan-fit-rate (model command group)
    "femtoseconds a byte of the :bytes term of MODEL's measured GPU fit of COMMAND in GROUP, or nil"
    (let* ((m (and (fboundp 'find-cost-model) (find-cost-model model nil)))
           (e (and m (find (cons command group) (costm-commands m) :key #'car :test #'equal)))
           (term (and e (assoc :bytes (getf (second e) :terms)))))
      (and term (round (* (second term) 1000000)))))

  (defun bufplan-rate (host key)
    "HOST's rate of KEY (femtoseconds), or nil when it is not measured"
    (let ((r (second (assoc key (getf (bufplan-host host) :rates) :test #'equal))))
      (if (and (consp r) (eq (car r) :fit)) (apply #'bufplan-fit-rate (cdr r)) r)))

  (defun bufplan-terms (terms bytes)
    "TERMS ((key unit factor) ...) for a flow of BYTES -> ((key . count) ...), like keys added"
    (let ((out nil))
      (dolist (tm terms (nreverse out))
        (destructuring-bind (key unit factor) tm
          (let ((n (* factor (ecase unit (:bytes bytes) (:words (floor bytes 4)) (:n 1))))
                (cell (assoc key out :test #'equal)))
            (if cell (setf (cdr cell) (+ (cdr cell) n)) (push (cons key n) out)))))))

  (defun bufplan-add (a b)
    (let ((out (mapcar (lambda (c) (cons (car c) (cdr c))) a)))
      (dolist (c b out)
        (let ((cell (assoc (car c) out :test #'equal)))
          (if cell (setf (cdr cell) (+ (cdr cell) (cdr c))) (setq out (append out (list (cons (car c) (cdr c))))))))))

  (defun bufplan-split (host counts)
    "-> the known femtoseconds of COUNTS, and the unknown ((key . count) ...)"
    (let ((known 0) (unknown nil))
      (dolist (c counts)
        (let ((r (bufplan-rate host (car c))))
          (if r (setq known (+ known (* r (cdr c)))) (push c unknown))))
      (values known (reverse unknown))))

  (defun bufplan-le (host a b)
    "-> :yes when price A is no more than B, :no when it is more, :unknown when an unmeasured rate decides"
    (multiple-value-bind (ka ua) (bufplan-split host a)
      (multiple-value-bind (kb ub) (bufplan-split host b)
        (let ((keys (remove-duplicates (append (mapcar #'car ua) (mapcar #'car ub)) :test #'equal)))
          (flet ((n (u k) (or (cdr (assoc k u :test #'equal)) 0)))
            (cond ((null keys) (if (<= ka kb) :yes :no))
                  ((and (<= ka kb) (every (lambda (k) (<= (n ua k) (n ub k))) keys)) :yes)
                  ((and (> ka kb) (every (lambda (k) (>= (n ua k) (n ub k))) keys)) :no)
                  ((and (>= ka kb) (every (lambda (k) (>= (n ua k) (n ub k))) keys)
                        (some (lambda (k) (> (n ua k) (n ub k))) keys)) :no)
                  (t :unknown)))))))

  ;; ---- the solver ------------------------------------------------------------------------------------------

  (defun bufplan-class-facts (host class)
    "the facts true in CLASS (a bitmask over HOST's :classes)"
    (loop for f in (getf (bufplan-host host) :classes) for i from 0
          when (logbitp i class) collect f))

  (defun bufplan-holds (when facts)
    (or (null when) (member when facts)))

  (defun bufplan-option-for (host flow consumer option layout facts)
    "-> (strategy counts) for OPTION of CONSUMER when the producer writes LAYOUT, or (nil why)"
    (declare (ignore consumer))
    (let* ((p (cdr option)) (bytes (getf flow :bytes))
           (src (bufplan-buffer host (getf flow :from)))
           (mem (bufplan-memory host (getf src :memory))))
      (cond ((null (getf p :available t))
             (list nil "its mechanism is not written yet"))
            ((not (bufplan-holds (getf p :when) facts))
             (list nil (format nil "needs ~(~A~)" (getf p :when))))
            ((and (getf p :reads-source) (eq (getf mem :cpu) :wc))
             (list nil "a CPU read of write-combined memory"))
            ((and (getf p :reads-source) (eq (getf mem :cpu) :none))
             (list nil "the CPU cannot reach the source"))
            ((member layout (getf p :layouts) :test #'equal)
             (list (if (eq (getf p :via) :copy) :copy :native) (bufplan-terms (getf p :terms) bytes)))
            ((assoc layout (getf p :convert) :test #'equal)
             (list :convert (bufplan-terms (append (getf p :terms) (cdr (assoc layout (getf p :convert) :test #'equal)))
                                           bytes)))
            (t (list nil (format nil "takes no ~(~A~) layout" (car layout)))))))

  (defun bufplan-fuse (choices)
    "CHOICES ((consumer option strategy counts reads-source) ...): the second and later consumers that read the
     source on the CPU in place lose their :read and :call counts (one pass) -> the choices, fused ones marked"
    (let ((first nil))
      (mapcar (lambda (c)
                (destructuring-bind (consumer option strategy counts reads) c
                  (cond ((not reads) c)
                        ((not first) (setq first consumer) c)
                        (t (list consumer option :fused
                                 (remove-if (lambda (k) (and (consp (car k))
                                                             (or (eq (first (car k)) :call)
                                                                 (and (eq (first (car k)) :cpu) (eq (second (car k)) :read)))))
                                            counts)
                                 reads first)))))
              choices)))

  (defun bufplan-candidates (host flowname facts)
    "every legal plan of FLOWNAME under FACTS: ((layout choices counts) ...), and the reasons of the illegal ones"
    (let* ((flow (bufplan-flow host flowname))
           (src (bufplan-buffer host (getf flow :from)))
           (active (remove-if-not (lambda (c) (bufplan-holds (getf (cdr c) :when) facts)) (getf flow :consumers)))
           (out nil) (why nil))
      (dolist (lay (getf src :layouts))
        (let ((layout (car lay)) (partial (list nil)))
          ;; every combination of one legal option a consumer
          (dolist (c active)
            (let ((next nil))
              (dolist (o (getf (cdr c) :options))
                (destructuring-bind (strategy x) (bufplan-option-for host flow (car c) o layout facts)
                  (if strategy
                      (dolist (pp partial)
                        (push (append pp (list (list (car c) (car o) strategy x (getf (cdr o) :reads-source)))) next))
                      (pushnew (format nil "~(~A~) ~(~A~) for ~(~A~)/~(~A~): ~A" (car c) (car o) (first layout)
                                       (second layout) x)
                               why :test #'string=))))
              (setq partial (nreverse next))))
          (dolist (pp partial)
            (let* ((choices (bufplan-fuse pp))
                   (counts (reduce #'bufplan-add (mapcar #'fourth choices)
                                   :initial-value (bufplan-terms (cdr lay) (getf flow :bytes)))))
              (push (list layout choices counts) out)))))
      (values (nreverse out) (nreverse why))))

  (defun bufplan-today (host flowname facts)
    (let ((flow (bufplan-flow host flowname)) (counts nil))
      (dolist (pass (getf flow :today) counts)
        (let* ((p (cdr pass)) (when (and (eq (car p) :when) (second p)))
               (terms (if (eq (car p) :when) (cddr p) p)))
          (when (bufplan-holds when facts)
            (setq counts (bufplan-add counts (bufplan-terms terms (getf flow :bytes)))))))))

  (defun bufplan-solve (host flowname class)
    "the plan of FLOWNAME in CLASS: (:layout L :choices ((consumer option strategy counts ...) ...) :counts C
     :today-counts T :note why-today-stays :rejected (why ...)). The cheapest candidate that is no more than
     every other and than today's; today's when an unmeasured rate decides"
    (let ((facts (bufplan-class-facts host class)) (today nil))
      (setq today (bufplan-today host flowname facts))
      (multiple-value-bind (cands why) (bufplan-candidates host flowname facts)
        (let ((best nil) (note nil))
          (dolist (c cands)
            (when (and (eq (bufplan-le host (third c) today) :yes)
                       (every (lambda (o) (or (eq o c) (eq (bufplan-le host (third c) (third o)) :yes))) cands))
              (unless best (setq best c))))
          (unless best
            (setq note (if cands
                           (let ((u nil))
                             (dolist (c cands)
                               (dolist (k (nth-value 1 (bufplan-split host (third c))))
                                 (pushnew (car k) u :test #'equal)))
                             (format nil "an unmeasured rate decides:~{ ~A~}"
                                     (mapcar (lambda (k) (format nil "~(~{~A~^-~}~)" k)) (reverse u))))
                           "no legal candidate")))
          (list :layout (and best (first best)) :choices (and best (second best)) :counts (if best (third best) today)
                :today-counts today :note note :rejected why
                ;; the legal ways not chosen: (consumer . option)
                :dearer (let ((alt nil))
                          (dolist (c cands (reverse alt))
                            (dolist (ch (second c))
                              (unless (and best (find-if (lambda (b) (and (eq (first b) (first ch)) (eq (second b) (second ch))))
                                                         (second best)))
                                (pushnew (cons (first ch) (second ch)) alt :test #'equal))))))))))

  (defun bufplan-obligations (host flowname plan)
    "the sync a plan carries: :fence-before-read (the GPU writes what a consumer reads), :release-before-reuse
     (the slot is written again only after its consumers let it go: at their read, or HOLD frames later)"
    (let* ((flow (bufplan-flow host flowname))
           (src (bufplan-buffer host (getf flow :from)))
           (holds (mapcar (lambda (ch)
                            (let* ((c (assoc (first ch) (getf flow :consumers)))
                                   (o (assoc (second ch) (getf (cdr c) :options))))
                              (or (getf (cdr o) :hold) 0)))
                          (getf plan :choices))))
      (declare (ignore holds))
      ;; a consumer reads the slot, so the ring waits for it before the slot is written again; a GPU writer's
      ;; bytes are read after its fence
      (append (and (eq (getf src :writer) :gpu) (list :fence-before-read))
              (list :release-before-reuse))))

  ;; ---- the check -------------------------------------------------------------------------------------------

  (defun bufplan-check (depth in-flight hold obligations)
    "every interleaving of DEPTH + 2 frames through a ring of DEPTH slots, IN-FLIGHT on the GPU at most, a consumer
     holding a slot HOLD frames past its read, under OBLIGATIONS -> (:ok states) or (:violation what frame)"
    (let* ((n (+ depth 2)) (seen (make-hash-table :test 'equal)) (bad nil)
           (fence (member :fence-before-read obligations))
           (release (member :release-before-reuse obligations)))
      ;; a frame's state: bit 0 written, 1 retired, 2 read, 3 released (15: through)
      (labels ((has (s f b) (logbitp b (nth f s)))
               (with-bit (s f b) (let ((c (copy-list s))) (setf (nth f c) (logior (nth f c) (ash 1 b))) c))
               (busy (s) (loop for g below n count (and (has s g 0) (not (has s g 1)))))
               ;; the events of frame F that may happen in S: (bit . violation-or-nil)
               (events (s f)
                 (let ((out nil) (old (- f depth)))
                   ;; the GPU writes frame F into slot F mod DEPTH, after frame F - 1, within IN-FLIGHT, once the
                   ;; slot's older frame retired (and was let go, under :release-before-reuse)
                   (when (and (not (has s f 0)) (or (= f 0) (has s (- f 1) 0)) (< (busy s) in-flight)
                              (or (< old 0) (and (has s old 1) (or (not release) (has s old 3)))))
                     (push (cons 0 (and (>= old 0) (not (has s old 3)) "a write into a slot a consumer still holds"))
                           out))
                   (when (and (has s f 0) (not (has s f 1)) (or (= f 0) (has s (- f 1) 1)))
                     (push (cons 1 nil) out))
                   (when (and (has s f 0) (not (has s f 2)) (or (not fence) (has s f 1)))
                     (push (cons 2 (and (not (has s f 1)) "a read before the GPU's write retired")) out))
                   (when (and (has s f 2) (not (has s f 3)) (or (= hold 0) (>= (+ f hold) n) (has s (+ f hold) 2)))
                     (push (cons 3 nil) out))
                   out))
               (walk (s)
                 (unless (or bad (gethash s seen))
                   (setf (gethash s seen) t)
                   (let ((any nil))
                     (dotimes (f n)
                       (dolist (e (events s f))
                         (setq any t)
                         (cond (bad)
                               ((cdr e) (setq bad (list :violation (cdr e) f)))
                               (t (walk (with-bit s f (car e)))))))
                     ;; nothing can happen and a frame is not through: the ring cannot move
                     (when (and (not any) (not bad) (some (lambda (x) (/= x 15)) s))
                       (setq bad (list :violation "the ring cannot move: too few slots for the holds"
                                       (position-if (lambda (x) (/= x 15)) s))))))))
        (walk (make-list n :initial-element 0))
        (or bad (list :ok (hash-table-count seen))))))

  ;; ---- the table -------------------------------------------------------------------------------------------

  (defun bufplan-counts-string (host counts)
    (multiple-value-bind (known unknown) (bufplan-split host counts)
      (let ((us (mapcar (lambda (u) (format nil "~D ~(~{~A~^-~}~)" (cdr u) (car u))) unknown)))
        (cond ((null us) (format nil "~D fs" known))
              ((= known 0) (format nil "~{~A~^ + ~}" us))
              (t (format nil "~D fs~{ + ~A~}" known us))))))

  (defun bufplan-table (host flowname)
    "print FLOWNAME's plan in every class of HOST: each consumer's strategy, the price against today's, the
     intermediates elided, the obligations and the check"
    (let* ((h (bufplan-host host)) (flow (bufplan-flow host flowname))
           (src (bufplan-buffer host (getf flow :from)))
           (nclass (ash 1 (length (getf h :classes)))))
      (format t "~(~A~) ~(~A~): ~D bytes from ~(~A~)~%" host flowname (getf flow :bytes) (getf flow :from))
      (dotimes (class nclass)
        (let* ((facts (bufplan-class-facts host class)) (plan (bufplan-solve host flowname class)))
          (format t "  class~{ ~(~A~)~}~A:~%" facts (if facts "" " (none)"))
          (if (getf plan :choices)
              (progn
                (format t "    producer writes ~(~A~)/~(~A~)~%" (first (getf plan :layout)) (second (getf plan :layout)))
                (dolist (ch (getf plan :choices))
                  (format t "    ~(~A~): ~(~A~) (~(~A~)~A)~%" (first ch) (third ch) (second ch)
                          (if (eq (third ch) :fused) (format nil ", into ~(~A~)'s pass" (sixth ch)) "")))
                (let ((elided (remove-if (lambda (b) (find b (getf plan :choices) :key #'second))
                                         (getf flow :intermediates))))
                  (when elided (format t "    elided:~{ ~(~A~)~}~%" elided)))
                (format t "    price ~A, today ~A~%" (bufplan-counts-string host (getf plan :counts))
                        (bufplan-counts-string host (getf plan :today-counts)))
                (let* ((ob (bufplan-obligations host flowname plan))
                       (hold (reduce #'max (mapcar (lambda (ch)
                                                     (let* ((c (assoc (first ch) (getf flow :consumers)))
                                                            (o (assoc (second ch) (getf (cdr c) :options))))
                                                       (or (getf (cdr o) :hold) 0)))
                                                   (getf plan :choices))
                                     :initial-value 0))
                       (r (bufplan-check (or (getf src :ring) 1) (or (getf h :in-flight) 1) hold
                                        ;; a CPU writer's bytes are there when its write returns
                                        (if (eq (getf src :writer) :cpu) (cons :fence-before-read ob) ob))))
                  (format t "    obligations:~{ ~(~A~)~}~A; check ~A~%" ob (if ob "" " none")
                          (if (eq (car r) :ok)
                              (format nil "ok (~D states)" (second r))
                              (format nil "fails: ~A, frame ~D" (second r) (third r))))))
              (format t "    today's passes stay: ~A (today ~A)~%" (getf plan :note)
                      (bufplan-counts-string host (getf plan :today-counts))))
          (when (getf plan :choices)
            (dolist (d (getf plan :dearer)) (format t "    not taken: ~(~A~) ~(~A~): dearer~%" (car d) (cdr d))))
          (dolist (w (getf plan :rejected)) (format t "    not taken: ~A~%" w))))))

  ;; ---- what the backend's code reads -----------------------------------------------------------------------

  (defun bufplan-class-switch (h keys body)
    "the form that takes, in each class C, (funcall BODY (nth C KEYS)): each clause's body once. One clause: no
     test. Two that one fact's bit tells apart: a test of that bit. Else a CASE on the class, the classes of a
     clause grouped, the last group the fallthrough"
    (let ((groups nil) (bit nil) (cls `(aref *bufplan-classes* ,(getf h :index))))
      ;; ((key class ...) ...), in the order of their first class
      (let ((c 0))
        (dolist (k keys)
          (let ((g (assoc k groups :test #'equal)))
            (if g (setf (cdr g) (append (cdr g) (list c))) (setq groups (append groups (list (list k c))))))
          (setq c (+ c 1))))
      (when (= (length groups) 2)
        (dotimes (b (integer-length (- (length keys) 1)))
          (when (and (null bit)
                     (every (lambda (c) (logbitp b c)) (cdr (second groups)))
                     (every (lambda (c) (not (logbitp b c))) (cdr (first groups))))
            (setq bit b))))
      (cond ((null (cdr groups)) (funcall body (car (first groups))))
            (bit `(if (logbitp ,bit ,cls) ,(funcall body (car (second groups))) ,(funcall body (car (first groups)))))
            (t `(case ,cls
                  ,@(mapcar (lambda (g) `(,(cdr g) ,(funcall body (car g)))) (butlast groups))
                  (t ,(funcall body (car (car (last groups))))))))))

  (defun bufplan-choice-key (host flow consumer class)
    "the clause BUFPLAN-CASE takes for CONSUMER in CLASS: its option, :fused, or :today"
    (let* ((plan (bufplan-solve host flow class)) (ch (assoc consumer (getf plan :choices))))
      (cond ((null (getf plan :choices)) :today)
            ((null ch) :inactive)
            ((eq (third ch) :fused) :fused)
            (t (second ch))))))

(defmacro define-buffer-host (host &rest props)
  "HOST's memories, rates, classes and in-flight depth (the file's header)"
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (register-buffer-host ',host ',props)))

(defmacro define-buffer (host name &rest props)
  "buffer NAME of HOST: :memory, :writer, :ring, :layouts (the file's header)"
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (bufplan-memory ',host ',(getf props :memory))
     (bufplan-put ',host :buffers ',name ',props)))

(defmacro define-buffer-flow (host name &rest props)
  "flow NAME of HOST: :from, :bytes, :consumers, :today, :intermediates (the file's header)"
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (bufplan-buffer ',host ',(getf props :from))
     (bufplan-put ',host :flows ',name ',props)))

(defmacro bufplan-case ((host flow consumer) &body clauses)
  "the clause of the option the plan chose for CONSUMER of FLOW (the file's header)"
  (let* ((h (bufplan-host host)) (n (ash 1 (length (getf h :classes))))
         (keys (loop for c below n collect (bufplan-choice-key host flow consumer c))))
    (flet ((body (k)
             (let ((cl (or (assoc k clauses) (and (eq k :inactive) (assoc :today clauses)))))
               (unless cl
                 (error "bufplan-case ~S ~S ~S: the plan chose ~S, which has no clause" host flow consumer k))
               `(progn ,@(cdr cl)))))
      (bufplan-class-switch h keys #'body))))

(defmacro bufplan-set-class (host fact value)
  "the run's FACT of HOST (VALUE 0 or 1), at open"
  (let* ((h (bufplan-host host)) (bit (position fact (getf h :classes))))
    (unless bit (error "bufplan-set-class ~S: no class ~S (~S)" host fact (getf h :classes)))
    `(setf (aref *bufplan-classes* ,(getf h :index))
           (if (/= ,value 0)
               (logior (aref *bufplan-classes* ,(getf h :index)) ,(ash 1 bit))
               (logand (aref *bufplan-classes* ,(getf h :index)) ,(logxor #xFF (ash 1 bit)))))))
