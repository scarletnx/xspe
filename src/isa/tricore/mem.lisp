;;;; mem.lisp - Infineon TriCore loads, stores and read-modify-writes in every addressing mode, and the cache ops.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [TC162ARCH] Vol. 1, 2.3 (addressing modes) and Vol. 2, chapter 3. An
;;;; instruction is an operation of *TC-MEM-OPS* in a mode of DEF-TC-MEM. All
;;;; checks come before the first change, so a trap leaves the registers and
;;;; the memory as they were.

(in-package :isa.tricore)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *tc-mem-ops*
    ;; R stands for the register field, V for the value in memory
    '((ld-b  8  1 :load  () (set-d r (sext 8 v)))
      (ld-bu 8  1 :load  () (set-d r v))
      (ld-h  16 2 :load  () (set-d r (sext 16 v)))
      (ld-hu 16 2 :load  () (set-d r v))
      (ld-q  16 2 :load  () (set-d r (ash v 16)))
      (ld-w  32 2 :load  () (set-d r v))
      (ld-d  64 2 :load  ((tc-pair r)) (set-e r v))
      (ld-a  32 4 :load  ((tc-grwp r)) (set-a r v))
      (ld-da 64 4 :load  ((tc-pair r) (tc-grwp r))
       (progn (set-reg a r (wrap 32 v)) (set-reg a (logior r 1) (bit-field v 32 32))))
      (st-b  8  1 :store () (wrap 8 (gd r)))
      (st-h  16 2 :store () (wrap 16 (gd r)))
      (st-q  16 2 :store () (bit-field (gd r) 16 16))
      (st-w  32 2 :store () (gd r))
      (st-d  64 2 :store () (ge r))
      (st-a  32 4 :store () (ga r))
      (st-da 64 4 :store ((tc-pair r)) (logior (ash (reg a (logior r 1)) 32) (reg a r)))
      ;; read-modify-writes: what is stored, and what the instruction does with the old word
      (ldmst   32 4 :rmw ((tc-pair r))
       (logior (logandc2 v (reg d (logior r 1))) (logand (reg d r) (reg d (logior r 1)))) nil)
      (swap-w  32 4 :rmw () (gd r) (set-d r v))
      (cmpswap-w 32 4 :rmw ((tc-pair r)) (if (= v (reg d (logior r 1))) (reg d r) v) (set-d r v))
      (swapmsk-w 32 4 :rmw ((tc-pair r))
       (logior (logandc2 v (reg d (logior r 1))) (logand (reg d r) (reg d (logior r 1)))) (set-d r v)))
    "(op bits alignment kind checks form [result]): a :load's FORM puts V in the register, a :store's and a
     :rmw's is the word to store, and RESULT is what a :rmw does with the old one.")

  (defun tc-circ-piece (bits align)
    "How many bits of a circular access lie together: it may wrap between its halfwords (words, for addresses)."
    (min bits (max 8 (* align 8))))

  (defun tc-mem-body (op reg ea update)
    "The access OP of the register field REG at the variable EA, with the forms UPDATE before the result."
    (destructuring-bind (name bits align kind checks form &optional result) (assoc op *tc-mem-ops*)
      (declare (ignore name))
      (subst reg 'r
             `(progn
                ,@checks
                ,@(ecase kind
                    (:load `((let ((v (tc-r ,bits ,ea ,align)))
                               (declare (type (unsigned-byte ,bits) v))
                               ,@update ,form)))
                    (:store `((tc-w ,bits ,ea ,form ,align) ,@update))
                    (:rmw `((let ((v (tc-r ,bits ,ea ,align)))
                              (declare (type (unsigned-byte ,bits) v))
                              (tc-w ,bits ,ea ,form ,align)
                              ,@update ,result))))))))

  (defun tc-circ-body (op reg base update)
    "OP on the circular buffer of P[BASE] at the variable IDX: LEN is its length, BUF its start."
    (destructuring-bind (name bits align kind checks form &optional result) (assoc op *tc-mem-ops*)
      (declare (ignore name base))
      (let* ((bytes (ash bits -3))
             (piece (tc-circ-piece bits align))
             (n (/ bits piece))
             (eas (loop for i below n collect (intern (format nil "EA~D" i) :isa.tricore)))
             (load `(logior ,@(loop for e in eas for i from 0 collect `(ash (mem ,piece ,e) ,(* i piece))))))
        (flet ((check (access) (loop for e in eas collect `(tc-check ,e ,piece ,align ,access)))
               (store (form) `((let ((w ,form))
                                 (declare (type (unsigned-byte ,bits) w))
                                 ,@(loop for e in eas for i from 0
                                         collect `(set-mem ,piece ,e (bit-field w ,(* i piece) ,piece)))))))
          (subst reg 'r
                 `(progn
                    ,@checks
                    ;; an 8-byte aligned start, whole elements, an index inside; and no peripheral segment
                    (when (>= (ash buf -28) 14) (tc-trap :illegal +tin-mem+))
                    (when (or (/= (logand buf 7) 0) (/= (logand len ,(1- bytes)) 0) (>= idx len))
                      (tc-trap :illegal +tin-aln+))
                    (let ,(loop for e in eas for i from 0
                                collect `(,e (tc-ea buf ,(if (= i 0) 'idx `(mod (+ idx ,(* i (ash piece -3))) len)))))
                      (declare (type (unsigned-byte 32) ,@eas))
                      ,@(ecase kind
                          (:load `(,@(check 0)
                                   (let ((v ,load))
                                     (declare (type (unsigned-byte ,bits) v))
                                     ,@update ,form)))
                          (:store `(,@(check 1) ,@(store form) ,@update))
                          (:rmw `(,@(check 0) ,@(check 1)
                                  (let ((v ,load))
                                    (declare (type (unsigned-byte ,bits) v))
                                    ,@(store form) ,@update ,result)))))))))))

  (defun tc-mode-body (mode base off access)
    "The body of an instruction in MODE. ACCESS is called with the address variable (or :CIRC) and the forms
     that update the base registers; a mode that updates A[BASE] checks its write protection first."
    (ecase mode
      (:off  `(let ((ea (tc-ea (ga ,base) ,off))) ,(funcall access 'ea nil)))
      (:abs  `(let ((ea (tc-abs18))) ,(funcall access 'ea nil)))
      (:post `(let* ((ea (ga ,base)) (next (wrap 32 (+ ea ,off))))
                (tc-grwp ,base)
                ,(funcall access 'ea `((set-reg a ,base next)))))
      (:pre  `(let ((ea (tc-ea (ga ,base) ,off)))
                (tc-grwp ,base)
                ,(funcall access 'ea `((set-reg a ,base ea)))))
      ;; P[b]: A[b] the buffer, A[b+1] the index [15:0] and the increment or the length [31:16]
      (:br   `(progn
                (tc-pair ,base)
                (tc-grwp ,base)
                (let* ((m (ga (logior ,base 1))) (idx (wrap 16 m)) (inc (bit-field m 16 16))
                       (ea (tc-ea (ga ,base) idx))
                       (next (bitrev 16 (wrap 16 (+ (bitrev 16 idx) (bitrev 16 inc))))))
                  (declare (type (unsigned-byte 32) m) (type (unsigned-byte 16) idx inc next))
                  ,(funcall access 'ea `((set-reg a (logior ,base 1) (logior (ash inc 16) next)))))))
      (:circ `(progn
                (tc-pair ,base)
                (tc-grwp ,base)
                (let* ((buf (ga ,base)) (m (ga (logior ,base 1))) (idx (wrap 16 m)) (len (bit-field m 16 16)))
                  (declare (type (unsigned-byte 32) buf m) (type (unsigned-byte 16) idx len))
                  ,(funcall access :circ
                            `((let ((next (+ idx ,off)))
                                (declare (type (signed-byte 32) next))
                                (set-reg a (logior ,base 1)
                                         (logior (ash len 16)
                                                 (wrap 16 (if (< next 0) (+ next len) (mod next len)))))))))))))

  (defun tc-access-body (op mode base off reg)
    (tc-mode-body mode base off
                  (lambda (ea update)
                    (if (eq ea :circ)
                        (tc-circ-body op reg base update)
                        (tc-mem-body op reg ea update))))))

(defmacro def-tc-mem (&rest specs)
  "Each (FMT.OP op mode base offset register [since])."
  `(progn
     ,@(loop for (name op mode base off reg since) in specs
             collect `(deftricore ,name ,@(when since `((:since ,since)))
                        (:doc ,(format nil "~A, ~A" op name))
                        ,(tc-access-body op mode base off reg)))))

;;; ---- 16-bit loads and stores -----------------------------------------------

(def-tc-mem
  (sc.ld-w ld-w :off 10 (ash const8 2) 15)
  (sc.ld-a ld-a :off 10 (ash const8 2) 15)
  (sc.st-w st-w :off 10 (ash const8 2) 15)
  (sc.st-a st-a :off 10 (ash const8 2) 15))

(defmacro def-tc-short-mem ()
  "LD.BU, LD.H, LD.W, LD.A with D[c] or A[c], and ST.B, ST.H, ST.W, ST.A with D[a] or A[a]: at A[b] with and
   without a post-increment (SLR, SSR), at A[15] with an offset (SLRO, SSRO), and register 15 at A[b] (SRO)."
  `(def-tc-mem
     ,@(loop for (op sh) in '((ld-bu 0) (ld-h 1) (ld-w 2) (ld-a 2) (st-b 0) (st-h 1) (st-w 2) (st-a 2))
             for load = (char= (char (symbol-name op) 0) #\L)
             for off = (if (= sh 0) 'off4 `(ash off4 ,sh))
             for (base-fmt off-fmt reg) = (if load '(:slr :slro d) '(:ssr :ssro s1))
             collect `(,(tc-name base-fmt op) ,op :off s2 0 ,reg)
             collect `(,(tc-name base-fmt op '-postinc) ,op :post s2 ,(ash 1 sh) ,reg)
             collect `(,(tc-name off-fmt op) ,op :off 15 ,off ,reg)
             collect `(,(tc-name :sro op) ,op :off s2 ,off 15))))
(def-tc-short-mem)

;;; ---- 32-bit loads, stores and read-modify-writes ---------------------------

(defmacro def-tc-long-mem ()
  "Every operation in every form that has an encoding: BO's five modes, BOL's long offset, and ABS."
  `(def-tc-mem
     ,@(loop
         for (op) in *tc-mem-ops*
         ;; [QEMU-TRICORE] translate.c gates none of FCALL, CMPSWAP.W and SWAPMSK.W; the older cores lack them
         for since = (when (member op '(cmpswap-w swapmsk-w)) :tc16)
         append (loop for (suffix mode) in '((-shortoff :off) (-postinc :post) (-preinc :pre) (-br :br) (-circ :circ))
                      for name = (tc-name :bo op suffix)
                      when (tc-encoding-entry name)
                        collect `(,name ,op ,mode s2 (tc-off10) s1d ,since))
         append (let ((name (tc-name :bol op '-longoff)))
                  (when (tc-encoding-entry name)
                    `((,name ,op :off s2 (tc-off16) s1d ,(unless (member op '(ld-w ld-a st-w)) :tc16)))))
         append (let ((name (if (eq op 'st-q) 'abs.storeq (tc-name :abs op))))
                  (when (tc-encoding-entry name) `((,name ,op :abs nil nil s1d ,since)))))))
(def-tc-long-mem)

(deftricore absb.st-t (:doc "ST.T off18, bpos3, b")
  (let* ((ea (tc-abs18)) (v (tc-r 8 ea)))
    (tc-w 8 ea (logior (logandc2 v (ash 1 bpos)) (ash b bpos)))))

(deftricore bol.lea-longoff (:doc "LEA A[a], A[b], off16") (set-a s1d (+ (ga s2) (tc-off16))))
(deftricore bo.lea-shortoff (:doc "LEA A[a], A[b], off10") (set-a s1d (+ (ga s2) (tc-off10))))
(deftricore abs.lea         (:doc "LEA A[a], off18")       (set-a s1d (tc-abs18)))
(deftricore abs.lha (:since :tc162) (:doc "LHA A[a], off18: A[a] <- off18 << 14")
  (set-a s1d (ash (logior (ash off183 14) (ash off182 10) (ash off181 6) off180) 14)))

;;; ---- Cache management ------------------------------------------------------
;;;
;;; No cache is modelled: memory is always what the last store left, so a writeback has nothing to do, and an
;;; invalidation cannot bring older data back. What stays is the privilege, the addressing mode and its update.

(defmacro def-tc-cache (&rest specs)
  "Each (OP PRIVILEGED SINCE)."
  `(progn
     ,@(loop
         for (op priv since) in specs
         append (loop for (suffix mode) in '((-shortoff :off) (-postinc :post) (-preinc :pre) (-br :br) (-circ :circ))
                      for name = (tc-name :bo op suffix)
                      when (tc-encoding-entry name)
                        collect `(deftricore ,name (:since ,since) (:doc ,(format nil "~A: no cache is modelled" op))
                                   ,@(when priv '((tc-supervisor-only)))
                                   ,(tc-mode-body mode 's2 '(tc-off10)
                                                  (lambda (ea update)
                                                    `(progn ,@(if (eq ea :circ)
                                                                  '((when (>= idx len) (tc-trap :illegal +tin-aln+)))
                                                                  `((the (unsigned-byte 32) ,ea)))
                                                            ,@update nil))))))))
(def-tc-cache
  (cachea-i  t   :tc13)
  (cachea-w  nil :tc13)
  (cachea-wi nil :tc13)
  (cachei-i  t   :tc161)
  (cachei-w  nil :tc131)
  (cachei-wi nil :tc131))
