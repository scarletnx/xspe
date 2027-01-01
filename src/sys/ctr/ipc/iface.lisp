;;;; iface.lisp - the CTR IPC's interfaces as Lisp forms: the generated table, the commands' bodies, the dispatch.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A command is 64 words at the thread's TLS + #x80 [SCARLETNX
;;;; docs/platforms/3ds/ipc.md] [3DBREW "IPC"]: the header (the command's id
;;;; << 16 | its normal words << 6 | its translate words), then the words.
;;;; The reply goes over it: the header, the result in word 1, the outputs.
;;;;
;;;;   (defctr-interface "name" :services ("srv:" ...) :commands ()): an
;;;;     interface (ifaces.lisp, or its service's file). Kept at compile
;;;;     time; its number is its place, from 1 (IFACE-OF).
;;;;   (ctr-alias "service" "interface"): another service name of an interface
;;;;     (APT:U as APT:S).
;;;;   (defctr-command "interface" ID "Name" :args (...) :outs (...)
;;;;     :out-handles (...) body...): a command, its prototype and its body
;;;;     (src/sys/ctr/README.md). The macro lays its words out as ScarletNX's
;;;;     tools/swipc/ctr.inc does ([SCARLETNX]). Its inputs are bound by
;;;;     their names (a u32, a u64, the address of word-sized bytes, the
;;;;     caller's process ID), its outputs are variables of their names, 0 at
;;;;     first; the body's value is the result, and with 0 the outputs are
;;;;     written as the layout says. With no body: IPC-TODO answers it.
;;;;   (defctr-raw-command "interface" id (normal translate) body...): a
;;;;     command with no prototype, written here as ScarletNX writes it in
;;;;     C. The body reads the request with (in WORD) before it writes the
;;;;     reply with (out WORD VALUE); with a result of 0 the header says
;;;;     NORMAL (the result included) and TRANSLATE words.
;;;;   (define-ctr-dispatch): last (kernel/last.lisp): the function from an
;;;;   interface's number and a command's id to its body, and the one from a
;;;;   service's name to its interface.
;;;;
;;;; A declared command with no body, or a command not declared, answers
;;;; success with the result alone, said once (ipc.lisp, IPC-UNKNOWN).

(in-package :sys.ctr.hle)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *ctr-ifaces* nil "((\"Interface\" plist) ...), in their order")
  (defvar *ctr-bodies* nil "((\"Interface\" command-id function) ...)")
  (defvar *ctr-aliases* nil "((\"service\" \"Interface\") ...)")

  (defun ctr-iface-entry (name)
    (or (find name *ctr-ifaces* :key #'first :test #'string=)
        (error "CTR IPC: no interface ~A" name)))

  (defun ctr-iface-number (name)
    (ctr-iface-entry name)
    (+ 1 (position name *ctr-ifaces* :key #'first :test #'string=)))

  (defun ctr-iface-short (name)
    "the interface's name for its functions: after the last ::, without _wire"
    (let ((p 0) (s name) (w nil))
      (dotimes (i (- (length name) 1))
        (when (and (char= (char name i) #\:) (char= (char name (1+ i)) #\:)) (setq p (+ i 2))))
      (setq s (subseq name p))
      (setq w (search "_wire" s))
      (string-upcase (if w (subseq s 0 w) s))))

  (defun ctr-command (name cmd)
    (or (find (symbol-name cmd) (getf (second (ctr-iface-entry name)) :commands)
              :key (lambda (c) (symbol-name (second c))) :test #'string=)
        (error "CTR IPC: no command ~A in ~A" cmd name)))

  (defun ctr-arg-get (arg key) (getf (nthcdr 4 arg) key))

  (defun ctr-body-add (name id fn)
    (setq *ctr-bodies* (append (remove-if (lambda (b) (and (string= (first b) name) (= (second b) id)))
                                          *ctr-bodies*)
                               (list (list name id fn)))))

  (defun ctr-has-body (name id)
    (find-if (lambda (b) (and (string= (first b) name) (= (second b) id))) *ctr-bodies*)))

(defmacro defctr-interface (name &rest plist)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (unless (find ,name *ctr-ifaces* :key #'first :test #'string=)
       (setq *ctr-ifaces* (append *ctr-ifaces* (list (list ,name ',plist)))))
     nil))

(defmacro ctr-alias (service name)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (unless (find ,service *ctr-aliases* :key #'first :test #'string=)
       (setq *ctr-aliases* (append *ctr-aliases* (list (list ,service ,name)))))
     nil))

(defmacro iface-of (name) (ctr-iface-number name))

;; the request's words and the reply's: *CB* is the command buffer's address (ipc.lisp)
(defmacro in (word) `(rd32 (+ *cb* ,(if (integerp word) (* 4 word) `(* 4 ,word)))))
(defmacro out (word value) `(wr32 (+ *cb* ,(if (integerp word) (* 4 word) `(* 4 ,word))) ,value))

;;; ---- DEFCTR-COMMAND: a command's prototype, its layout and its body ------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ctr-lisp-name (in)
    "a C name as a Lisp one, as ScarletNX's tools/swipc writes it: GetServiceHandle get-service-handle"
    (let ((out nil) (n (length in)))
      (dotimes (i n)
        (let ((c (char in i)) (prev (if (> i 0) (char in (1- i)) #\Space))
              (next (if (< (1+ i) n) (char in (1+ i)) #\Space)))
          (if (char= c #\_)
              (when (and out (char/= (car out) #\-)) (push #\- out))
              (progn
                (when (and (upper-case-p c) (> i 0) (char/= (car out) #\-)
                           (or (lower-case-p prev) (digit-char-p prev) (and (upper-case-p prev) (lower-case-p next))))
                  (push #\- out))
                (push (char-downcase c) out)))))
      (coerce (nreverse out) 'string)))

  (defun ctr-cname (var) (string-downcase (substitute #\_ #\- (symbol-name var))))

  (defun ctr-type-words (iface name spec)
    "(KIND WORDS SIZE) of a CTR argument's type: u32, u64, pid, (bytes N)"
    (cond ((and (symbolp spec) (string= (symbol-name spec) "U32")) (list :u32 1 4))
          ((and (symbolp spec) (string= (symbol-name spec) "U64")) (list :u64 2 8))
          ((and (symbolp spec) (string= (symbol-name spec) "PID")) (list :pid 0 0))
          ((and (consp spec) (string= (symbol-name (first spec)) "BYTES")
                (> (second spec) 0) (<= (second spec) 240) (= (mod (second spec) 4) 0))
           (list :bytes (/ (second spec) 4) (second spec)))
          (t (error "CTR IPC: ~A ~A: the type ~S (u32, u64, pid in, (bytes N) of whole words)" iface name spec))))

  (defun ctr-command-entry (iface id name plist)
    "the table's entry of (DEFCTR-COMMAND IFACE ID NAME . PLIST), laid out as ScarletNX's tools/swipc/ctr.inc
     lays a CTR command out: the normal words in their order from word 1 (word 2 in the reply, after the
     result), a pid as a translate descriptor and its word after them, the handles out after the reply's normal
     words, one descriptor for each run of handles of one kind"
    (let ((ni 0) (no 0) (pid 0) (to 0) (args nil) (prev -1) (hs (getf plist :out-handles)))
      (when (> id 65535) (error "CTR IPC: ~A ~A: the id holds 16 bits" iface name))
      (dolist (a (getf plist :args))
        (let ((ty (ctr-type-words iface name (second a))))
          (if (eq (first ty) :pid)
              (progn (when (> pid 0) (error "CTR IPC: ~A ~A: one pid at most" iface name))
                     (setq pid 1)
                     (push (list (first a) (ctr-cname (first a)) :in :pid :word :pid) args))
              (progn (push (append (list (first a) (ctr-cname (first a)) :in (first ty))
                                   (when (eq (first ty) :bytes) (list :size (third ty)))
                                   (list :word (1+ ni)))
                           args)
                     (incf ni (second ty))))))
      (dolist (a (getf plist :outs))
        (let ((ty (ctr-type-words iface name (second a))))
          (when (eq (first ty) :pid) (error "CTR IPC: ~A ~A: a pid out" iface name))
          (push (append (list (first a) (ctr-cname (first a)) :out (first ty))
                        (when (eq (first ty) :bytes) (list :size (third ty)))
                        (list :word (+ no 2)))
                args)
          (incf no (second ty))))
      (loop for rest on hs
            do (let* ((h (first rest)) (move (if (string= (symbol-name (second h)) "MOVE") 1 0)) (new (/= prev move)))
                 (when new (incf to))
                 (let ((off to))
                   (incf to)
                   (push (append (list (first h) (ctr-cname (first h)) :out :handle :move move :word (+ no 2 off))
                                 (when new
                                   (let ((count (or (position-if (lambda (o) (/= move (if (string= (symbol-name (second o)) "MOVE") 1 0)))
                                                                 rest)
                                                    (length rest))))
                                     (list :desc-word (+ no 1 off) :desc (logior (ash (1- count) 26) (if (= move 1) 16 0))))))
                         args))
                 (setq prev move)))
      (when (or (> ni 63) (> (1+ no) 63) (> to 63) (> (+ 1 ni (* 2 pid)) 64) (> (+ 2 no to) 64))
        (error "CTR IPC: ~A ~A: more than 64 command words" iface name))
      (list* id (intern (string-upcase (ctr-lisp-name name)) :sys.ctr.hle) name
             :normal ni :translate (* 2 pid) :reply-normal (1+ no) :reply-translate to
             (list :args (mapcar (lambda (a) (if (eq (getf (nthcdr 4 a) :word) :pid)
                                                 (list (first a) (second a) :in :pid :word (+ ni 2))
                                                 a))
                                 (nreverse args))))))

  (defun ctr-add-command (iface entry)
    (let* ((e (ctr-iface-entry iface)) (cmds (getf (second e) :commands)) (old (find (first entry) cmds :key #'first)))
      (cond ((null old)
             (setf (second e) (copy-list (second e))
                   (getf (second e) :commands) (append cmds (list entry))))
            ((not (equal old entry)) (error "CTR IPC: ~A: command ~D is declared twice" iface (first entry))))))

  (defun ctr-service-form (name entry body)
    "the function of command ENTRY's body BODY"
    (let* ((id (first entry))
           (cmd (second entry))
           (plist (nthcdr 3 entry))
           (args (getf plist :args))
           (fn (intern (format nil "IPC-~A-~A" (ctr-iface-short name) (symbol-name cmd)) :sys.ctr.hle))
           (ins (remove-if-not (lambda (a) (eq (third a) :in)) args))
           (outs (remove-if-not (lambda (a) (eq (third a) :out)) args))
           (var (lambda (a) (intern (symbol-name (first a)) :sys.ctr.hle)))
           (res (gensym "R")))
      (ctr-body-add name id fn)
      `(defun ,fn ()
         (let (,@(mapcar (lambda (a)
                           (let ((w (* 4 (ctr-arg-get a :word))))
                             (list (funcall var a)
                                   (ecase (fourth a)
                                     (:u32 `(rd32 (+ *cb* ,w)))
                                     (:u64 `(rd64 (+ *cb* ,w)))
                                     (:bytes `(+ *cb* ,w))
                                     (:pid `(rd32 (+ *cb* ,w)))))))
                         ins)
               ,@(mapcar (lambda (a) (list (funcall var a) 0)) outs))
           (declare ,@(mapcar (lambda (a) `(type ,(if (eq (fourth a) :u64) 'u64 'u32) ,(funcall var a)))
                              (append ins outs))
                    (ignorable ,@(mapcar var (append ins outs))))
           (let ((,res (progn ,@body)))
             (declare (type u32 ,res))
             (if (= ,res 0)
                 (progn
                   (wr32 *cb* ,(logior (ash id 16) (ash (getf plist :reply-normal) 6) (getf plist :reply-translate)))
                   (wr32 (+ *cb* 4) 0)
                   ,@(mapcan (lambda (a)
                               (let ((w (* 4 (ctr-arg-get a :word))) (v (funcall var a)))
                                 (ecase (fourth a)
                                   (:u32 `((wr32 (+ *cb* ,w) ,v)))
                                   (:u64 `((wr64 (+ *cb* ,w) ,v)))
                                   (:handle
                                    (append (when (ctr-arg-get a :desc-word)
                                              `((wr32 (+ *cb* ,(* 4 (ctr-arg-get a :desc-word))) ,(ctr-arg-get a :desc))))
                                            `((wr32 (+ *cb* ,w) ,v)))))))
                             outs))
                 (ipc-error ,res))
             ,res))))))

(defmacro defctr-command (iface id name &rest plist-and-body)
  "the command ID, named NAME, of the interface IFACE (strings): the keyword plist of its prototype, then its body
   (none: answered with success and the result alone, said once). The plist:
     :args ((VAR u32|u64|pid|(bytes N)) ...)   the request's words, in their order; one pid at most
     :outs ((VAR u32|u64|(bytes N)) ...)       the reply's words after the result, in their order
     :out-handles ((VAR copy|move) ...)        the handles out
   The body sees each input by its name (a u32, a u64, the address of the bytes, the caller's process id), each
   output as a variable of its name at 0; its value is the result, and with 0 the outputs are written."
  (let ((plist nil) (body plist-and-body))
    (loop while (and body (keywordp (first body)))
          do (setq plist (append plist (list (first body) (second body))) body (cddr body)))
    (let ((entry (ctr-command-entry iface id name plist)))
      (ctr-add-command iface entry)
      (if body `(progn ,(ctr-service-form iface entry body) nil) nil))))

(defmacro defctr-raw-command (name id (normal translate) &body body)
  (let ((fn (intern (format nil "IPC-~A-~A" (ctr-iface-short name) id) :sys.ctr.hle))
        (res (gensym "R")))
    (ctr-iface-entry name)
    (ctr-body-add name id fn)
    `(defun ,fn ()
       (let ((,res (progn ,@body)))
         (declare (type u32 ,res))
         (if (= ,res 0)
             (progn (wr32 *cb* ,(logior (ash id 16) (ash normal 6) translate)) (wr32 (+ *cb* 4) 0))
             (ipc-error ,res))
         ,res))))

(defmacro define-ctr-dispatch ()
  (let ((cmd (gensym "CMD")) (n 0) (iface-cases nil) (name-cases nil) (say-cases nil))
    (dolist (f *ctr-ifaces*)
      (incf n)
      (let ((name (first f)) (plist (second f)) (cases nil) (k n))
        (dolist (b *ctr-bodies*)
          (when (string= (first b) name) (push `(,(second b) (,(third b))) cases)))
        (dolist (c (getf plist :commands))
          (unless (ctr-has-body name (first c)) (push `(,(first c) (ipc-todo ,k ,cmd)) cases)))
        (push `(,k (case ,cmd ,@(nreverse cases) (t (ipc-unknown ,k ,cmd)))) iface-cases)
        (dolist (s (getf plist :services))
          (push `((and (= len ,(length s)) (bytes= ea ,s)) ,k) name-cases))
        (push `(,k (host-write-string ,(or (first (getf plist :services)) name))) say-cases)))
    (dolist (a *ctr-aliases*)
      (push `((and (= len ,(length (first a))) (bytes= ea ,(first a))) ,(ctr-iface-number (second a))) name-cases))
    `(progn
       (defun ctr-dispatch (iface ,cmd)
         (declare (type u32 iface ,cmd))
         (case iface
           ,@(nreverse iface-cases)
           (t (ipc-unknown iface ,cmd))))
       (defun ctr-service-iface (ea len)
         "the interface of the service named by the LEN bytes at EA, 0 for none the kit has"
         (declare (type u32 ea len))
         (cond ,@(nreverse name-cases)
               (t 0)))
       (defun ctr-iface-say (iface)
         "write the first service name of interface IFACE"
         (declare (type u32 iface))
         (case iface
           ,@(nreverse say-cases)
           (t (host-write-string "?")))
         nil))))
