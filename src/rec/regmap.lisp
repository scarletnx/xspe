;;;; regmap.lisp - the host register map mechanism of recompiled code.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One table per guest says what every host register is for inside its
;;;; recompiled code (docs/rec.md); (define-regmap guest table :state type)
;;;; installs it for the guest GUEST (a keyword, as define-rec-guest names
;;;; it), checks it, and makes the run-time tables the emitter reads. The host
;;;; is x86-64 or IA-32 (src/isel/host-x86.lisp's family): the table's :host
;;;; says which. Guests that share a build (the PS3's PPU and SPU) share the
;;;; roles every block's trampolines use (:membase, :context, :scratch,
;;;; :vec-scratch): a second guest's table that differs there is refused, with
;;;; both; each keeps its own aliases (src/rec/guest.lisp), and the map's
;;;; other keys below are the first guest's. Roles:
;;;;
;;;;   :membase    guest memory: the base of the flat mapping of the guest's
;;;;               address space (a one-level page table); loads and stores
;;;;               are [membase + address]
;;;;   :context    the runtime context: the guest state struct; guest
;;;;               registers that are not hot live there
;;;;   :gpr-alias  hot guest GPRs of a block, chosen per block by use count
;;;;   :stack-host the host address of the guest's stack pointer (guest
;;;;               memory's base plus the pointer's offset in the RAM its stack
;;;;               lives in), where the machine declares a well-behaved stack
;;;;               (XSPE_MACHINE_ABI, XSPE_MACHINE_STACK_RAM): an access at a
;;;;               fixed offset from the guest's stack pointer is one host
;;;;               access at that offset from it. Which host register is the
;;;;               two ABIs' fact (REGMAP-STACK-HOST), not the map's choice
;;;;   :vec-scratch  pinned for x86 forms that need a fixed vector operand
;;;;   :vec-alias  hot guest vector registers (none until vec.lisp keeps one)
;;;;   :scratch    the allocator's temporaries, dead at the end of each
;;;;               guest instruction, taken in this order (the caller-saved
;;;;               first: a block saves rbx and rbp only when it needs that
;;;;               many); rax and rdi are also the call sequence's. A
;;;;               register also in :gpr-alias is a temporary in a block
;;;;               whose instructions need that many at once, else an alias
;;;;               (emit.lisp, rec-choose-hot)
;;;;   :gpr-bits   (not a role) the width of a guest GPR in its state struct,
;;;;               64 when absent; a narrower one is loaded zero-extended
;;;;   :pc-bits    (not a role) the width of its pc and npc, 64 when absent
;;;;   :slot-shift (not a role) the block table hashes the block's key from
;;;;               this bit (the instructions' alignment; 2 when absent: words)
;;;;   :slot-bits  (not a role) the block table has 2^this slots, 21 bytes
;;;;               each (block.lisp); 20 when absent (21 MiB)
;;;;   :host       (not a role) :x86-64 (when absent) or :i386: the register
;;;;               names, the forms' widths and the calling convention (SysV
;;;;               AMD64: arguments in rdi, rsi; cdecl: on the stack)
;;;;   :gprs       (not a role) the guest GPR numbers the emitter places, 32
;;;;               when absent (a VR4300's or a PPU's on IA-32: 64, two
;;;;               halves each; a guest's own map's, for its context)
;;;;   :held       (not a role) the first this many of them host registers
;;;;               may hold; all of them when absent (the C bitcode's 256:
;;;;               the dirty mask has a bit per alias register, not per GPR).
;;;;               The rest are read and written in the state
;;;;
;;;; On IA-32 there are 7 registers: no membase (a guest address's host
;;;; offset is the displacement's base, HOST-EA's window, or an access is a
;;;; call: the machine's bus), and the call sequence's registers are EAX
;;;; (the result) and those cdecl lets a callee clobber, EAX ECX EDX.

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defvar *rec-regmap* nil "the first guest's register map: ((role register...) ...), its shared roles every guest's")
  (defvar *rec-regmaps* nil "((guest . map) ...), in the order the guests declared them")
  (defvar *rec-guest-states* nil "((guest . state type) ...): each guest's state, whose DEFREGS and DEFCONTROL it is")

  (defparameter *rec-shared-roles* '(:membase :context :scratch :vec-scratch)
    "the roles every guest's blocks share: the trampolines and the emitter use them")


  (defun regmap-value (key default)
    "the guest's value KEY of the map (:gpr-bits: the width of its GPRs in
     its state, :pc-bits: of its pc and npc), DEFAULT when it gives none"
    (let ((e (assoc key *rec-regmap*))) (if e (second e) default)))

  (defun rec-host-key () (regmap-value :host :x86-64))

  (defun rec-i386-p () (eq (rec-host-key) :i386))

  (defun rec-a64-p () (eq (rec-host-key) :a64))

  (defun host-gpr-names ()
    "the host's general registers by number: its ISA's (src/core/abi.lisp, DEFABI-ISA)"
    (abi-isa-names (abi (host-abi) :isa) :gprs))

  (defun host-abi ()
    "the host's calling convention (src/core/abi.lisp): System V AMD64, System V i386 (cdecl), AAPCS64"
    (abi-of-host (rec-host-key)))

  (defun host-callee-saved ()
    "what a called C function must preserve: the host ABI's callee-saved registers (on A64 X19 to X28: X29, the
     frame pointer, and X30, the link register, are the frame's, emita64.lisp)"
    (abi (host-abi) :callee-saved))

  (defun host-reg-number (name)
    "the encoding number of host register NAME (a GPR or an xmm)"
    (let ((s (symbol-name name)))
      (or (position s (host-gpr-names) :test #'string=)
          (and (> (length s) 3) (string= (subseq s 0 3) "XMM") (parse-integer s :start 3))
          (error "~S is not a register of the host ~(~A~)" name (rec-host-key)))))

  ;; The guest's stack pointer in a host register (docs/rec.md, "Host registers"; docs/relaxations.md, "The guest
  ;; stack is always ours"). A host has two registers its ABI gives the stack: the stack pointer, and the frame
  ;; pointer, which the ABI lets code omit (:fp-optional): blocks keep no frame, so it is free. The host's stack
  ;; pointer holds the guest's only where blocks run their host calls (the interpreter's steps, the machine's
  ;; devices) on a stack of the host's own, switched around each: no emitter does yet, so it is the host's frame
  ;; pointer, which the host ABI also makes callee-saved, so that it lives across those calls. A guest whose ABI
  ;; or whose machine declares no stack the recompiler addresses directly has none.
  (defun regmap-stack-host (host)
    "the host register (a name) that holds the guest stack pointer's host address on HOST (:x86-64 :i386 :a64), nil
     when the build's machine declares no direct stack or the host ABI frees no register for it"
    (let ((guest (abi-of-build)) (ram (getf (find-model 'build nil) :stack-ram)) (h (abi-of-host host)))
      (and guest ram (abi guest :sp) (abi h :fp-optional)
           (member (abi h :fp) (abi h :callee-saved) :test #'string=)
           (abi h :fp))))

  (defun guest-regmap (guest)
    (or (cdr (assoc guest *rec-regmaps*)) (error "no register map for the guest ~S (define-regmap)" guest)))

  (defun guest-regmap-numbers (guest role)
    (mapcar #'host-reg-number (cdr (assoc role (guest-regmap guest)))))

  (defun state-slot (state accessor)
    "the slot of STATE's struct that ACCESSOR (STATE-SLOT) reads"
    (let ((s (symbol-name accessor)) (p (concatenate 'string (symbol-name state) "-")))
      (unless (and (> (length s) (length p)) (string= p (subseq s 0 (length p))))
        (error "~S is not an accessor of ~S" accessor state))
      (intern (subseq s (length p)) (symbol-package state))))

  (defun guest-context (guest)
    "what the emitter reads of GUEST, from its declarations: its GPR file
     (DEFREGS :role :gpr; held in host GPRs only when 64 bits wide or less:
     :gprs is then its count, else 0; :held the first of them host registers
     may hold, the map's :held or all), the file named FPR if there is one,
     its pc and npc (DEFCONTROL; slots the smallest unsigned of :addr-width
     bits) and its map's aliases"
    (let* ((state (or (cdr (assoc guest *rec-guest-states*))
                      (error "the guest ~S has no :state (define-regmap)" guest)))
           (gpr (or (find :gpr (find-regs state) :key #'rf-role)
                    (error "~S declares no register file of role :gpr (DEFREGS)" state)))
           (width (rf-width gpr))
           (fpr (regs-file state 'fpr nil))
           (c (find-control state))
           (aw (getf c :addr-width))
           ;; a map that holds a register as halves (:gprs, :gpr-bits: the PPU on IA-32) says so itself
           (map (cdr (assoc guest *rec-regmaps*)))
           (mgprs (second (assoc :gprs map)))
           (mheld (second (assoc :held map)))
           (mbits (second (assoc :gpr-bits map)))
           (gprs (cond (mgprs) ((<= width 64) (rf-count gpr)) (t 0))))
      (unless (integerp width) (error "~S's GPR file has a width of the model's (~S): not yet" state width))
      (when (and mheld (not (and (integerp mheld) (<= 0 mheld gprs))))
        (error "the map of ~S gives :held ~S: host registers hold at most its ~D GPRs" guest mheld gprs))
      (list :state state
            :gprs gprs
            :held (or mheld gprs)
            :vgprs (if (= (or mbits width) 128) (rf-count gpr) 0)
            :gpr-bytes (floor (or mbits width) 8)
            :gpr-slot (state-slot state (rf-slot gpr))
            :fpr-slot (and fpr (state-slot state (rf-slot fpr)))
            :pc-slot (state-slot state (car (getf c :pc)))
            :npc-slot (state-slot state (car (getf c :npc)))
            :pc-bytes (cond ((<= aw 8) 1) ((<= aw 16) 2) ((<= aw 32) 4) (t 8))
            :insn-bytes (getf c :insn-bytes)
            :aliases (guest-regmap-numbers guest :gpr-alias))))

  (defun regmap (role)
    (or (cdr (assoc role *rec-regmap*)) (error "no register has role ~S" role)))

  (defun regmap-opt (role)
    "the registers of ROLE, nil when the map gives it none"
    (cdr (assoc role *rec-regmap*)))

  (defvar *rec-statics* nil
    "the guest's static values besides its fields and PC, which its plans
     and guards name, as ((symbol form) ...): FORM, a run-time global the
     translator sets, gives the value when an instruction is translated
     (AArch32's ITSTATE)")

  (defvar *rec-note-slots* nil
    "the state slots whose field writes and reads the emitters' count pass
     notes (emit.lisp, REC-NOTE-FIELD-WRITE), as their plans name them:
     AArch32's CPSR, whose flags its glue follows through a block")

  (defun regmap-numbers (role) (mapcar #'host-reg-number (regmap role)))

  (defun regmap-numbers-opt (role) (mapcar #'host-reg-number (regmap-opt role)))

  ;; the map's invariants: the GPR roles do not overlap, the stack pointer
  ;; has none, the call sequence's registers are scratch (x86-64: rax, the
  ;; callee's address and the result, and rdi, the argument; IA-32: EAX
  ;; ECX EDX, which a cdecl callee may clobber)
  (defun check-regmap ()
   ;; a guest may have no GPR aliases (its GPRs wider than a host register)
   ;; a register may be both an alias and a scratch one: the block's need of temporaries decides
   ;; which it is (emit.lisp, rec-choose-hot)
   (let ((gprs (append (regmap-opt :membase) (regmap :context) (regmap-opt :stack-host)
                       (remove-if (lambda (r) (member (symbol-name r) (mapcar #'symbol-name (regmap :scratch))
                                                      :test #'string=))
                                  (regmap-opt :gpr-alias))
                       (regmap :scratch))))
    (unless (member (rec-host-key) (abi-hosts))
      (error "*rec-regmap*: no host ~S (the hosts: the ISAs of the ABIs that declare :host, ~{~S~^ ~})"
             (rec-host-key) (abi-hosts)))
    (unless (or (rec-i386-p) (regmap-opt :membase))
      (error "*rec-regmap*: a ~(~A~) map needs a membase" (rec-host-key)))
    (unless (= (length (remove-duplicates (mapcar #'symbol-name gprs) :test #'string=)) (length gprs))
      (error "*rec-regmap*: a GPR has two roles"))
    (when (member (abi (host-abi) :sp) gprs :key #'symbol-name :test #'string=)
      (error "*rec-regmap*: the stack pointer has a role"))
    ;; A64: X0 is the calls' argument and result, X16 and X17 the emitter's (the ABI's veneer registers), X18
    ;; the platform's, X29 and X30 the frame's (emita64.lisp): no role
    (when (rec-a64-p)
      (dolist (r (list* "X0" (abi (host-abi) :fp) (abi (host-abi) :link) (abi-fixed-regs (host-abi))))
        (when (member r gprs :key #'symbol-name :test #'string=)
          (error "*rec-regmap*: ~A has a role, and an A64 block keeps it for itself (emita64.lisp)" r))))
    (dolist (r (cond ((rec-i386-p) '("EAX" "ECX" "EDX")) ((rec-a64-p) nil) (t '("RAX" "RDI"))))
      (unless (member r (regmap :scratch) :key #'symbol-name :test #'string=)
        (error "*rec-regmap*: ~A must be scratch" r)))
    (when (< (length (regmap :scratch)) (if (rec-i386-p) 3 6))
      (error "*rec-regmap*: plans need at least ~D scratch registers" (if (rec-i386-p) 3 6))))))

(defmacro rec-reg (role &optional (i 0))
  "the number of the I-th register of ROLE (a constant)"
  (nth i (regmap-numbers role)))

(defmacro rec-ngprs ()
  "the guest GPR numbers the emitter places (a constant: 32, or 64 for
   registers in two halves)"
  (regmap-value :gprs 32))

(defmacro rec-nvgprs ()
  "the guest 128-bit GPR count, or 0 when its GPRs are narrower than 128 bits"
  (let* ((first (caar *rec-regmaps*))
         (state (and first (cdr (assoc first *rec-guest-states*)))))
    (if state
        (getf (guest-context first) :vgprs)
        0)))

(defmacro rec-word-bytes ()
  "the bytes of a host register (8 on x86-64, 4 on IA-32)"
  (if (rec-i386-p) 4 8))

(defmacro rec-gpr-bits ()
  "the width of a guest GPR in its state (a constant)"
  (regmap-value :gpr-bits 64))

(defmacro rec-slot-shift ()
  "the block table hashes a block's key from this bit on (the alignment of
   an instruction; 2 when the map gives none)"
  (regmap-value :slot-shift 2))

(defmacro rec-slot-bits ()
  "the block table has 2^this slots (a constant): a fact of the host's
   memory (the map's :slot-bits; 20 when it gives none). Each slot takes 21
   bytes (block.lisp)"
  (regmap-value :slot-bits 20))

(defmacro rec-pc-bits ()
  "the width of the guest's pc and npc in its state (a constant)"
  (regmap-value :pc-bits 64))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun install-regmap (guest table)
    "TABLE as GUEST's map: checked, and its shared roles those of the guests
     before it -> t for the first guest (whose map gives the shared tables)"
    (let ((first (or (null *rec-regmaps*) (eq (caar *rec-regmaps*) guest))))
      ;; a guest installed again (at load, after its expansion) keeps its place
      (let ((*rec-regmap* table)) (check-regmap))
      (unless first
        (dolist (role *rec-shared-roles*)
          (unless (equal (mapcar #'symbol-name (cdr (assoc role table)))
                         (mapcar #'symbol-name (cdr (assoc role (cdar *rec-regmaps*)))))
            (error "define-regmap: ~S gives ~S the registers ~S, ~S gives it ~S: guests in one build share it"
                   guest role (cdr (assoc role table)) (caar *rec-regmaps*) (cdr (assoc role (cdar *rec-regmaps*)))))))
      (if (assoc guest *rec-regmaps*)
          (setf (cdr (assoc guest *rec-regmaps*)) table)
          (setq *rec-regmaps* (append *rec-regmaps* (list (cons guest table)))))
      (when first (setq *rec-regmap* table))
      first)))

(defmacro define-regmap (guest table &key state)
  "install TABLE as the register map of GUEST, whose state type is STATE,
   check it; the first guest's makes the run-time tables of the shared roles"
  (let ((first (install-regmap guest table)))
    (setf *rec-guest-states* (cons (cons guest state) (remove guest *rec-guest-states* :key #'car)))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (install-regmap ',guest ',table)
         (setf *rec-guest-states* (cons (cons ',guest ',state) (remove ',guest *rec-guest-states* :key #'car))))
       ,@(when first '((define-regmap-tables))))))

(defmacro define-regmap-tables ()
  (let ((scratch (regmap-numbers :scratch)))
    `(progn
       (defconstant +rec-nscratch+ ,(length scratch))
       ;; a bit per scratch register, to tell a temporary from an alias
       (defconstant +rec-scratch-mask+ ,(reduce #'logior (mapcar (lambda (r) (ash 1 r)) scratch)))
       ;; the callee-saved registers the trampoline saves, in push order
       (declaim (type (simple-array u8 (,(length (host-callee-saved)))) *rec-saved*)
                (type (simple-array u8 (,(length scratch))) *rec-scratch*))
       (defparameter *rec-saved*
         (make-array ,(length (host-callee-saved)) :element-type '(unsigned-byte 8)
                     :initial-contents ',(mapcar (lambda (s) (position s (host-gpr-names) :test #'string=))
                                                 (host-callee-saved))))
       (defparameter *rec-scratch*
         (make-array ,(length scratch) :element-type '(unsigned-byte 8) :initial-contents ',scratch)))))

