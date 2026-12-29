;;;; hostmode.lisp - a guest's own float mode on the host's operations, under the host's float control register.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What a guest's singles are on one operation of a mode, and where, is src/core/fpsingle.lisp. Here the selector looks
;;;; for them: the mode is the variant's guard, (host-mode SPEC), and the recompiler gives such a variant only where it
;;;; keeps the register so (src/rec/gen.lisp); elsewhere, and for numbers that are not ordinary, the plan of every
;;;; case stands (the block's cold end). A variant's plans name the host's forms by their own names, and what they
;;;; compute is read off the host table in that mode (HOST-IN-MODE), whose tiles that read the register are made
;;;; there; the search, the proof and the samples all take that table. No guest and no host is named here: the guest's
;;;; side is its DEFFLOAT-MODE and its instruction's own writes, the host's its table's :float-mode (ISA NAME: its
;;;; DEFFLOAT-MODE), :mode-tiles (SPEC -> tiles) and :mode-op-p (does an operation read the register?).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun host-mode-word (spec &optional (host *isel-host*))
    "the value of HOST's (a table) float control register that selects SPEC (FLOAT-MODE-WORD); nil where it has none"
    (let ((names (getf host :float-mode)))
      (and names (float-mode-word (float-mode (first names) (second names)) spec))))

  ;; ---- the host in a mode --------------------------------------------------------------

  (defvar *host-mode-sets* nil "((tiles spec . tiles in the mode) ...): HOST-MODE-TILES' answers")

  (defun host-mode-tiles (tiles spec made reads-p)
    "TILES, a host's, in mode SPEC: those whose operation reads the control register (READS-P) as MADE (SPEC ->
     tiles) has them there, or not at all, the others as they are"
    (let ((hit (find-if (lambda (e) (and (eq (first e) tiles) (equal (second e) spec))) *host-mode-sets*)))
      (if hit
          (cddr hit)
          (let ((out (append (remove-if (lambda (tl) (funcall reads-p (getf tl :op))) tiles) (funcall made spec))))
            (push (list* tiles spec out) *host-mode-sets*)
            out))))

  (defun host-in-mode (host spec)
    "HOST's (a table) table where its control register selects SPEC, its :mode; nil where it has none"
    (let ((made (host-entry host :mode-tiles nil)) (reads-p (host-entry host :mode-op-p nil)))
      (when (and made reads-p (host-mode-word spec host))
        (flet ((in-mode (key)
                 (let ((f (host-entry host key nil)))
                   (list key (and f (lambda () (host-mode-tiles (funcall f) spec made reads-p)))))))
          (append (in-mode :tiles) (and (getf host :search-tiles) (in-mode :search-tiles))
                  ;; tiles of other kinds that read the register, or may: none in a mode
                  (list :mode spec :narrow-tiles nil :wide-tiles (lambda () nil))
                  host)))))

  (defun variant-host (host guards)
    "HOST's table as a variant with GUARDS runs on it"
    (let ((spec (host-mode-guard-spec guards)))
      (cond ((member spec '(nil :any :reset)) host)
            ((host-in-mode host spec))
            (t (error "a variant's (host-mode ~S): this host has no such mode" spec)))))

  (defun writes-read-host-mode-p (writes &optional (host *isel-host*))
    "does a plan of WRITES ((place . plan) ...) hold an operation that reads HOST's float control register?"
    (let ((reads-p (host-entry host :mode-op-p nil)))
      (and reads-p (some (lambda (w) (some reads-p (plan-ops (cdr w)))) writes) t)))

  ;; ---- the search in the guest's own mode ----------------------------------------------

  (defun guest-host-in-mode (isa host)
    "HOST's table in ISA's own float mode; nil where that is no mode of HOST's control register"
    (let ((spec (guest-host-mode isa))) (and spec (host-in-mode host spec))))

  (defun host-mode-search (isa mode-host source items exact search)
    "the variants of ITEMS (MODE-ORDINARY-ITEMS) on MODE-HOST (GUEST-HOST-IN-MODE), whose tiles the pair can use
     SOURCE gives, where they are cheaper than EXACT, the variants of every case; SEARCH (cases) -> variants. First those
     that a zero leaves too, where they are the cheapest: the others are their next case (src/rec/gen.lisp)"
    (with-isel-host (mode-host)
      (flet ((of (plain)
               (let ((cases (mode-ordinary-items items isa (guest-host-mode isa) (funcall source) #'simp plain)))
                 (and cases (funcall search cases)))))
        (let ((vs (of nil)))
          (when (and vs (< (caar vs) (caar exact)))
            (let ((plain (of t))) (if (and plain (< (caar plain) (caar vs))) (append plain vs) vs))))))))
