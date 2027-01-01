;;;; ccos.lisp - DEFCC-OS: what an operating system is to a C compiler, each in its own folder.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (defcc-os NAME (PARENT) property value ...) in src/os/<os>/cc.lisp. A system has what its parent has, and what it
;;;; says itself goes before: Orbis is a FreeBSD of version 9 with macros of its own. The compiler (tools/xcc) has no
;;;; list of systems beside these.
;;;;
;;;;   :names    the words of xcc's --os= (a system without them is there for others to derive from)
;;;;   :triples  the words of Clang's --target= that mean it: the first system that has one of them in the triple
;;;;   :machine  the last part of what -dumpmachine writes
;;;;   :version  the major version, where --target= has no digits after the word
;;;;   :macros   ((NAME VALUE)...), defined before each unit; a VALUE is a string, or a list of strings and :version
;;;;   :macros-64, :macros-c++   the same, for a target with pointers of 64 bits, and in C++
;;;;   :elf t    only for a target whose objects are ELF
;;;;   :wchar n  the bytes of wchar_t, where the system does not take the ABI's; it is unsigned then
;;;;   :link TEXT  why xcc links no program for it (it compiles)
;;;;
;;;; A macro is defined because the command line names the system (or, on Linux, macOS and Windows, because xcc runs
;;;; there and nothing else was named), never because the host has a system that src/os knows.

(defpackage :os.cc
  (:use :cl)
  (:export #:defcc-os #:cc-os-names #:cc-os-field #:cc-os-macros #:+cc-version-mark+))

(in-package :os.cc)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +cc-version-mark+ 1 "the character that stands for the version in the text of the macros")

  (defvar *cc-oses* '() "(name parent . properties), in the order of the declarations")

  (defun cc-os-entry (name)
    (or (assoc name *cc-oses*) (error "src/os: no defcc-os ~A" name)))

  (defun cc-os-names ()
    "the systems that the command line can name"
    (loop for (name nil . plist) in *cc-oses* when (getf plist :names) collect name))

  (defun cc-os-field (name field)
    "the property FIELD of the system NAME, or of the nearest it derives from"
    (loop for n = name then (second (cc-os-entry n)) while n
          do (let ((v (getf (cddr (cc-os-entry n)) field :none))) (unless (eq v :none) (return v)))))

  (defun cc-os-macro-list (name field)
    "the macros FIELD of NAME and of what it derives from, the first system's first; a derived one's value stands"
    (when name
      (let* ((e (cc-os-entry name)) (own (getf (cddr e) field)))
        (append (remove-if (lambda (m) (assoc (first m) own :test #'string=)) (cc-os-macro-list (second e) field))
                own))))

  (defun cc-os-macros (name field)
    "the macros FIELD of NAME as #define lines"
    (apply #'concatenate 'string
           (loop for (macro value) in (cc-os-macro-list name field)
                 collect (format nil "#define ~A ~{~A~}~%" macro
                                 (mapcar (lambda (v) (if (eq v :version) (string (code-char +cc-version-mark+)) v))
                                         (if (listp value) value (list value)))))))

  (defun cc-os-add (name parent plist)
    (when parent (cc-os-entry parent))
    (setq *cc-oses* (append (remove name *cc-oses* :key #'first) (list (list* name parent plist))))))

(defmacro defcc-os (name (&optional parent) &rest plist)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (cc-os-add ',name ',parent ',plist)))

;; no system: the C standard's macros alone
(defcc-os none () :names ("none") :triples ("none" "elf") :machine "elf")
