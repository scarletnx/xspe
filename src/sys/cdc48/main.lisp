;;;; main.lisp - the CDC 1604 and 3000 series as a multi-model program: kit [options] IMAGE.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; IMAGE is an octal core image (loader.lisp). --model chooses the hardware model (cdc1604,
;;;; cdc3300, or cdc3600). The typewriter types on the console; the paper tape's and the cards'
;;;; bytes are files. The run ends at a stop (exit status 0, the registers said), or as a fault
;;;; at an instruction refused. A "frame" is a slice of +SLICE+ instructions. No display: it runs
;;;; as with --no-gpu.

(defpackage :sys.cdc48.main
  (:use :cl :core :lib :isa.cdc48 :sys.cdc48 :run))

(in-package :sys.cdc48.main)

(declaim (type u32 *opt-model* *opt-org* *opt-start* *opt-bank* *opt-keys* *opt-input* *opt-cards* *opt-dump*))
(defparameter *opt-model* 0)
(defparameter *opt-org* 0)
(defparameter *opt-start* #xFFFFFFFF)
(defparameter *opt-bank* 0)
(defparameter *opt-keys* 1)
(defparameter *opt-input* arg-none)
(defparameter *opt-cards* arg-none)
(defparameter *opt-dump* #xFFFFFFFF)

(define-machine-options
    "IMAGE: a CDC 1604 or 3000-series core image, octal 48- or 24-bit words (\"@OOOOOO\" sets 18-bit origin on 3300/3600, \"*\" comments)"
  (:word "--model" *opt-model* "MODEL" "hardware model: cdc1604, cdc3300 or cdc3600 (default cdc1604)" ("cdc1604" "cdc3300" "cdc3600"))
  (:number "--org" *opt-org* "ADDR" "word address of IMAGE's first word in decimal (default 0)" :range (0 262143))
  (:number "--start" *opt-start* "ADDR" "15-bit word address (in --bank on 3300/3600) where execution starts (default: low 15 bits of --org)" :range (0 32767))
  (:number "--bank" *opt-bank* "N" "initial Instruction/Operand bank 0..7 (3300 and 3600; default 0)" :range (0 7))
  (:number "--keys" *opt-keys* "N" "console switches: bits 0-2 jump keys 1-3, bits 3-5 stop keys 1-3 (default 1)" :range (0 63))
  (:path "--input" *opt-input* "FILE" "paper tape reader input bytes (default: none)")
  (:path "--cards" *opt-cards* "FILE" "card reader input deck bytes (3300 and 3600; default: none)")
  (:number "--dump" *opt-dump* "ADDR" "at the end: print 8 words from ADDR in octal (default: none)" :range (0 262143)))

(defconstant +slice+ 100000)
(defconstant +text-buf+ #x01000000)       ; a file's bytes, above core
(defconstant +text-room+ #x00F00000)

(define-state :packages (:sys.cdc48 :sys.cdc48.main :dev.bus.cdcchan :dev.storage.cdc6681 :dev.io.cdccon :dev.io.ttysimh)
              :variables (*state-version*))
(define-state-version 1)          ; 0: the states of the three machines when each had its own package

(defun apply-options ()
  (set-active-model-index cdc48hw (wrap 8 *opt-model*))
  (setq *fmt-verbose* (min *opt-log* 3)
        *opt-no-gpu* 1
        *tty-host-echo* 1)
  nil)

;; the virtual clock: the nominal instruction's microseconds
(define-machine-counters :frames *slices* :insns *insns*
                         :clock (* *insns* (cdc48-usec))
                         :loaded ((apply-options)))

(defun machine-peek (address)
  "low 32 bits of the word at core address ADDRESS"
  (declare (type u32 address))
  (if (< address (cdc48-mwords)) (wrap 32 (core-word address)) 0))

;; P is a word's address: with 48-bit words the processor counts their halves
(defun p-word ()
  (the u32 (if (= (cdc48-word-bits) 48) (ash (cdc48-pc *cpu*) -1) (cdc48-pc *cpu*))))

(define-machine-files "cdc48" (+text-buf+ +text-room+)
  :before ((apply-options) (clear-core))
  :image (load-octal-bytes *opt-org*)
  :streams (("--input" *opt-input* 1024 pt-load-bytes)
            ("--cards" *opt-cards* 1024 card-load-bytes))
  :loaded (*loaded* "words")
  :after ((power-on 0 (if (= *opt-start* #xFFFFFFFF) (logand *opt-org* #x7FFF) *opt-start*)
                    (wrap 8 *opt-keys*) (wrap 8 *opt-bank*))))

(define-machine-frame cpu-run nil nil *insn-limit* :slice (+slice+ *slices*)
  :ends ((:fault (/= (cdc48-exc *cpu*) 0)
                 "cdc48: instruction refused at P " (hex (p-word) 4)
                 " (refusal " (udec (cdc48-refused *cpu*)) ")")
         (:exit (/= (cdc48-stop *cpu*) +stop-run+))))

(defun registers ()
  (when (>= *fmt-verbose* 0)
    (cdc48-write-model-name)
    (host-write-string ": ")
    (when (/= (cdc48-paged-p) 0)
      (host-write-string "RELOC ") (write-oct (cdc48-reloc *cpu*) 1) (host-write-string " "))
    (when (/= (cdc48-banked-p) 0)
      (host-write-string "IB ") (write-oct (cdc48-ib *cpu*) 1)
      (host-write-string " OB ") (write-oct (cdc48-ob *cpu*) 1) (host-write-string " "))
    (host-write-string "P ") (write-oct (p-word) 5)
    (let ((digits (cdc48-octal-digits)))
      (declare (type u32 digits))
      (host-write-string " A ") (write-oct (aref (isa.cdc48::cdc48-r *cpu*) 0) digits)
      (host-write-string " Q ") (write-oct (aref (isa.cdc48::cdc48-r *cpu*) 1) digits))
    (host-write-string " B1 ") (write-oct (aref (cdc48-b *cpu*) 1) 5)
    (host-write-string " B2 ") (write-oct (aref (cdc48-b *cpu*) 2) 5)
    (when (>= (cdc48-shown-b) 3)
      (host-write-string " B3 ") (write-oct (aref (cdc48-b *cpu*) 3) 5))
    (host-newline))
  nil)

(defun machine-status ()
  (say 0 "ok slice " (udec (machine-frames)) " insns " (udec (machine-insns)))
  (registers))

(defun machine-summary (real-us)
  (declare (type u64 real-us) (ignorable real-us))
  (say 1 "run: instructions " (udec (machine-insns)))
  (registers)
  (unless (= *opt-dump* #xFFFFFFFF)
    (let ((mw (cdc48-mwords)) (digits (cdc48-octal-digits)))
      (declare (type u32 mw digits))
      (say-on 0 "words")
      (dotimes (i 8)
        (let ((a (+ *opt-dump* i)))
          (declare (type u32 a))
          (when (< a mw) (say-on 0 " " (oct (core-word a) digits)))))
      (host-newline)))
  nil)

(define-machine-entry)
