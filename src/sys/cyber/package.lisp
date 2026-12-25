;;;; package.lisp - the SYS.CYBER package: the mainframe of the CDC 6000 and Cyber 170 series around its PPs and CP.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What the 6600, the Cyber 175 and the 170-865 share (src/sys/cyber/README.md):
;;;; central memory, the barrel of PPs (src/isa/cdc12), the central processor
;;;; (src/isa/cdc60), the channels with their equipment, the deadstart. A
;;;; machine (src/sys/cdc6600, src/sys/cy865) gives its model file
;;;; (XSPE_CYBER_MODEL): the PP and CP models, the counts, the sizes.

(defpackage :sys.cyber
  (:use :cl :core :lib)
  (:export
    ;; machine hardware revisions (model/*.lisp)
    #:cyberhw
    ;; the model (the machine's model.lisp)
    #:+pp-count+ #:+cm-words-max+ #:+cm-words-default+ #:+cp-per-round+ #:+chan-console+ #:+chan-tape+
    #:+chan-clock+ #:+chan-disk+ #:+scr+ #:+mt-ctl+
    ;; the processors and the run (loop.lisp)
    #:*cp* #:*rounds* #:*pp-insns* #:*cp-insns* #:*usec* #:*cyber-stop* #:cyber-run #:cyber-power-on
    #:pp-pc #:pp-a #:pp-word #:pp-state #:cm-word #:*cm-words*
    ;; the deadstart (dstart.lisp)
    #:*panel* #:*panel-count* #:deadstart #:panel-set #:panel-669
    ;; the equipment (chan.lisp, console.lisp, mt679.lisp, mt669.lisp, dd844.lisp, simhdev.lisp)
    #:*ch-eq* #:*ch-active* #:*ch-full* #:*ch-data* #:*ch-sel* #:*ch-fcode*
    #:mt-attach #:mt-say #:dd-attach #:*mt-pad* #:+eq-mt679+ #:+eq-mt669+
    #:dsp-text-dump #:dsp-frame-end #:*dsp-chars* #:*dsp-frames* #:+scr-w+ #:+scr-h+ #:*scr* #:*key-in*
    #:dsp-show
    #:*cyber-cdcchan* #:*cyber-6681* #:*cyber-cdccon* #:*cyber-tty*
    #:cyber-simh-reset #:cyber-simh-tick #:cyber-simh-read #:cyber-simh-write
    #:cyber-simh-func #:cyber-simh-in12 #:cyber-simh-out12 #:cyber-simh-irq-p))

(in-package :sys.cyber)

(define-model-family cyberhw :role :machine)
