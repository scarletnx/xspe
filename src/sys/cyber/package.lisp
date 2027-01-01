;;;; package.lisp - the SYS.CYBER package: multi-model CDC 6000 and Cyber 170 series mainframe.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Central memory, the barrel of PPs (src/isa/cdc12), the central processor
;;;; (src/isa/cdc60), the channels with their equipment, and deadstart. Hardware
;;;; revisions live in src/sys/cyber/model/*.lisp (family CYBERHW) and resolve
;;;; via src/sys/cyber/model.lisp.

(defpackage :sys.cyber
  (:use :cl :core :lib)
  (:export
    ;; machine hardware revisions (model/*.lisp, model.lisp)
    #:cyberhw #:cy175 #:m6600 #:cy865
    #:+chan-console+ #:+chan-tape+ #:+chan-clock+ #:+chan-disk+
    #:cyber-pp-count #:cyber-cm-words-max #:cyber-cm-words-default
    #:cyber-cp-per-round #:cyber-scr-kind #:cyber-mt-ctl #:pp-step #:cp-step
    ;; the processors and the run (loop.lisp)
    #:*cp* #:*rounds* #:*pp-insns* #:*cp-insns* #:*usec* #:*cyber-stop* #:cyber-run #:cyber-power-on
    #:pp-pc #:pp-a #:pp-word #:pp-state #:cm-word #:*cm-words*
    ;; the deadstart (dstart.lisp)
    #:*panel* #:*panel-count* #:deadstart #:panel-set #:panel-669 #:panel-679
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
