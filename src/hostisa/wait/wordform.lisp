;;;; wordform.lisp - a thread that sleeps on a word of memory: the steps of the wait and of its wake, from a host's row.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each thread that can sleep has a word that every wake counts up. The waiter reads the word while it holds the lock
;;;; that guards what it waits for, lets the lock go, and sleeps only while the word is still the one that it read: a wake
;;;; between the two is never lost. What differs from host to host is written in the waiting call's row (DEFAPICALL,
;;;; src/core/cost.lisp):
;;;;
;;;;   :word  (:bits 32)   what is compared
;;;;   :check :kernel      the call compares the word itself, in one step with going to sleep
;;;;          :armed       an instruction arms a watch, a second one sleeps: the word is looked at again between the two
;;;;          :lock        the lock is let go in one step with going to sleep (a condition variable), no word is needed
;;;;   :queue :word        a wake finds the sleepers of its own word alone
;;;;          :shared      sleepers of several words lie in one queue, so a wake of one may find another word's
;;;;   :ends               what ends the sleep: :wake (the wake call), :store (a write to the word), :time, :any (no reason)
;;;;
;;;; WORD-WAIT-STEPS and WORD-WAKE-STEPS give the steps in order. The kit's functions are made of them (wordbody.lisp), and
;;;; tests/core/waitmodel.lisp runs the same lists through every order of the threads: no wake may be lost.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun word-wait-steps (row)
    "the steps of a wait by the call of ROW (its fields), from the lock held to the lock held"
    (ecase (getf row :check)
      (:kernel '(:read-word :enter :unlock :sleep :lock :leave))
      (:armed '(:read-word :enter :unlock :arm :look-again :sleep :lock :leave))
      (:lock '(:enter :unlock-and-sleep :lock :leave))))

  (defun word-wake-steps (row all)
    "the steps of a wake of one sleeper of a word, or of ALL of them, the lock held. ALL is for a round over every word,
     which passes by those that nobody waits on"
    (append (if all '(:only-if-waiters) nil)
            (if (eq (getf row :check) :lock) nil '(:count-word))
            (cond ((member :store (getf row :ends)) nil)
                  ((or all (eq (getf row :queue) :shared)) '(:wake-all-if-waiters))
                  (t '(:wake-one-if-waiters))))))
