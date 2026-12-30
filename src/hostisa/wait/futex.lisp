;;;; futex.lisp - Linux's sleep on a word (futex(2)), Android's too.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; FUTEX_WAIT compares the word and goes to sleep in one step, under the lock of the word's queue, which FUTEX_WAKE
;;;; takes too; a queue is found by a hash, but its sleepers are kept with their address, so a wake finds its own word's
;;;; alone. The time is relative, on the monotonic clock. The _PRIVATE forms are for the threads of one process.

(in-package :core)

(defos-call host-futex "syscall"
  ((nr :long) (word :ptr) (op :long) (val :ulong) (time :ptr) (word2 :ptr) (val3 :long)) :long
  :variadic 1 :effects (:blocks t :writes t))

(defapicall :futex "FUTEX_WAIT_PRIVATE" :kind :wait :on :word :word (:bits 32) :check :kernel :queue :word
  :ends (:wake :time :any) :timeout (:clock :monotonic :from :relative :unit :struct :never 0)
  :call (host-futex :nr-futex word :futex-wait-private seen time 0 0)
  :fails (:by :errno :but (:eagain :eintr :etimedout)) :needs (:nr-futex :futex-wait-private)
  :doc "sleeps while the word is SEEN; EAGAIN when it is not, EINTR for a signal, ETIMEDOUT at the deadline")

(defapicall :futex "FUTEX_WAKE_PRIVATE" :kind :issue :on :word :wakes (:one :all)
  :call (host-futex :nr-futex word :futex-wake-private count 0 0 0)
  :fails (:by :errno) :needs (:nr-futex :futex-wake-private)
  :doc "wakes up to COUNT sleepers of the word")
