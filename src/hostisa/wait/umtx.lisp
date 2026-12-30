;;;; umtx.lisp - FreeBSD's sleep on a word (_umtx_op(2)).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; UMTX_OP_WAIT_UINT_PRIVATE puts the thread in its queue, then compares the word, and sleeps only while it is SEEN: a
;;;; wake after the comparison finds it there. The queue is found by a hash, its sleepers are kept with their address. The
;;;; time is a struct _umtx_time, relative, on the clock that it names; its size goes where another operation has a
;;;; pointer.

(in-package :core)

(defos-call host-umtx-op "_umtx_op"
  ((word :ptr) (op s32) (val :ulong) (size :ptr) (time :ptr)) s32
  :effects (:blocks t :writes t))

(defapicall :umtx "UMTX_OP_WAIT_UINT_PRIVATE" :kind :wait :on :word :word (:bits 32) :check :kernel :queue :word
  :ends (:wake :time :any) :timeout (:clock :monotonic :from :relative :unit :struct :never 0)
  :call (host-umtx-op word :umtx-wait-uint-private seen time-size time)
  :fails (:by :errno :but (:eagain :eintr :etimedout)) :needs (:umtx-wait-uint-private)
  :doc "sleeps while the word is SEEN; 0 also when it is not, EINTR for a signal, ETIMEDOUT at the deadline")

(defapicall :umtx "UMTX_OP_WAKE_PRIVATE" :kind :issue :on :word :wakes (:one :all)
  :call (host-umtx-op word :umtx-wake-private count 0 0)
  :fails (:by :errno) :needs (:umtx-wake-private)
  :doc "wakes up to COUNT sleepers of the word")
