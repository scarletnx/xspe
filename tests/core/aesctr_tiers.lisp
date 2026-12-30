;;;; aesctr_tiers.lisp - which AES table cmake/aesctr.lisp gives a kit, by what its CPU model promises.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; x86-64-v3 promises no AES: all the tiers, probed at start. A model with AES-NI alone: still all of them, the
;;;; promised one asking nothing. A model with the widest tier's features: that tier alone, no probe.

(in-package :core)

(defun aes-table-value (text name)
  (let* ((head (format nil "(setf (symbol-value '~A) " name))
         (at (search head text)))
    (and at (parse-integer text :start (+ at (length head)) :junk-allowed t))))

(defun aes-table-reqs (text)
  (let* ((at (search "'*aes-ctr-hw-tier-req*)" text))
         (from (and at (search "initial-contents '(" text :start2 at)))
         (start (and from (+ from (length "initial-contents '("))))
         (end (and start (position #\) text :start start))))
    (and end (subseq text start end))))

(defun aes-say-table (label)
  (let ((text (with-output-to-string (*standard-output*) (aes-ctr-emit-generated))))
    (format t "~A: kind ~D tiers ~D static ~D req (~A)~%" label
            (aes-table-value text "*aes-ctr-hw-kind*") (aes-table-value text "*aes-ctr-hw-tiers*")
            (aes-table-value text "*aes-ctr-hw-static*") (aes-table-reqs text))))

(in-package :isa.x86)

(defmacro aes-model (label &rest features)
  `(progn
     (defmodel host :family x86 :isa x86 :role :host :vendor "test" :features ,features)
     (core::aes-say-table ,label)))

(aes-model "x86-64-v3" :sse :sse2 :sse3 :ssse3 :sse4-1 :sse4-2 :popcnt :cx16 :avx :avx2 :bmi1 :bmi2 :f16c :fma :lzcnt
           :movbe :xsave)
(aes-model "v3 with AES-NI" :sse :sse2 :sse3 :ssse3 :sse4-1 :sse4-2 :popcnt :cx16 :avx :avx2 :bmi1 :bmi2 :f16c :fma
           :lzcnt :movbe :xsave :aes :pclmulqdq)
(aes-model "v4 with VAES" :sse :sse2 :sse3 :ssse3 :sse4-1 :sse4-2 :popcnt :cx16 :avx :avx2 :bmi1 :bmi2 :f16c :fma
           :lzcnt :movbe :xsave :avx512f :avx512bw :avx512cd :avx512dq :avx512vl :aes :pclmulqdq :vaes :vpclmulqdq)
