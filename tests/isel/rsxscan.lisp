;;;; rsxscan.lisp - a fragment program's hash, texture units and slots in one walk (isel_rsxscan)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; RSXGRV-FP-SCAN against what each of the three is by itself: the slots from FP-LENGTH, the hash over the instructions'
;;;; words, then the slots and the control word, the units of the instructions that sample. The kept shader caches are
;;;; found by this hash, so that its value stays.

(in-package :isel)

(defun fs-hash (address control)
  (let ((h #xCBF29CE484222325) (s 0) (n (isa.rsx:fp-length address 4096)))
    (loop while (< s n) do
      (dotimes (k 4) (setq h (rsx-mix h (isa.rsx:fp-fetch-word (+ address (* 16 s) (* 4 k))))))
      (setq s (+ s 1 (isa.rsx:fp-has-constant (isa.rsx:fp-fetch address s)))))
    (rsx-mix (rsx-mix h n) control)))

(defun fs-sample-p (insn)
  "whether the instruction that the decoder finds has a sample in its body"
  (let ((i (isa.rsx:fp-decode insn)))
    (and (>= i 0) (mentions-p (insn-body (find i (isa-insn-list 'isa.rsx::rsx-fp) :key #'insn-index)) '(isa.rsx::fp-sample)))))

(defun fs-units (address)
  (let ((s 0) (units 0))
    (loop
      (when (>= s 1023) (return units))
      (let ((insn (isa.rsx:fp-fetch address s)))
        (when (fs-sample-p insn) (setq units (logior units (ash 1 (fp-f insn tex)))))
        (setq s (+ s 1 (isa.rsx:fp-has-constant insn)))
        (when (= (fp-f insn end) 1) (return units))))))

(defun fs-put (address slots)
  (loop for w in (isa.rsx::fp-memory-words slots) for a from address by 4 do (mem-write 32 a w)))

(defvar *fs-seed* 1)
(defun fs-random (n) (setq *fs-seed* (mod (+ (* *fs-seed* 6364136223846793005) 1442695040888963407) (ash 1 64))) (mod (ash *fs-seed* -33) n))

(let ((at #x24000) (programs 0) (sampled 0) (constants 0) (bad 0)
      (mov (isa.rsx::fp-assemble 'isa.rsx::mov :src0 (isa.rsx::fp-src-bits :temp 1)))
      (movc (isa.rsx::fp-assemble 'isa.rsx::mov :src0 (isa.rsx::fp-src-bits :const 0)))
      (data (isa.rsx::fp-constant 0.25 0.5 0.75 1.0)))
  (labels ((tex (unit &optional end) (isa.rsx::fp-assemble 'isa.rsx::tex :tex unit :src0 (isa.rsx::fp-src-bits :input 0) :end end))
           (check (name slots &optional units)
             "the program SLOTS, which samples UNITS (nil: not said)"
             (fs-put at slots)
             (multiple-value-bind (h u n) (rsxgrv-fp-scan at #x40)
               (let ((ok (and (= h (fs-hash at #x40)) (= u (fs-units at)) (or (null units) (= u units))
                              (= n (isa.rsx:fp-length at 4096)))))
                 (incf programs) (when (/= u 0) (incf sampled))
                 (unless ok (incf bad))
                 (when (or name (not ok))
                   (format t "~A: ~D slots, units ~X: ~A~%" (or name "random") n u (if ok "as each by itself" "WRONG")))))))
    (check "one instruction" (list (logior mov (ash 1 96))) 0)
    (check "a constant after the last one" (list (tex 3) (logior movc (ash 1 96)) data) 8)
    ;; the constant's own bits are an instruction that samples unit 5 and ends the program
    (check "a constant that looks like the end" (list movc (tex 5 t) (tex 9 t)) #x200)
    (check "all units" (append (loop for u below 16 collect (tex u)) (list (logior mov (ash 1 96)))) #xFFFF)
    (check "a sample past slot 1023" (append (list (tex 1)) (loop repeat 1022 collect mov) (list (tex 2 t))) 2)
    (check "no end" (append (list (tex 1)) (loop repeat 4095 collect mov)) 2)
    (check "no end, a constant past the last slot" (append (loop repeat 4095 collect mov) (list movc data)) 0)
    ;; the words of a program are what a game wrote: any bits
    (dotimes (i 400)
      (let ((n (+ 1 (fs-random 40))))
        (check nil (loop for k from 1 to n
                         collect (let ((w (logior (ash (fs-random (ash 1 31)) 97) (ash (fs-random (ash 1 31)) 65) (ash (fs-random (ash 1 31)) 33)
                                                  (fs-random (ash 1 31)))))
                                   (when (= (isa.rsx:fp-has-constant w) 1) (incf constants))
                                   (if (< k n) (logandc2 w (ash 1 96)) (logior w (ash 1 96))))))))
    ;; one bit of an instruction or the control word: another hash. A constant's: the same
    (fs-put at (list movc data (tex 5 t)))
    (let ((h (rsxgrv-fp-scan at 0)) (same 0))
      (when (= (rsxgrv-fp-scan at 1) h) (incf same))
      (dolist (slot '(0 2))
        (dotimes (b 128)
          (let ((a (+ at (* 16 slot) (* 4 (floor b 32)))))
            (mem-write 32 a (logxor (mem-read 32 a) (ash 1 (mod b 32))))
            (when (= (rsxgrv-fp-scan at 0) h) (incf same))
            (mem-write 32 a (logxor (mem-read 32 a) (ash 1 (mod b 32)))))))
      (let ((data-same 0))
        (dotimes (b 128)
          (let ((a (+ at 16 (* 4 (floor b 32)))))
            (mem-write 32 a (logxor (mem-read 32 a) (ash 1 (mod b 32))))
            (when (= (rsxgrv-fp-scan at 0) h) (incf data-same))
            (mem-write 32 a (logxor (mem-read 32 a) (ash 1 (mod b 32))))))
        (format t "257 changes of the instructions and the control: ~D with the old hash; 128 of the constant: ~D~%" same data-same)))
    (format t "~D programs, ~D that sample, ~D random slots with a constant: ~D wrong~%" programs sampled constants bad)))
