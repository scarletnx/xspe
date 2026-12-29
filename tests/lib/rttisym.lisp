;;;; rttisym.lisp - edge-case and scale unit tests for define-rtti-symbols %s-check early-exit (src/lib/rttisym.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :lib)

(declaim (type (simple-array u8 (256)) *rsym-names*))
(defparameter *rsym-names* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))

(defmacro rsym-read (n a)
  (declare (ignore n a))
  0)

(defmacro rsym-byte (a)
  `(if (< ,a 256) (aref *rsym-names* (wrap 32 ,a)) 0))

(define-rtti rsym-rt :abi core::aapcs64 :read rsym-read :classes 16 :vtables 16 :bases 16)
(define-rtti-symbols rsym :rtti rsym-rt :abi core::aapcs64 :byte rsym-byte :digits 8 :modules 4 :pieces 8 :symbols 4096)

(declaim (type u32 *rsym-fails*))
(defparameter *rsym-fails* 0)

(defun rsym-check-eq (label got want)
  (declare (type string label) (type u32 got want))
  (unless (= got want)
    (setq *rsym-fails* (+ *rsym-fails* 1))
    (host-write-string "FAIL ")
    (host-write-string label)
    (say 0 " got=" (udec got) " want=" (udec want)))
  nil)

(defun rsym-init-name ()
  ;; "_ZTV1A\0" at offset 0 of *rsym-names*
  (setf (aref *rsym-names* 0) 95  ; _
        (aref *rsym-names* 1) 90  ; Z
        (aref *rsym-names* 2) 84  ; T
        (aref *rsym-names* 3) 86  ; V
        (aref *rsym-names* 4) 49  ; 1
        (aref *rsym-names* 5) 65  ; A
        (aref *rsym-names* 6) 0)
  nil)

(defun test-edge-cases ()
  (rsym-reset)
  (let ((m (rsym-module #x10000 #x20000)))
    (declare (type u32 m))
    (rsym-piece m #x10000 #x20000 0)
    (rsym-piece m #x100000 #x200000 1)
    ;; 1. Nested interval trap: [0x101000, 0x101500) encloses [0x101100, 0x101120) and [0x101200, 0x101240).
    ;;    The middle interval ends at 0x101120 <= 0x101200, so a naive hi(o) <= lo(s) break would miss
    ;;    the enclosing [0x101000, 0x101500)! Prefix-max early-exit MUST refuse all 3.
    (rsym-symbol m 0 #x101000 #x500)
    (rsym-symbol m 0 #x101100 #x20)
    (rsym-symbol m 0 #x101200 #x40)
    ;; 2. Touching intervals [0x102000, 0x102020) and [0x102020, 0x102040): NOT overlapping, both accepted.
    (rsym-symbol m 0 #x102000 #x20)
    (rsym-symbol m 0 #x102020 #x20)
    ;; 3. Triple alias [0x103000, 0x103020) x 3: 1 accepted, 2 aliases.
    (rsym-symbol m 0 #x103000 #x20)
    (rsym-symbol m 0 #x103000 #x20)
    (rsym-symbol m 0 #x103000 #x20)
    ;; 4. Alias of an overlapping range: [0x104000, 0x104030) x 2 + [0x104020, 0x104040): all 3 refused.
    (rsym-symbol m 0 #x104000 #x30)
    (rsym-symbol m 0 #x104000 #x30)
    (rsym-symbol m 0 #x104020 #x20)
    ;; 5. Refusals: too small (< 16 bytes header for aapcs64) and outside module image.
    (rsym-symbol m 0 #x105000 8)
    (rsym-symbol m 0 #x300000 #x20)
    ;; Quiet refusal logs during self-check
    (let ((saved-v *fmt-verbose*))
      (declare (type u32 saved-v))
      (setq *fmt-verbose* 0)
      (let ((ref (rsym-check)))
        (declare (type u32 ref))
        (setq *fmt-verbose* saved-v)
        ;; Accepted: 2 touching + 1 primary of triple alias = 3
        ;; Aliases: 2 from triple alias = 2
        ;; Refused: 3 nested + 3 alias-overlap + 1 tiny + 1 outside = 8
        (rsym-check-eq "edge-refused" ref 8)
        (rsym-check-eq "edge-accepted" rsym-accepted 3)
        (rsym-check-eq "edge-aliases" rsym-aliases 2)
        (rsym-check-eq "edge-state-nested-0" (aref rsym-sym-state 0) 3)
        (rsym-check-eq "edge-state-nested-1" (aref rsym-sym-state 1) 3)
        (rsym-check-eq "edge-state-nested-2" (aref rsym-sym-state 2) 3)
        (rsym-check-eq "edge-state-touch-0" (aref rsym-sym-state 3) 1)
        (rsym-check-eq "edge-state-touch-1" (aref rsym-sym-state 4) 1)
        (rsym-check-eq "edge-state-alias-overlap-0" (aref rsym-sym-state 8) 3)
        (rsym-check-eq "edge-state-alias-overlap-1" (aref rsym-sym-state 9) 3)
        (rsym-check-eq "edge-state-alias-overlap-2" (aref rsym-sym-state 10) 3)
        (rsym-check-eq "edge-state-tiny" (aref rsym-sym-state 11) 5)
        (rsym-check-eq "edge-state-outside" (aref rsym-sym-state 12) 2))))
  nil)

(defun test-scale-aliases ()
  ;; 1500 disjoint ranges + 1500 identical aliases (3000 symbols total):
  ;; Exercises backward scan early-exit on 1500 consecutive alias checks without O(N^2) blowup.
  (rsym-reset)
  (let ((m (rsym-module #x10000 #x20000)))
    (declare (type u32 m))
    (rsym-piece m #x10000 #x20000 0)
    (rsym-piece m #x100000 #x400000 1)
    (dotimes (i 1500)
      (let ((addr (+ #x100000 (* (the u64 i) #x40))))
        (declare (type u64 addr))
        (rsym-symbol m 0 addr #x20)
        (rsym-symbol m 0 addr #x20)))
    (let ((saved-v *fmt-verbose*))
      (declare (type u32 saved-v))
      (setq *fmt-verbose* 0)
      (let ((ref (rsym-check)))
        (declare (type u32 ref))
        (setq *fmt-verbose* saved-v)
        (rsym-check-eq "scale-refused" ref 0)
        (rsym-check-eq "scale-accepted" rsym-accepted 1500)
        (rsym-check-eq "scale-aliases" rsym-aliases 1500))))
  nil)

(defun main ()
  (setq *rsym-fails* 0)
  (rsym-init-name)
  (test-edge-cases)
  (test-scale-aliases)
  (say 0 "lib_rttisym: " (udec *rsym-fails*) " failures")
  nil)

(define-entry rttisym-main "main" () (main))
#-ctil (main)
