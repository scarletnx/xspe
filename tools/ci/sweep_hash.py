# SPDX-License-Identifier: GPL-3.0-or-later
"""sweep_hash.py: the hash by which the sweeps of tools/ci compare what an old and a new text did.

LISP is a text for the evaluator, that a sweep puts into its program: (sweep-mix H X), X into H, 32 bits. A hash that loses a difference
makes a sweep say "no difference" of two texts that differ, so it has to keep two things, which test-sweep-hash.py asks of it for each
of 64 bits: every bit of X counts, the upper half too; and two differences do not cancel, neither one after the other in H (the order of the
events) nor in the sum of two hashes (the events in any order). A product alone moves a bit only upwards, so that the top one stays where
it is and two of them are none: hence a shift down before it and one after it.
"""
LISP = r"""
(defun sweep-mix (h x)
  (let* ((a (logand (logxor h x (* (ash x -32) 40503)) #xFFFFFFFF)) (b (logand (* (+ (logxor a (ash a -15)) 1) 2654435769) #xFFFFFFFF)))
    (logxor b (ash b -15))))
"""
