;;;; fsgraphs.lisp - grv graphics graphs for grvadreno.lisp's fragment stage, the same on the guest (grvfs.lisp) and on a device (grvfsdev.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Inputs 0 to 3 (a, b, w, c: one vec4); the graphs, from tests/isel/grvx64.lisp's graphics part as grvadreno
;;;; takes them: 0 a γ of blends, a θ, a kill where a < 3, ddx and ddy (grvx64's graph 0 without its constant
;;;; banks); 1 the integer kinds a chain on w's bits (its graph 2); 2 floats a fragment program writes (fmad, fdiv,
;;;; fmin2, floor, a select on a compare); 3 a kill where a < 2.5 before the value a derivative takes (the killed
;;;; lane runs on for its quad) and an input read only in a γ's arm; 4 the inputs as they come, slot 0; 5 words of
;;;; constant bank 1 at constant indices (the RSX's inline constants), one read twice; 6 a 2D texture of unit 0
;;;; sampled at (a / 10, b / 10), its four components; 7 one component each of a projected sample of unit 1 (q = c),
;;;; one at an explicit level, one with a bias and one with gradients, of unit 0. The sampler is the caller's
;;;; (isel::grvrun-sample, and ir3exec's *IX-SAMPLER*).
;;;;
;;;;   (gfs-graph g keep) -> the graph's root; KEEP 255 every output at its own slot, else only slot KEEP's,
;;;;                         at slot 0 (a device's target takes one slot a draw)
;;;;   (gfs-slots g)      -> the output slots graph G writes

(in-package :present)

(defconstant +gfs-graphs+ 8)
(defconstant +gfs-inputs+ 4 "the graph of the inputs as they come")
(defconstant +gfs-all+ 255)

(defun gfs-f (k) (declare (type u32 k)) (int-to-f :f32 :rne k))

(defun gfs-slots (g) (declare (type u32 g)) (if (= g 0) 2 1))

(defun gfs-out (prev v imm keep)
  "output IMM of value V after PREV, as KEEP asks -> the state after it"
  (declare (type u32 prev v imm keep))
  (cond ((= keep +gfs-all+) (isel::grv "output" prev v :imm imm))
        ((= (ash imm -2) keep) (isel::grv "output" prev v :imm (logand imm 3)))
        (t prev)))

(defun gfs-graph0 (s a b keep)
  (declare (type u32 s a b keep))
  (let* ((sum (isel::grv "fadd" a b))
         (then (isel::grv-region-open)) (else 0) (big 0) (r 0) (v 0) (n 0) (v2 0) (turns 0) (sq 0) (k 0) (out 0))
    (declare (type u32 sum then else big r v n v2 turns sq k out))
    (isel::grv-stage 0 b) (isel::grv-region-close then 1)
    (setq else (isel::grv-region-open))
    (isel::grv-stage 0 a) (isel::grv-region-close else 1)
    (setq big (isel::grv-out (isel::grv-gamma (isel::grv "flt" a b) then else) 0 isel::+grv-u32+))
    (setq r (isel::grv-theta-open 2) v (isel::grv-arg r 0 isel::+grv-u32+) n (isel::grv-arg r 1 isel::+grv-u32+)
          v2 (isel::grv "fmul" v (isel::grv "const" :imm #x40000000)))
    (isel::grv-stage 0 v2) (isel::grv-stage 1 (isel::grv "add" n (isel::grv "const" :imm 1)))
    (isel::grv-stage 2 (isel::grv "fle" v2 a))
    (isel::grv-region-close r 3)
    (isel::grv-stage 0 (isel::grv "const" :imm #x3F800000)) (isel::grv-stage 1 (isel::grv "const" :imm 0))
    (setq turns (isel::grv-out (isel::grv-theta r 2) 1 isel::+grv-u32+)
          sq (isel::grv "fmul" a a)
          k (isel::grv "kill" s (isel::grv "flt" a (isel::grv "const" :imm #x40400000))))
    (setq out (gfs-out k sum 0 keep))
    (setq out (gfs-out out big 1 keep))
    (setq out (gfs-out out turns 2 keep))
    (setq out (gfs-out out (isel::grv "ddx" sq) 3 keep))
    (gfs-out out (isel::grv "ddy" sq) 4 keep)))

(defun gfs-graph1 (s w keep)
  (declare (type u32 s w keep))
  (let* ((m (isel::grv "mul" w (isel::grv "const" :imm #x9E3779B9)))
         (sh (isel::grv "shr" m (isel::grv "and" w (isel::grv "const" :imm 31))))
         (c (isel::grv "select" (isel::grv "ult" w (isel::grv "const" :imm 9)) sh (isel::grv "xor" m w)))
         (out (gfs-out s c 0 keep)))
    (declare (type u32 m sh c out))
    (setq out (gfs-out out (isel::grv "udiv" m (isel::grv "add" w (isel::grv "const" :imm 1))) 1 keep))
    (gfs-out out (isel::grv "sub" (isel::grv "const" :imm 0) w) 2 keep)))

(defun gfs-graph2 (s a b keep)
  (declare (type u32 s a b keep))
  (let ((out (gfs-out s (isel::grv "fmad" a b (isel::grv "const" :imm #x3F000000)) 0 keep)))
    (declare (type u32 out))
    (setq out (gfs-out out (isel::grv "fdiv" b a) 1 keep))
    (setq out (gfs-out out (isel::grv "fmin2" a (isel::grv "ffloor" b)) 2 keep))
    (gfs-out out (isel::grv "select" (isel::grv "fle" a (isel::grv "const" :imm #x40000000))
                            (isel::grv "const" :imm #x3F800000) b)
             3 keep)))

(defun gfs-graph3 (s a b w keep)
  (declare (type u32 s a b w keep))
  (let* ((k (isel::grv "kill" s (isel::grv "flt" a (isel::grv "const" :imm #x40200000))))
         (sq (isel::grv "fmul" a a))
         (then (isel::grv-region-open)) (else 0) (arm 0) (out 0))
    (declare (type u32 k sq then else arm out))
    (isel::grv-stage 0 (isel::grv "fadd" (isel::grv "input" :imm 3) (isel::grv "const" :imm #x3F800000)))
    (isel::grv-region-close then 1)
    (setq else (isel::grv-region-open))
    (isel::grv-stage 0 b) (isel::grv-region-close else 1)
    (setq arm (isel::grv-out (isel::grv-gamma (isel::grv "flt" a (isel::grv "const" :imm #x40800000)) then else)
                             0 isel::+grv-u32+))
    (setq out (gfs-out k (isel::grv "ddx" sq) 0 keep))
    (setq out (gfs-out out (isel::grv "ddy" sq) 1 keep))
    (setq out (gfs-out out arm 2 keep))
    (gfs-out out (isel::grv "fsub" sq w) 3 keep)))

(defun gfs-graph5 (s a b keep)
  (declare (type u32 s a b keep))
  (let* ((c5 (isel::grv "cbank" (isel::grv "const" :imm 5) :imm 1))
         (out (gfs-out s (isel::grv "fadd" a c5) 0 keep)))
    (declare (type u32 c5 out))
    (setq out (gfs-out out (isel::grv "fmul" b (isel::grv "cbank" (isel::grv "const" :imm 9) :imm 1)) 1 keep))
    (setq out (gfs-out out (isel::grv "fsub" c5 (isel::grv "cbank" (isel::grv "const" :imm 5) :imm 1)) 2 keep))
    (gfs-out out (isel::grv "fsub" (isel::grv "cbank" (isel::grv "const" :imm 2047) :imm 1) a) 3 keep)))

(defun gfs-sample (unit lod flags s tt q l g1 g2)
  "texture UNIT sampled at S, TT (Q the projection's, L the level or the bias, G1 and G2 dS/dx and dT/dy) -> the node"
  (declare (type u32 unit lod flags s tt q l g1 g2))
  (let ((zero (isel::grv "const" :imm 0)))
    (declare (type u32 zero))
    (isel::grv-stage 0 s) (isel::grv-stage 1 tt) (isel::grv-stage 2 zero) (isel::grv-stage 3 q)
    (cond ((= lod (gfx-code shade-lod gradient))
           (isel::grv-stage 4 g1) (isel::grv-stage 5 zero) (isel::grv-stage 6 zero)
           (isel::grv-stage 7 zero) (isel::grv-stage 8 g2) (isel::grv-stage 9 zero)
           (isel::grv-sample unit (gfx-code shade-dim dim-2d) lod flags 10))
          ((= lod (gfx-code shade-lod implicit))
           (isel::grv-sample unit (gfx-code shade-dim dim-2d) lod flags (if (= flags 0) 2 4)))
          (t (isel::grv-stage 4 l)
             (isel::grv-sample unit (gfx-code shade-dim dim-2d) lod flags 5)))))

(defun gfs-graph67 (g s a b keep)
  (declare (type u32 g s a b keep))
  (let* ((tenth (isel::grv "const" :imm #x3DCCCCCD)) (st (isel::grv "fmul" a tenth)) (tt (isel::grv "fmul" b tenth))
         (c (isel::grv "input" :imm 3)) (one (isel::grv "const" :imm #x3F800000)) (out s))
    (declare (type u32 tenth st tt c one out))
    (if (= g 6)
        (let ((smp (gfs-sample 0 (gfx-code shade-lod implicit) 0 st tt one one one one)))
          (declare (type u32 smp))
          (dotimes (k 4) (setq out (gfs-out out (isel::grv-out smp k isel::+grv-u32+) k keep)))
          out)
        (let ((p (gfs-sample 1 (gfx-code shade-lod implicit) +shade-sample-project+ st tt c one one one))
              (e (gfs-sample 0 (gfx-code shade-lod explicit) 0 st tt one (isel::grv "const" :imm 0) one one))
              (bi (gfs-sample 0 (gfx-code shade-lod bias) 0 st tt one (isel::grv "const" :imm #x3F000000) one one))
              (gr (gfs-sample 0 (gfx-code shade-lod gradient) 0 st tt one one
                              (isel::grv "const" :imm #x3C23D70A) (isel::grv "const" :imm #x3C23D70A))))
          (declare (type u32 p e bi gr))
          (setq out (gfs-out out (isel::grv-out p 0 isel::+grv-u32+) 0 keep))
          (setq out (gfs-out out (isel::grv-out e 1 isel::+grv-u32+) 1 keep))
          (setq out (gfs-out out (isel::grv-out bi 2 isel::+grv-u32+) 2 keep))
          (gfs-out out (isel::grv-out gr 3 isel::+grv-u32+) 3 keep)))))

(defun gfs-graph (g keep)
  "graph G (0 .. 7) built, its outputs as KEEP asks -> its root"
  (declare (type u32 g keep))
  (isel::grv-reset)
  (let* ((s (isel::grv "state0" :imm 0)) (a (isel::grv "input" :imm 0)) (b (isel::grv "input" :imm 1))
         (w (isel::grv "input" :imm 2))
         (out (cond ((= g 0) (gfs-graph0 s a b keep))
                    ((= g 1) (gfs-graph1 s w keep))
                    ((= g 2) (gfs-graph2 s a b keep))
                    ((= g 3) (gfs-graph3 s a b w keep))
                    ((= g 5) (gfs-graph5 s a b keep))
                    ((>= g 6) (gfs-graph67 g s a b keep))
                    (t (let ((o (gfs-out s a 0 keep)))
                         (declare (type u32 o))
                         (setq o (gfs-out o b 1 keep))
                         (setq o (gfs-out o w 2 keep))
                         (gfs-out o (isel::grv "input" :imm 3) 3 keep))))))
    (declare (type u32 s a b w out))
    (isel::grv-root out)))

(defun gfs-bank-word (i)
  "constant bank 1's word I in these tests: the float I / 4"
  (declare (type u32 i))
  (fdiv :f32 :rne (int-to-f :f32 :rne i) #x40800000))

