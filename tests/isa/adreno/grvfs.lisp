;;;; grvfs.lisp - fsgraphs.lisp's graphs through grvadreno.lisp's fragment stage, run on the guest Adreno against grvrun.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Eight lanes, two 2x2 quads, the last two helpers; lane l's input 0 the float l (graph 2: l / 2 + 1), input 1
;;;; 10 - l, input 2 the word 3 l, input 3 the float l * l; constant bank 1's word i the float i / 4 (GFS-BANK-WORD),
;;;; each the program asks for at its constant (*AD-CB-SRC*); the texture units a fake that shows where each operand
;;;; went (GFS-FAKE-TEXEL), the same for grvrun and for ir3exec. grvrun.lisp's outputs and killed lanes are the reference;
;;;; ir3exec.lisp runs the fragment program (bary.f giving each lane its inputs, dsx and dsy the quad's differences,
;;;; kill a demote) and its outputs are the registers r1 .. of the lanes covered and not killed. A line a graph: its
;;;; instructions and "grvrun's" when every output the graph writes and the killed lanes are the same, else the first
;;;; differences.

(in-package :present)

;; the guest's texture unit, the same on both sides: texel k of unit u at (s, t) is k + 100 u + S + 1000 T + extra,
;; S and T the coordinates in 1/256 units (floored, as the hardware's fixed point addresses a texture; 99999 for
;; one not finite), s and t divided by q first when projected (the code multiplies by rcp of q: an ulp apart, the
;; same fixed point), EXTRA the level or the bias, or dS/dx + dT/dy; it shows where each operand went
(defun gfs-fixed (w)
  (if (= (ldb (byte 8 23) w) 255) 99999 (floor (* 256 (bits-f32 w)))))

(defun gfs-fake-texel (u s tt q proj extra k)
  (let ((ps (if (= proj 1) (fdiv :f32 :rne s q) s)) (pt (if (= proj 1) (fdiv :f32 :rne tt q) tt)))
    (fadd :f32 :rne (f32-bits (float (+ k (* 100 u) (gfs-fixed ps) (* 1000 (gfs-fixed pt))) 1.0)) extra)))

(defun isel::grvrun-sample (frame imm n mask)
  (declare (ignore n))
  (let* ((u (logand imm 255)) (lk (logand (ash imm -12) 15)) (proj (logand (ash imm -16) 1)) (sa isel::+gf-sarg+))
    (dotimes (l 8)
      (when (logbitp l mask)
        (flet ((op (j) (aref frame (+ sa (* 8 j) l))))
          (let ((extra (cond ((= lk (gfx-code shade-lod gradient)) (fadd :f32 :rne (op 4) (op 8)))
                             ((= lk (gfx-code shade-lod implicit)) 0)
                             (t (op 4)))))
            (dotimes (k 4)
              (setf (aref frame (+ isel::+gf-sres+ (* 8 k) l)) (gfs-fake-texel u (op 0) (op 1) (op 3) proj extra k)))))))))

(setq isa.adreno::*ix-sampler*
      (lambda (name tex samp srcs second p lane)
        (declare (ignore lane))
        (let ((extra (cond ((string= name "samgq") (fadd :f32 :rne (nth 4 srcs) (nth 7 srcs)))
                           ((string= name "sam") 0)
                           (t second))))
          (loop for k below 4
                collect (if (= samp (+ tex 8)) (gfs-fake-texel tex (nth 0 srcs) (nth 1 srcs) (nth 2 srcs) p extra k)
                            #xBAD)))))

(defvar *gfs-frame* (make-array 8192 :element-type 'u32 :initial-element 0))
(defvar *gfs-ref* (make-array 8192 :element-type 'u32 :initial-element 0))
(defvar *gfs-banks* (make-array 4096 :element-type 'u32 :initial-element 0))
(dotimes (i 2048) (setf (aref *gfs-banks* (+ 2048 i)) (gfs-bank-word i)))

(defun gfs-input (g)
  (dotimes (l 8)
    (setf (aref *gfs-frame* (+ isel::+gf-in+ l))
          (if (= g 2) (fadd :f32 :rne (fdiv :f32 :rne (gfs-f l) #x40000000) #x3F800000) (gfs-f l))
          (aref *gfs-frame* (+ isel::+gf-in+ 8 l)) (gfs-f (- 10 l))
          (aref *gfs-frame* (+ isel::+gf-in+ 16 l)) (* 3 l)
          (aref *gfs-frame* (+ isel::+gf-in+ 24 l)) (gfs-f (* l l))))
  (dotimes (i 64) (setf (aref *gfs-frame* (+ isel::+gf-out+ i)) #xDEAD))
  (setf (aref *gfs-frame* isel::+gf-ctl+) 255 (aref *gfs-frame* (+ isel::+gf-ctl+ 1)) 63
        (aref *gfs-frame* (+ isel::+gf-ctl+ 2)) 0))

(dotimes (g +gfs-graphs+)
  (gfs-graph g +gfs-all+)
  (isel::grv-dead)
  (gfs-input g)
  (isel::grvrun *gfs-frame* *gfs-banks*)
  (dotimes (i 8192) (setf (aref *gfs-ref* i) (aref *gfs-frame* i)))
  (gfs-graph g +gfs-all+)
  (let ((n (isel::grvadreno-compile-fs)))
    (format t "graph ~D: " g)
    (if (= n 0)
        (format t "refused, why ~D (kind ~D)~%" isel::*grvadreno-why* isel::*grvadreno-why-kind*)
        (let ((code (make-array n)) (inputs (make-array 512 :initial-element 0)) (bad 0)
              (covered 63) (killed-ref (aref *gfs-ref* (+ isel::+gf-ctl+ 2)))
              ;; the output components the graph writes
              (outs (let ((o nil))
                      (dotimes (x isel::*grv-n* o)
                        (when (and (isel::grv-live-p x) (= (aref isel::*grv-kind* x) (isel::grv-kind "output")))
                          (push (logand (isel::grv-imm-of x) 63) o))))))
          (dotimes (i n) (setf (aref code i) (aref isel::*ad-code* i)))
          (dolist (d (isa.adreno::ir3-check-delays code n))
            (format t "[word ~D reads word ~D's result ~D slots after it, not 6] " (first d) (second d) (third d))
            (incf bad))
          (dotimes (i 512) (setf (aref inputs i) (aref *gfs-frame* (+ isel::+gf-in+ i))))
          (if (= (isa.adreno::ir3-exec code n 1 8
                                      (let ((c (make-array 1024 :initial-element 0)))
                                        (dotimes (s isel::*ad-cb-n* c)
                                          (let ((key (aref isel::*ad-cb-src* s)))
                                            (setf (aref c (+ isel::+ad-cb-base+ s))
                                                  (aref *gfs-banks* (+ (* 2048 (ash key -16)) (logand key 2047)))))))
                                      (make-array 16 :initial-element 0) (vector 0 0 0 0) inputs) 0)
              (format t "the guest stopped~%")
              (progn
                (dolist (k (sort outs #'<))
                  (dotimes (l 8)
                    (when (and (logbitp l covered) (not (logbitp l killed-ref)))
                      (let ((ours (aref (aref isa.adreno::*ix-regs* l) (+ isel::+ad-fs-out+ k)))
                            (ref (aref *gfs-ref* (+ isel::+gf-out+ (* 8 k) l))))
                        (unless (= ours ref)
                          (when (< bad 4) (format t "[output ~D lane ~D: ~8,'0X not ~8,'0X] " k l ours ref))
                          (incf bad))))))
                (unless (= (logand isa.adreno::*ix-killed* covered) (logand killed-ref covered))
                  (format t "[killed ~2,'0X not ~2,'0X] " (logand isa.adreno::*ix-killed* covered) (logand killed-ref covered))
                  (incf bad))
                (format t "~D instructions, ~D constants, killed ~2,'0X: ~:[~D differ~;grvrun's~]~%" n isel::*ad-cb-n*
                        (logand killed-ref covered) (= bad 0) bad)))))))

;; the inputs placed elsewhere (a presenter's varyings): every component one location on (*AD-INLOC*), the guest's
;; inputs moved with them, graph 0 still grvrun's; then input 3 given by no varying: graph 3 refused, why 9
(dotimes (k 63) (setf (aref isel::*ad-inloc* k) (+ k 4)))
(gfs-graph 0 +gfs-all+)
(isel::grv-dead)
(gfs-input 0)
(isel::grvrun *gfs-frame* *gfs-banks*)
(dotimes (i 8192) (setf (aref *gfs-ref* i) (aref *gfs-frame* i)))
(gfs-graph 0 +gfs-all+)
(let* ((n (isel::grvadreno-compile-fs)) (code (make-array n)) (inputs (make-array 1024 :initial-element 0)) (bad 0))
  (dotimes (i n) (setf (aref code i) (aref isel::*ad-code* i)))
  (dotimes (i 480) (setf (aref inputs (+ 32 i)) (aref *gfs-frame* (+ isel::+gf-in+ i))))
  (isa.adreno::ir3-exec code n 1 8 (make-array 1024 :initial-element 0) (make-array 16 :initial-element 0)
                        (vector 0 0 0 0) inputs)
  (dolist (k '(0 1 2 3 4))
    (dotimes (l 8)
      (when (and (logbitp l 63) (not (logbitp l (aref *gfs-ref* (+ isel::+gf-ctl+ 2)))))
        (unless (= (aref (aref isa.adreno::*ix-regs* l) (+ isel::+ad-fs-out+ k)) (aref *gfs-ref* (+ isel::+gf-out+ (* 8 k) l)))
          (incf bad)))))
  (format t "graph 0, its inputs a varying on: ~:[~D differ~;grvrun's~]~%" (= bad 0) bad))
(dotimes (k 64) (setf (aref isel::*ad-inloc* k) k))
(setf (aref isel::*ad-inloc* 3) isel::+ad-no-inloc+)
(gfs-graph 3 +gfs-all+)
(format t "graph 3 with input 3 given by no varying: ~D instructions, why ~D~%" (isel::grvadreno-compile-fs)
        isel::*grvadreno-why*)
(setf (aref isel::*ad-inloc* 3) 3)
