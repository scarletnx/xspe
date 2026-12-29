;;;; vecshf.lisp - LSX and LASX element moves: insert, extract, replicate, pack, interleave, shuffle, permute.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Sources: vec.lisp's header. The first part works within each 128 bits;
;;;; "Across the halves" holds the LASX instructions that do not.

(in-package :isa.loongarch)

;;; ---- Replicate, byte shifts -----------------------------------------------

(def-la-vec vreplgr2vr :bhwd (rj) "Replicate a General Register" (vsplat w (wrap w rj)))
(def-la-vec vreplve :bhwd (j rk) "Replicate the Element a General Register Names"
  (vsplat w (la-u w j (logand rk (- n 1)))))
(def-la-vec vreplvei :bhwd (j imm) "Replicate the Element the Immediate Names"
  (vsplat w (la-u w j (logand imm (- n 1)))) :lasx nil)
(def-la-vec vbsll :v (j imm) "Shift Left by Bytes" (wrap 128 (ash j (* 8 (logand imm 15)))))
(def-la-vec vbsrl :v (j imm) "Shift Right by Bytes" (ash j (- (* 8 (logand imm 15)))))

;;; ---- Pack, pick, interleave: J's elements above K's -----------------------

(def-la-vec vpackev :bhwd (j k) "Pack the Even Elements in Pairs"
  (vlanes-le w n (i) (if (= (mod i 2) 0) (la-u w k i) (la-u w j (- i (mod i 2))))))
(def-la-vec vpackod :bhwd (j k) "Pack the Odd Elements in Pairs"
  (vlanes-le w n (i) (if (= (mod i 2) 0) (la-u w k (+ i 1 (- (mod i 2)))) (la-u w j i))))
(def-la-vec vpickev :bhwd (j k) "Pick the Even Elements"
  (vlanes-le w n (i) (if (< i nn) (la-u w k (mod (* 2 i) n)) (la-u w j (mod (* 2 i) n)))))
(def-la-vec vpickod :bhwd (j k) "Pick the Odd Elements"
  (vlanes-le w n (i) (if (< i nn) (la-u w k (+ (mod (* 2 i) n) 1)) (la-u w j (+ (mod (* 2 i) n) 1)))))
(def-la-vec vilvl :bhwd (j k) "Interleave the Low Halves"
  (vlanes-le w n (i) (if (= (mod i 2) 0) (la-u w k (floor i 2)) (la-u w j (floor i 2)))))
(def-la-vec vilvh :bhwd (j k) "Interleave the High Halves"
  (vlanes-le w n (i) (if (= (mod i 2) 0) (la-u w k (+ (floor i 2) nn)) (la-u w j (+ (floor i 2) nn)))))

;;; ---- Shuffles -------------------------------------------------------------
;;;
;;; An index names one of the 2N elements of K (the lower numbers) and J. Its
;;; bits above are ignored, as [QEMU] vec_helper.c, VSHUF, takes it modulo 2N.

(defmacro la-shuffle (w j k index)
  (let ((n (floor 128 w)))
    `(vlanes-le ,w ,n (i)
       (let ((c (logand (la-u ,w ,index i) ,(1- (* 2 n)))))
         (la-u ,w (if (< c ,n) ,k ,j) (logand c ,(1- n)))))))

(def-la-vec vshuf :b (j k a) "Shuffle by the Third Source's Indices" (la-shuffle w j k a))
(defmacro def-la-vshuf-old (&rest sets)
  `(progn ,@(loop for s in sets
                  collect `(def-la-vec vshuf ,s (d j k) "Shuffle by the Destination's Indices" (la-shuffle w j k d)))))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (push '(:hwd (".H" 16) (".W" 32) (".D" 64)) *la-lane-sets*))
(def-la-vshuf-old :hwd)

;; two bits of the immediate for each element of a group of four
(def-la-vec vshuf4i :bhw (j imm) "Shuffle Each Four Elements by the Immediate"
  (vlanes-le w n (i) (la-u w j (+ (* 4 (floor i 4)) (bit-field imm (* 2 (mod i 4)) 2)))))
(def-la-vec vshuf4i :d (d j imm) "Shuffle Doublewords of Destination and Source"
  (vlanes-le w n (i) (la-u w (if (= (bit-at imm (+ (* 2 i) 1)) 1) j d) (bit-at imm (* 2 i)))))
(def-la-vec vpermi :w (d j imm) "Two Words of the Source, Two of the Destination"
  (vlanes-le w n (i) (la-u w (if (< i 2) j d) (bit-field imm (* 2 i) 2))))

;; IMM's upper four bits name the destination's element, the lower four the source's
(def-la-vec vextrins :bhwd (d j imm) "Extract an Element and Insert It"
  (set-lane-le w d (logand (bit-field imm 4 4) (- n 1)) (la-u w j (logand imm (- n 1)))))

;;; ---- General registers ----------------------------------------------------

(defmacro def-la-vgr ()
  `(progn
     ,@(loop for (suffix w) in (la-lane-set :bhwd)
             collect `(defla ,(la-vec-symbol "VINSGR2VR" suffix) (:doc "Insert a General Register into an Element")
                        (set-reg vr vd (set-lane-le ,w (reg vr vd) imm (wrap ,w (reg gpr rj)))))
             collect `(defla ,(la-vec-symbol "VPICKVE2GR" suffix)
                        (:doc "Move an Element, Sign-Extended, to a General Register")
                        (set-reg gpr rd (wrap 64 (la-s ,w (reg vr vj) imm))))
             collect `(defla ,(la-vec-symbol "VPICKVE2GR" suffix "U")
                        (:doc "Move an Element, Zero-Extended, to a General Register")
                        (set-reg gpr rd (la-u ,w (reg vr vj) imm))))))
(def-la-vgr)

;;; ---- Across the halves ----------------------------------------------------

(defmacro la-xr-lane (w r i)
  "element I of the 256 bits of XR number R"
  (let ((n (floor 128 w)) (v (gensym "I")))
    `(let ((,v ,i))
       (la-u ,w (if (< ,v ,n) (reg vr ,r) (reg xrh ,r)) (logand ,v ,(1- n))))))

(defmacro la-set-xr-lane (w r i x)
  (let ((n (floor 128 w)))
    `(if (< ,i ,n)
         (set-reg vr ,r (set-lane-le ,w (reg vr ,r) (logand ,i ,(1- n)) ,x))
         (set-reg xrh ,r (set-lane-le ,w (reg xrh ,r) (logand ,i ,(1- n)) ,x)))))

(defmacro la-set-xr (r lo hi)
  "XR number R from its two halves, both read before either is written"
  `(let ((lo ,lo) (hi ,hi))
     (set-reg vr ,r lo)
     (set-reg xrh ,r hi)))

(defmacro def-la-xv-lanes ()
  `(progn
     ,@(loop for (suffix w) in '((".W" 32) (".D" 64))
             collect `(defla ,(la-vec-symbol "XVINSGR2VR" suffix) (:doc "Insert a General Register into an Element")
                        (la-set-xr-lane ,w vd imm (wrap ,w (reg gpr rj))))
             collect `(defla ,(la-vec-symbol "XVPICKVE2GR" suffix)
                        (:doc "Move an Element, Sign-Extended, to a General Register")
                        (set-reg gpr rd (wrap 64 (sext ,w (la-xr-lane ,w vj imm)))))
             collect `(defla ,(la-vec-symbol "XVPICKVE2GR" suffix "U")
                        (:doc "Move an Element, Zero-Extended, to a General Register")
                        (set-reg gpr rd (la-xr-lane ,w vj imm)))
             collect `(defla ,(la-vec-symbol "XVINSVE0" suffix) (:doc "Insert the Source's Element 0")
                        (la-set-xr-lane ,w vd imm (la-u ,w (reg vr vj) 0)))
             collect `(defla ,(la-vec-symbol "XVPICKVE" suffix) (:doc "Extract an Element, Zeros Above It")
                        (la-set-xr vd (la-xr-lane ,w vj imm) 0)))
     ,@(loop for (suffix w) in (la-lane-set :bhwd)
             for fn = (la-vec-symbol "LV-VREPLVEI" suffix)
             collect `(defla ,(la-vec-symbol "XVREPL128VEI" suffix) (:doc "Replicate an Element within Each Half")
                        (la-set-xr vd (,fn cpu (reg vr vj) imm) (,fn cpu (reg xrh vj) imm)))
             collect `(defla ,(la-vec-symbol "XVREPLVE0" suffix) (:doc "Replicate Element 0")
                        (let ((v (vsplat ,w (la-u ,w (reg vr vj) 0))))
                          (la-set-xr vd v v))))))
(def-la-xv-lanes)

(defla xvreplve0.q (:doc "Replicate the Low Half")
  (let ((v (reg vr vj)))
    (la-set-xr vd v v)))

(defla xvperm.w (:doc "Permute Words by the Second Source's Indices")
  (la-set-xr vd
             (vlanes-le 32 4 (i) (la-xr-lane 32 vj (logand (la-u 32 (reg vr vk) i) 7)))
             (vlanes-le 32 4 (i) (la-xr-lane 32 vj (logand (la-u 32 (reg xrh vk) i) 7)))))

(defla xvpermi.d (:doc "Permute Doublewords by the Immediate")
  (la-set-xr vd
             (vlanes-le 64 2 (i) (la-xr-lane 64 vj (bit-field imm (* 2 i) 2)))
             (vlanes-le 64 2 (i) (la-xr-lane 64 vj (bit-field imm (+ (* 2 i) 4) 2)))))

(defmacro la-pick-half (sel)
  "the half SEL names: 0 and 1 the source's low and high, 2 and 3 the destination's"
  `(case ,sel (0 (reg vr vj)) (1 (reg xrh vj)) (2 (reg vr vd)) (t (reg xrh vd))))
(defla xvpermi.q (:doc "Each Half One of the Four of Source and Destination")
  (la-set-xr vd (la-pick-half (bit-field imm 0 2)) (la-pick-half (bit-field imm 4 2))))

;; every element of the 256 bits from the source's lowest, as many
(defmacro def-la-vext2xv ()
  `(progn
     ,@(loop for (to w) in '(("H" 16) ("W" 32) ("D" 64))
             append (loop for (from s) in '(("B" 8) ("H" 16) ("W" 32))
                          when (< s w)
                            append (loop for (u get) in '(("" la-s) ("U" la-u))
                                         for n = (floor 128 w)
                                         collect `(defla ,(la-vec-symbol "VEXT2XV." to u "." from u)
                                                    (:doc "Extend the Lowest Elements to Fill the Register")
                                                    (la-set-xr vd
                                                               (vlanes-le ,w ,n (i) (,get ,s (reg vr vj) i))
                                                               (vlanes-le ,w ,n (i) (,get ,s (reg vr vj) (+ i ,n))))))))))
(def-la-vext2xv)
