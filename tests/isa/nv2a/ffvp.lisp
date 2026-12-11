;;;; ffvp.lisp - the fixed vertex path on hand-made state: composite transform, skinning, texgen,
;;;;             texture matrices, lighting (infinite/local/spot/two-sided), fog, point parameters.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each line gives the value [XEMU] vsh-ff.c and vsh.c's arithmetic (read for
;;;; facts) gives, in parentheses, then the computed f32 bits.

(in-package :isa.nv2a)

(declaim (type nv2a *g*))
(defvar *g* (make-nv2a))
(declaim (type shade *sh*))
(defvar *sh* (make-shade))

(defun show (what v)
  (declare (type string what) (type u64 v))
  (host-write-string what) (host-write-string ": ") (host-write-hex v 8) (host-newline))

(defun km (method value) (declare (type u32 method value)) (kelvin-method *g* method value))

(defun set-mat4-ident (base scale)
  (declare (type u32 base) (type single-float scale))
  (dotimes (i 16)
    (km (+ base (* 4 i))
        (cond ((or (= i 0) (= i 5) (= i 10)) (f32-bits scale))
              ((= i 15) (f32-bits 1.0))
              (t 0)))))

(defun run-ffvp-basic ()
  (let ((g *g*) (sh *sh*))
    (nv2a-reset g)
    ;; composite rows (2 0 0 0) (0 3 0 0) (0 0 1 0) (0 0 0 2); the viewport offset (320, 240, 0, 0)
    (dotimes (i 16)
      (km (+ #x0680 (* 4 i))
          (case i (0 (f32-bits 2.0)) (5 (f32-bits 3.0)) (10 (f32-bits 1.0)) (15 (f32-bits 2.0)) (otherwise 0))))
    (km #x0A20 (f32-bits 320.0)) (km #x0A24 (f32-bits 240.0))
    (shade-reset sh)
    (shade-set-in sh 0 (vec4 1.0 2.0 0.5 1.0))
    (shade-set-in sh 3 (vec4 0.25 0.5 0.75 1.0))
    (shade-set-in sh 10 (vec4 0.5 0.125 0.0 1.0))
    (show "described (1)" (nv2a-ff-vertex g sh))
    (show "oPos.x 2 / 2 + 320 (43A08000)" (vec4-ref (shade-out sh 0) 0))
    (show "oPos.y 6 / 2 + 240 (43730000)" (vec4-ref (shade-out sh 0) 1))
    (show "oPos.z 0.5, not divided (3F000000)" (vec4-ref (shade-out sh 0) 2))
    (show "oPos.w 2 (40000000)" (vec4-ref (shade-out sh 0) 3))
    (show "oD0.y = diffuse.y (3F000000)" (vec4-ref (shade-out sh 3) 1))
    (show "oT1.y = attribute 10's y (3E000000)" (vec4-ref (shade-out sh 10) 1))
    ;; w = 0: clamped to bits 1F800000
    (shade-set-in sh 0 (vec4 1.0 2.0 0.5 0.0))
    (nv2a-ff-vertex g sh)
    (show "oPos.w of a w of +0 (1F800000)" (vec4-ref (shade-out sh 0) 3))))

(defun run-ffvp-skin-texgen ()
  (let ((g *g*) (sh *sh*))
    (nv2a-reset g)
    ;; composite = identity, MV0 = scale 2, MV1 = scale 4, IMMAT0 = identity, IMMAT1 = identity
    (set-mat4-ident #x0680 1.0)
    (set-mat4-ident #x0480 2.0)
    (set-mat4-ident #x04C0 4.0)
    (set-mat4-ident #x0580 1.0)
    (set-mat4-ident #x05C0 1.0)
    ;; skin mode 1 (2G: w0 = weight.x = 0.25, w1 = 1 - 0.25 = 0.75 -> effective scale 2*0.25 + 4*0.75 = 3.5)
    (km #x0328 1)
    (km #x03A4 1)                                        ; normalization on
    ;; texgen unit 0: S = OBJECT_LINEAR (plane 2,0,0,1), T = EYE_LINEAR (plane 0,1,0,0), R = NORMAL_MAP
    (km #x03C0 #x2401) (km #x03C4 #x2400) (km #x03C8 #x8511)
    (km #x0840 (f32-bits 2.0)) (km #x084C (f32-bits 1.0))
    (km #x0854 (f32-bits 1.0))
    ;; texgen unit 1: S = REFLECTION_MAP, T = SPHERE_MAP (infinite viewer: u = (0,0,1), n = (0,0,1) -> r = (0,0,-1))
    (km #x09CC 1)
    (km #x03D0 #x8512) (km #x03D4 #x2402)
    ;; texture matrix on unit 0: scale by 2
    (km #x0420 1)
    (set-mat4-ident #x06C0 2.0)
    (shade-reset sh)
    (shade-set-in sh 0 (vec4 1.0 2.0 0.0 1.0))
    (shade-set-in sh 1 (vec4 0.25 0.0 0.0 0.0))
    (shade-set-in sh 2 (vec4 0.0 0.0 3.0 0.0))           ; normal (0,0,3) -> normalized (0,0,1)
    (shade-set-in sh 9 (vec4 0.0 0.0 0.0 1.0))
    (show "skin+texgen ok (1)" (nv2a-ff-vertex g sh))
    (show "skinned oPos.x 1*3.5 (40600000)" (vec4-ref (shade-out sh 0) 0))
    (show "skinned oPos.y 2*3.5 (40E00000)" (vec4-ref (shade-out sh 0) 1))
    ;; oT0 before texmat: S = 2*1+1 = 3, T = tpos.y = 7, R = tnorm.z = 1; after scale 2: (6, 14, 2)
    (show "oT0.x (obj_linear 3 * texmat 2 = 6: 40C00000)" (vec4-ref (shade-out sh 9) 0))
    (show "oT0.y (eye_linear 7 * texmat 2 = 14: 41600000)" (vec4-ref (shade-out sh 9) 1))
    (show "oT0.z (normal_map 1 * texmat 2 = 2: 40000000)" (vec4-ref (shade-out sh 9) 2))
    ;; oT1: u=(0,0,1), n=(0,0,1) -> r = u - 2*dot(n,u)*n = (0,0,-1); r.x = 0, sphere T = 0*invM + 0.5 = 0.5
    (show "oT1.x reflection.x (00000000)" (vec4-ref (shade-out sh 10) 0))
    (show "oT1.y sphere_map 0.5 (3F000000)" (vec4-ref (shade-out sh 10) 1))))

(defun run-ffvp-lighting-fog-pts ()
  (let ((g *g*) (sh *sh*))
    (nv2a-reset g)
    (set-mat4-ident #x0680 1.0)
    (set-mat4-ident #x0480 1.0)
    (set-mat4-ident #x0580 1.0)
    ;; lighting on, two-sided on, specular on, separate specular on (bit 0) + alpha from material spec (bit 17)
    (km #x0314 1) (km #x17C4 1) (km #x03B8 1) (km #x0294 #x00020001)
    ;; scene ambient (0.1, 0, 0), material alpha 0.5, back scene ambient (0, 0.2, 0), back alpha 0.75
    (km #x0A10 (f32-bits 0.1)) (km #x03B4 (f32-bits 0.5))
    (km #x17A4 (f32-bits 0.2)) (km #x17AC (f32-bits 0.75))
    ;; specular params (L=0, M=0, N=1) -> pf = ndothv; back same
    (km #x09E8 (f32-bits 1.0)) (km #x1E30 (f32-bits 1.0))
    ;; light 0: INFINITE (type 1), light 1: SPOT (type 3) -> mask = 1 | (3 << 2) = #xD
    (km #x03BC #x0D)
    ;; light 0 (base #x1000): diffuse (0.5, 0, 0), specular (0, 1.0, 0), half vec (0,0,1), dir (0,0,1)
    (km #x100C (f32-bits 0.5)) (km #x101C (f32-bits 1.0))
    (km #x1030 (f32-bits 1.0)) (km #x103C (f32-bits 1.0))
    ;; back light 0 (base #x0C00): back diffuse (0, 0, 0.5)
    (km #x0C14 (f32-bits 0.5))
    ;; light 1 (base #x1080): diffuse (0, 0.5, 0), range 10.0, spot falloff (0,0,1), spot dir (0,0,1,0), pos (0,0,2), atten (1,0,0)
    (km #x1090 (f32-bits 0.5)) (km #x10A4 (f32-bits 10.0))
    (km #x10C8 (f32-bits 1.0)) (km #x10D4 (f32-bits 1.0))
    (km #x10E4 (f32-bits 2.0)) (km #x10E8 (f32-bits 1.0))
    ;; fog: LINEAR (#x2601), PLANAR (2), plane (0,0,1,0), params (2.0, -0.25) -> fac = 2.0 + 2.0*(-0.25) - 1.0 = 0.5
    (km #x02A4 1) (km #x029C #x2601) (km #x02A0 2)
    (km #x09D8 (f32-bits 1.0)) (km #x09C0 (f32-bits 2.0)) (km #x09C4 (f32-bits -0.25))
    ;; point params: p0=4, p1=0, p2=0, p3=8, p6=0, p7=1 -> raw=0.5, pts=0.5*8+1=5.0
    (km #x0318 1)
    (km #x0A30 (f32-bits 4.0)) (km #x0A3C (f32-bits 8.0)) (km #x0A4C (f32-bits 1.0))
    (shade-reset sh)
    (shade-set-in sh 0 (vec4 0.0 0.0 2.0 1.0))
    (shade-set-in sh 2 (vec4 0.0 0.0 1.0 0.0))
    (shade-set-in sh 4 (vec4 0.0 0.0 0.0 0.25))
    (show "lighting+fog+pts ok (1)" (nv2a-ff-vertex g sh))
    ;; light 0: ndotvp=1 -> od0.r = 0.1 + 0.5 = 0.6; light 1: pos=(0,0,2) == tpos -> d=0, vp=(0,0,0) -> ndotvp=0
    (show "oD0.r 0.1+0.5=0.6 (3F19999A)" (vec4-ref (shade-out sh 3) 0))
    (show "oD0.a material alpha 0.5 (3F000000)" (vec4-ref (shade-out sh 3) 3))
    (show "oD1.g specular 1.0 (3F800000)" (vec4-ref (shade-out sh 4) 1))
    (show "oD1.a spec alpha 0.25 (3E800000)" (vec4-ref (shade-out sh 4) 3))
    (show "oB0.g back scene amb 0.2 (3E4CCCCD)" (vec4-ref (shade-out sh 7) 1))
    (show "oB0.a back alpha 0.75 (3F400000)" (vec4-ref (shade-out sh 7) 3))
    (show "oFog.x linear planar 0.5 (3F000000)" (vec4-ref (shade-out sh 5) 0))
    (show "oPts.x point params 5.0 (40A00000)" (vec4-ref (shade-out sh 6) 0))
    ;; move vertex to (0,0,0) so light 1 (spot at (0,0,2)) shines along +z: vp=(0,0,1), d=2, s=1 -> full spot +0.5 green
    (shade-set-in sh 0 (vec4 0.0 0.0 0.0 1.0))
    (nv2a-ff-vertex g sh)
    (show "oD0.g spot light 0.5 (3F000000)" (vec4-ref (shade-out sh 3) 1))
    ;; undocumented skin mode 7: refused once, counted twice
    (km #x0328 7)
    (show "undocumented skin mode 7: refused (0)" (nv2a-ff-vertex g sh))
    (nv2a-ff-vertex g sh)
    (show "refused, counted twice (2)" (nv2a-refused g))))

(define-entry main "main" ()
  (run-ffvp-basic)
  (run-ffvp-skin-texgen)
  (run-ffvp-lighting-fog-pts))
