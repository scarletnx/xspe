;;;; cdm.lisp - the AGX guest's compute data master: the control stream of a compute command, a launch's USC words, its threads.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A compute command (DRM_ASAHI_CMD_COMPUTE) gives the GPU address of a control stream ([MESAAGX]
;;;; src/asahi/lib/decode.c, agxdecode_cdm): blocks whose type is bits 29-31 of the first word (the "CDM Block
;;;; Type" enumeration of gen/cmds.lisp). A launch is "CDM Launch Word 0" and "Word 1" (the pipeline: the
;;;; address of its USC words, from the queue's usc_exec_base), then on G14X with more than one cluster "CDM
;;;; Unk G14X", then by the mode the "CDM Global size" (in threads: libagx_dgc.h's agx_cdm_launch writes
;;;; grid.count, which hk_cmd_dispatch.c gives as groups times the local size) and the "CDM Local size", or
;;;; an indirect buffer (refused here). A stream link jumps (and with "With return" calls), a return comes back,
;;;; a barrier is 4 bytes, a terminate ends.
;;;;
;;;; The USC words (agxdecode_usc) set what the threads see: a Uniform (or Uniform high, 256 halves on) copies
;;;; halves from memory into the uniform registers, Shader gives the code's address (from usc_exec_base), and
;;;; the list ends with Preshader (its code runs once, on one thread, before the threads: it fills uniforms)
;;;; or No preshader. Shared, Registers, Sampler, Texture and Fragment properties are read past; a shader that
;;;; uses what they set (textures, threadgroup memory) is refused at its instruction.
;;;;
;;;; The threads: the threadgroups in x, then y, then z order; a threadgroup's threads split into SIMD groups of
;;;; 32 by their index (x fastest); a thread whose position in the grid is past the global size does not run
;;;; *(unverified: Metal's dispatchThreads; Mesa's Vulkan driver always gives a multiple)*. Each group runs to
;;;; its stop before the next. UNVERIFIED: no run on Apple hardware.

(in-package :isa.agx)

(defconstant +agx-step-limit+ 10000000)

(declaim (type (unsigned-byte 32) *agx-launches* *agx-groups-run* *agx-cdm-refusal*)
         (type (unsigned-byte 64) *agx-cdm-refusal-arg*))
(defvar *agx-launches* 0 "launches run")
(defvar *agx-groups-run* 0 "SIMD groups run")
(defvar *agx-cdm-refusal* 0 "the first refusal of the stream (not of an instruction): its code")
(defvar *agx-cdm-refusal-arg* 0)

(defconstant +agx-cdm-refuse-block+ 1)     ; a block type the stream does not give: the arg is its address
(defconstant +agx-cdm-refuse-mode+ 2)      ; an indirect launch: the arg is the mode
(defconstant +agx-cdm-refuse-usc+ 3)       ; a USC word of no known tag: the arg is its address
(defconstant +agx-cdm-refuse-loop+ 4)      ; more than +agx-cdm-max-blocks+ blocks, or calls nested past 4
(defconstant +agx-cdm-refuse-local+ 5)     ; a local size of 0 or past 1024 threads
(defconstant +agx-cdm-max-blocks+ 100000)

(defun agx-cdm-refuse (code arg)
  (declare (type (unsigned-byte 32) code) (type (unsigned-byte 64) arg))
  (when (= *agx-cdm-refusal* 0) (setq *agx-cdm-refusal* code *agx-cdm-refusal-arg* arg)))

;;; a structure's fields from GPU memory: word I of the structure at the variable BASE
(defmacro agx-at-word (i) `(agx-vm-read32u (wrap 64 (+ at (* 4 ,i)))))
(defmacro agx-field-at (struct field) `(agx-cmd-field ,struct ,field agx-at-word))

(defun agx-load-uniforms (start size buffer)
  "SIZE halves at BUFFER into the uniform registers from half START"
  (declare (type (unsigned-byte 32) start size) (type (unsigned-byte 64) buffer))
  (dotimes (k size)
    (setf (aref *agx-uniforms* (logand (+ start k) 511)) (agx-vm-read (wrap 64 (+ buffer (* 2 k))) 2))))

(defun agx-thread-reset (cpu)
  (declare (type agx cpu))
  (dotimes (k 256) (setf (aref (agx-r cpu) k) 0))
  (dotimes (k 128) (setf (aref (agx-srs cpu) k) 0))
  (setf (agx-live cpu) 0 (agx-exec cpu) 0 (agx-sp cpu) 0
        (agx-sample-mask cpu) #xFFFF (agx-depth cpu) 0 (agx-stencil cpu) 0
        (agx-frag-x cpu) 0 (agx-frag-y cpu) 0))

(defun agx-launch (usc-base pipeline gx gy gz lx ly lz)
  "run one launch: 0, or the first refusal's code (of the instructions, else of the stream)"
  (declare (type (unsigned-byte 64) usc-base pipeline) (type (unsigned-byte 32) gx gy gz lx ly lz))
  (let ((at pipeline) (code 0) (pre 0) (end 0) (words 0))
    (declare (type (unsigned-byte 64) at code pre))
    ;; the USC words
    (loop while (and (= end 0) (= *agx-cdm-refusal* 0))
          do (let ((tag (agx-vm-read at 1)))
               (incf words)
               (cond ((> words 256) (agx-cdm-refuse +agx-cdm-refuse-loop+ at))
                     ((= tag (agx-cenum-value-ct "USC Control" "Uniform"))
                      (agx-load-uniforms (agx-field-at "USC Uniform" "Start (halfs)")
                                         (agx-field-at "USC Uniform" "Size (halfs)")
                                         (agx-field-at "USC Uniform" "Buffer"))
                      (setq at (wrap 64 (+ at (agx-struct-bytes-ct "USC Uniform")))))
                     ((= tag (agx-cenum-value-ct "USC Control" "Uniform high"))
                      (agx-load-uniforms (+ 256 (agx-field-at "USC Uniform High" "Start (halfs)"))
                                         (agx-field-at "USC Uniform High" "Size (halfs)")
                                         (agx-field-at "USC Uniform High" "Buffer"))
                      (setq at (wrap 64 (+ at (agx-struct-bytes-ct "USC Uniform High")))))
                     ((= tag (agx-cenum-value-ct "USC Control" "Shader"))
                      (setq code (wrap 64 (+ usc-base (agx-field-at "USC Shader" "Code"))))
                      (setq at (wrap 64 (+ at (agx-struct-bytes-ct "USC Shader")))))
                     ((= tag (agx-cenum-value-ct "USC Control" "Preshader"))
                      (setq pre (wrap 64 (+ usc-base (agx-field-at "USC Preshader" "Code"))) end 1))
                     ((= tag (agx-cenum-value-ct "USC Control" "No preshader")) (setq end 1))
                     ((= tag (agx-cenum-value-ct "USC Control" "Shared"))
                      (setq at (wrap 64 (+ at (agx-struct-bytes-ct "USC Shared")))))
                     ((= tag (agx-cenum-value-ct "USC Control" "Registers"))
                      (setq at (wrap 64 (+ at (agx-struct-bytes-ct "USC Registers")))))
                     ((= tag (agx-cenum-value-ct "USC Control" "Sampler"))
                      (setq at (wrap 64 (+ at (agx-struct-bytes-ct "USC Sampler")))))
                     ((= tag (agx-cenum-value-ct "USC Control" "Texture"))
                      (setq at (wrap 64 (+ at (agx-struct-bytes-ct "USC Texture")))))
                     ((= tag (agx-cenum-value-ct "USC Control" "Fragment properties"))
                      (setq at (wrap 64 (+ at (agx-struct-bytes-ct "USC Fragment Properties")))))
                     (t (agx-cdm-refuse +agx-cdm-refuse-usc+ at)))))
    (when (or (= lx 0) (= ly 0) (= lz 0) (> (* lx ly lz) 1024)) (agx-cdm-refuse +agx-cdm-refuse-local+ (* lx ly lz)))
    (when (/= *agx-cdm-refusal* 0) (return-from agx-launch *agx-cdm-refusal*))
    (setq *agx-launches* (wrap 32 (1+ *agx-launches*)))
    ;; the preshader, on one thread
    (when (/= pre 0)
      (dotimes (l +agx-simd+) (agx-thread-reset (aref *agx-lanes* l)))
      (let ((t0 (aref *agx-lanes* 0))) (setf (agx-live t0) 1 (agx-exec t0) 1))
      (setq *agx-simdgroups* 1)
      (agx-run-simdgroup pre +agx-step-limit+))
    ;; the threadgroups
    (let* ((tx (ceiling gx lx)) (ty (ceiling gy ly)) (tz (ceiling gz lz)) (n (* lx ly lz))
           (groups (ceiling n +agx-simd+)))
      (setq *agx-simdgroups* groups)
      (dotimes (z tz)
        (dotimes (y ty)
          (dotimes (x tx)
            (dotimes (k 65536) (setf (aref *agx-local-mem* k) 0))
            (dotimes (g groups)
              (when (= *agx-refusal* 0)
                (dotimes (l +agx-simd+)
                  (let* ((cpu (aref *agx-lanes* l)) (i (+ (* g +agx-simd+) l))
                         (ix (mod i lx)) (iy (mod (floor i lx) ly)) (iz (floor i (* lx ly)))
                         (px (+ (* x lx) ix)) (py (+ (* y ly) iy)) (pz (+ (* z lz) iz))
                         (sr (agx-srs cpu)))
                    (agx-thread-reset cpu)
                    (when (and (< i n) (< px gx) (< py gy) (< pz gz))
                      (setf (agx-live cpu) 1 (agx-exec cpu) 1)
                      (setf (aref sr (agx-sr-number "threadgroup_in_grid_x")) x
                            (aref sr (agx-sr-number "threadgroup_in_grid_y")) y
                            (aref sr (agx-sr-number "threadgroup_in_grid_z")) z
                            (aref sr (agx-sr-number "threads_per_threadgroup_x")) lx
                            (aref sr (agx-sr-number "threads_per_threadgroup_y")) ly
                            (aref sr (agx-sr-number "threads_per_threadgroup_z")) lz
                            (aref sr (agx-sr-number "dispatch_threads_per_threadgroup_x")) lx
                            (aref sr (agx-sr-number "dispatch_threads_per_threadgroup_y")) ly
                            (aref sr (agx-sr-number "dispatch_threads_per_threadgroup_z")) lz
                            (aref sr (agx-sr-number "thread_in_threadgroup_x")) ix
                            (aref sr (agx-sr-number "thread_in_threadgroup_y")) iy
                            (aref sr (agx-sr-number "thread_in_threadgroup_z")) iz
                            (aref sr (agx-sr-number "thread_index_in_threadgroup")) i
                            (aref sr (agx-sr-number "thread_index_in_simdgroup")) l
                            (aref sr (agx-sr-number "simdgroup_index_in_threadgroup")) g
                            (aref sr (agx-sr-number "thread_in_grid_x")) px
                            (aref sr (agx-sr-number "thread_in_grid_y")) py
                            (aref sr (agx-sr-number "thread_in_grid_z")) pz))))
                (setq *agx-groups-run* (wrap 32 (1+ *agx-groups-run*)))
                (agx-run-simdgroup code +agx-step-limit+)))))))
    (if (/= *agx-refusal* 0) *agx-refusal* *agx-cdm-refusal*)))

(defun agx-cdm-run (usc-base stream)
  "run the control stream at STREAM to its terminate: 0, or the first refusal's code"
  (declare (type (unsigned-byte 64) usc-base stream))
  (let ((at stream) (blocks 0) (done 0) (depth 0) (r0 0) (r1 0) (r2 0) (r3 0))
    (declare (type (unsigned-byte 64) at r0 r1 r2 r3) (type (unsigned-byte 32) blocks depth))
    (loop while (and (= done 0) (= *agx-cdm-refusal* 0) (= *agx-refusal* 0))
          do (let ((ty (ash (agx-vm-read32u at) -29)))
               (incf blocks)
               (cond ((> blocks +agx-cdm-max-blocks+) (agx-cdm-refuse +agx-cdm-refuse-loop+ at))
                     ((= ty (agx-cenum-value-ct "CDM Block Type" "Launch"))
                      (let ((mode (agx-field-at "CDM Launch Word 0" "Mode"))
                            (pipeline (let ((at (wrap 64 (+ at 4)))) (agx-field-at "CDM Launch Word 1" "Pipeline"))))
                        (setq at (wrap 64 (+ at 8)))
                        (when (and (>= (agx-model-param :generation) 14) (> (agx-model-param :num-clusters) 1))
                          (setq at (wrap 64 (+ at (agx-struct-bytes-ct "CDM Unk G14X")))))
                        (if (/= mode (agx-cenum-value-ct "CDM Mode" "Direct"))
                            (agx-cdm-refuse +agx-cdm-refuse-mode+ mode)
                            (let ((gx (agx-field-at "CDM Global size" "X")) (gy (agx-field-at "CDM Global size" "Y"))
                                  (gz (agx-field-at "CDM Global size" "Z")))
                              (setq at (wrap 64 (+ at (agx-struct-bytes-ct "CDM Global size"))))
                              (let ((lx (agx-field-at "CDM Local size" "X")) (ly (agx-field-at "CDM Local size" "Y"))
                                    (lz (agx-field-at "CDM Local size" "Z")))
                                (setq at (wrap 64 (+ at (agx-struct-bytes-ct "CDM Local size"))))
                                (agx-launch usc-base (wrap 64 (+ usc-base pipeline)) gx gy gz lx ly lz))))))
                     ((= ty (agx-cenum-value-ct "CDM Block Type" "Stream Link"))
                      (let ((target (logior (agx-field-at "CDM Stream Link" "Target lo")
                                            (ash (the (unsigned-byte 64) (agx-field-at "CDM Stream Link" "Target hi")) 32)))
                            (ret (wrap 64 (+ at (agx-struct-bytes-ct "CDM Stream Link")))))
                        (when (= (agx-field-at "CDM Stream Link" "With return") 1)
                          (cond ((= depth 0) (setq r0 ret)) ((= depth 1) (setq r1 ret))
                                ((= depth 2) (setq r2 ret)) ((= depth 3) (setq r3 ret))
                                (t (agx-cdm-refuse +agx-cdm-refuse-loop+ at)))
                          (incf depth))
                        (setq at target)))
                     ((= ty (agx-cenum-value-ct "CDM Block Type" "Stream Return"))
                      (if (= depth 0)
                          (setq done 1)
                          (progn (decf depth)
                                 (setq at (cond ((= depth 0) r0) ((= depth 1) r1) ((= depth 2) r2) (t r3))))))
                     ((= ty (agx-cenum-value-ct "CDM Block Type" "Stream Terminate")) (setq done 1))
                     ((= ty (agx-cenum-value-ct "CDM Block Type" "Barrier"))
                      (setq at (wrap 64 (+ at (agx-struct-bytes-ct "CDM Barrier")))))
                     (t (agx-cdm-refuse +agx-cdm-refuse-block+ at)))))
    (if (/= *agx-refusal* 0) *agx-refusal* *agx-cdm-refusal*)))
