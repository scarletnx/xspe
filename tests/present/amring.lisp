;;;; amring.lisp - GPU-free test (am_raster_ring): amraster.lisp over gputrack.lisp verifying
;;;; N=2 and N=3 in-flight ring slot rotation, disjoint BO slices, pipelined deferred FNV-1a RGB
;;;; hashing (strict FIFO, duplicate refusal, sync hash-rgb flush, poll-complete, settle), and
;;;; 4 KiB dirty-chunk hash-skip, contiguous coalescing, and GPU-write invalidation on rdnaexec.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun present-pair-summary () nil)

(defparameter *ring-ib-runs* 0)
(defparameter *ring-last-dispatches* 0)
(defparameter *ring-last-acquires* 0)
(defparameter *ring-fail* 0)

(defun ring-check (label got want)
  (if (= got want)
      (format t "ok ~A (~D)~%" label got)
      (progn
        (incf *ring-fail*)
        (format t "FAIL ~A got=~D want=~D~%" label got want))))

;; Execute every submitted PM4 IB on rdnaexec.lisp (using active slot's *amr-bo-ib*!)
(defun amr-on-submit (ib-dwords)
  (declare (type u32 ib-dwords))
  (let* ((g *am*)
         (ib-m (aref (amdgpu-bo-map g) *amr-bo-ib*))
         (sh-m (aref (amdgpu-bo-map g) *amr-bo-sh*))
         (sh-base (aref (amdgpu-bo-va g) *amr-bo-sh*))
         (pgm-lo 0) (pgm-hi 0) (local-x 32) (ka-lo 0) (ka-hi 0) (pos 0)
         (n-disp 0) (n-acq 0))
    (isa.rdna:rdna-exec-reset-mem)
    (dolist (slot (list *amr-bo-ka* *amr-bo-mem* *amr-bo-up* *amr-bo-out* *amr-bo-rb*))
      (let ((va (aref (amdgpu-bo-va g) slot))
            (sz (aref (amdgpu-bo-bytes g) slot))
            (m  (aref (amdgpu-bo-map g) slot)))
        (isa.rdna:rdna-exec-map-va va sz)
        (dotimes (i (ash sz -2))
          (isa.rdna:rdna-exec-mem-write32 (+ va (* i 4)) (host-amdgpu-map-read32 m (* i 4))))))
    (incf *ring-ib-runs*)
    (loop while (< pos ib-dwords)
          do (let ((hdr (host-amdgpu-map-read32 ib-m (* pos 4))))
               (if (= hdr #xFFFF1000)
                   (incf pos)
                   (let ((op (ldb (byte 8 8) hdr))
                         (cnt (+ 1 (ldb (byte 14 16) hdr))))
                     (cond
                       ((= op #x76) ; PKT3_SET_SH_REG
                        (let ((reg (host-amdgpu-map-read32 ib-m (* (+ pos 1) 4))))
                          (dotimes (k (- cnt 1))
                            (let ((r (+ reg k))
                                  (v (host-amdgpu-map-read32 ib-m (* (+ pos 2 k) 4))))
                              (case r
                                (#x20C (setq pgm-lo v))
                                (#x20D (setq pgm-hi v))
                                (#x207 (setq local-x v))
                                (#x240 (setq ka-lo v))
                                (#x241 (setq ka-hi v)))))))
                       ((= op #x15) ; PKT3_DISPATCH_DIRECT
                        (let* ((gx (host-amdgpu-map-read32 ib-m (* (+ pos 1) 4)))
                               (gy (host-amdgpu-map-read32 ib-m (* (+ pos 2) 4)))
                               (sh-va (logior (ash pgm-lo 8) (ash pgm-hi 40)))
                               (sh-off (- sh-va sh-base))
                               (ka-va (logior ka-lo (ash ka-hi 32)))
                               (wave (isa.rdna:make-rdna)))
                          (let ((ndw 0))
                            (loop while (< ndw 16384)
                                  do (let ((w (host-amdgpu-map-read32 sh-m (+ sh-off (* ndw 4)))))
                                       (isa.rdna:rdna-exec-prog-put ndw w)
                                       (incf ndw)
                                       (when (= w #xBF810000) (return))))
                            (isa.rdna:rdna-exec-set-nprog ndw))
                          (dotimes (y gy)
                            (dotimes (x gx)
                              (isa.rdna:rdna-exec-init wave #xFFFFFFFF 0)
                              (isa.rdna:rdna-sgpr-set64 wave 0 ka-va)
                              (isa.rdna:rdna-sgpr-set32 wave 2 x)
                              (isa.rdna:rdna-sgpr-set32 wave 3 y)
                              (dotimes (l local-x) (isa.rdna:rdna-vgpr-set32 wave 0 l l))
                              (let ((st (isa.rdna:rdna-exec-run wave 500000)))
                                (unless (= st isa.rdna:+rdna-exec-ended+)
                                  (error "am_raster_ring: dispatch stopped status ~D bad-op ~D"
                                         st isa.rdna:*rdna-exec-bad-op*)))))
                          (incf n-disp)))
                       ((= op #x58) ; PKT3_ACQUIRE_MEM
                        (incf n-acq)))
                     (incf pos (+ 1 cnt))))))
    (setq *ring-last-dispatches* n-disp *ring-last-acquires* n-acq)
    (dolist (slot (list *amr-bo-mem* *amr-bo-out* *amr-bo-rb*))
      (let ((va (aref (amdgpu-bo-va g) slot))
            (sz (aref (amdgpu-bo-bytes g) slot))
            (m  (aref (amdgpu-bo-map g) slot)))
        (dotimes (i (ash sz -2))
          (host-amdgpu-map-write32 m (* i 4) (isa.rdna:rdna-exec-mem-read32 (+ va (* i 4))))))))
  nil)

;; Shader 1: write unique RGB picture out(x, y) from param(5) = frame seed
(defun build-pic-shader ()
  (sx-begin)
  (let* ((x (sx-gid 0)) (y (sx-gid 1))
         (inv (sx (and (< x (param :w)) (< y (param :h)))))
         (m (sx-when-begin inv)))
    (let* ((v (sx (+ (param 5) (+ (* y 257) (* x 17)))))
           (r (sx (logand v 255)))
           (g (sx (logand (lsr v 8) 255)))
           (b (sx (logand (lsr v 16) 255))))
      (sx-out-write x y r g b))
    (sx-when-end m))
  (sx-end))

;; Shader 2: XOR first 4 words of row 0 in VRAM with param(5)
(defun build-vram-xor-shader ()
  (sx-begin)
  (let* ((x (sx-gid 0)) (y (sx-gid 1))
         (inv (sx (and (< x (param :w)) (< y (param :h)))))
         (m (sx-when-begin inv)))
    (sx-mem-write x y (sx (logxor (mem x y) (param 5))))
    (sx-when-end m))
  (sx-end))

(defun cpu-pic-hash (seed w h)
  (let ((hash #xCBF29CE484222325))
    (dotimes (y h)
      (dotimes (x w)
        (let* ((v (wrap 32 (+ seed (* y 257) (* x 17))))
               (rgb (logior (ash (ldb (byte 8 0) v) 16)
                            (ash (ldb (byte 8 8) v) 8)
                            (ldb (byte 8 16) v))))
          (setq hash (wrap 64 (* (logxor hash rgb) #x100000001B3))))))
    hash))

(defun render-pic-frame (pipe seed w h)
  (let ((img (present-raster-output w h))
        (blk (present-raster-block)))
    (present-raster-put32 (+ blk (* 5 4)) seed)
    (present-raster-dispatch pipe blk w h)
    img))

;;; ---- Setup reference gfx1036 kernel --------------------------------------------------------------

(setq isa.rdna::*amdgpu-ref-mode* :amdgpu
      isa.rdna::*amdgpu-ref-nodes* '((149 #x13C0))
      isa.rdna::*amdgpu-ref-trace* nil
      *amr-ib-bytes*       65536
      *amr-shader-bytes*   65536
      *amr-kernarg-bytes*  16384
      *amr-upload-bytes*   65536
      *amr-out-bytes*      16384
      *amr-readback-bytes* 32768)

;;; ---- Test 1: N=2 ring + gshashlater-style deferred FIFO RGB hashing ------------------------------

(format t "--- Test 1: N=2 ring & deferred FIFO RGB hashing ---~%")
(setq *amr-ring-slots* 2)
(present-open 32 16 2)
(ring-check "n2 open" (present-raster-memory 64 64 32) 0)
(ring-check "n2 slot-count" (gputrack:gt-slot-count gputrack:*gputrack*) 2)
(ring-check "n2 disjoint ib BOs" (if (/= (aref *amr-bo-ibs* 0) (aref *amr-bo-ibs* 1)) 1 0) 1)
(ring-check "n2 disjoint pic-off" (if (/= (gputrack:gputrack-slot-pic-off gputrack:*gputrack* 0)
                                          (gputrack:gputrack-slot-pic-off gputrack:*gputrack* 1)) 1 0) 1)

(build-pic-shader)
(let* ((pipe (present-raster-module-pipeline))
       (w 16) (h 8)
       (want (make-array 8 :element-type 'u64 :initial-element 0))
       (asked (make-array 8 :element-type 'u32 :initial-element 0))
       (asked-n 0) (taken 0) (hash-bad 0))
  (dotimes (k 8)
    (let* ((seed (wrap 32 (+ #x010203 (* k #x13579B))))
           (img (render-pic-frame pipe seed w h)))
      (setf (aref want k) (cpu-pic-hash seed w h))
      (cond
        ((= k 5)
         ;; Synchronous hash-rgb: retires Frames 3 & 4 in FIFO before returning Frame 5's hash
         (let ((h5 (present-raster-hash-rgb img w h)))
           (unless (= h5 (aref want 5)) (incf hash-bad))
           (ring-check "n2 f5 sync ready-before-take" (present-raster-hashes) 2)
           (loop while (> (present-raster-hashes) 0) do
             (let ((got (present-raster-hash-take))
                   (fk (aref asked taken)))
               (unless (= got (aref want fk)) (incf hash-bad))
               (incf taken)))))
        (t
         (let ((r (present-raster-hash-later img w h)))
           (unless (= r 0) (incf *ring-fail*))
           (setf (aref asked asked-n) k)
           (incf asked-n)
           (when (= k 6)
             ;; Duplicate hash-later in same frame must be refused (-1)
             (ring-check "n2 f6 dup hash-later refused" (if (= (present-raster-hash-later img w h) -1) 1 0) 1)))))
      (present-frame-end *present* img)
      (when (= k 0) (ring-check "n2 f0 zero waits" (gputrack:gt-waits gputrack:*gputrack*) 0))
      (when (= k 0) (ring-check "n2 f0 ready==0" (present-raster-hashes) 0))
      (when (= k 1) (ring-check "n2 f1 zero waits" (gputrack:gt-waits gputrack:*gputrack*) 0))
      (when (= k 1) (ring-check "n2 f1 ready==0" (present-raster-hashes) 0))
      (when (= k 2) (ring-check "n2 f2 waited oldest (1)" (gputrack:gt-waits gputrack:*gputrack*) 1))
      (when (= k 2) (ring-check "n2 f2 ready==1" (present-raster-hashes) 1))
      (loop while (> (present-raster-hashes) 0) do
        (let ((got (present-raster-hash-take))
              (fk (aref asked taken)))
          (unless (= got (aref want fk)) (incf hash-bad))
          (incf taken)))))
  (ring-check "n2 pre-settle in-flight" (gputrack:gt-slot-in-flight gputrack:*gputrack*) 2)
  (present-raster-hashes-settle)
  (ring-check "n2 post-settle ready==2" (present-raster-hashes) 2)
  (loop while (> (present-raster-hashes) 0) do
    (let ((got (present-raster-hash-take))
          (fk (aref asked taken)))
      (unless (= got (aref want fk)) (incf hash-bad))
      (incf taken)))
  (ring-check "n2 all 7 deferred taken" taken 7)
  (ring-check "n2 all 8 hashes exact" hash-bad 0)
  (ring-check "n2 outputs shown" *amr-outputs* 8))
(present-close)

;;; ---- Test 2: N=3 ring rotation + non-blocking amr-poll-complete ----------------------------------

(format t "--- Test 2: N=3 ring & amr-poll-complete ---~%")
(setq *amr-ring-slots* 3)
(present-open 32 16 2)
(ring-check "n3 open" (present-raster-memory 64 64 32) 0)
(ring-check "n3 slot-count" (gputrack:gt-slot-count gputrack:*gputrack*) 3)
(ring-check "n3 3 distinct ib BOs"
            (if (and (/= (aref *amr-bo-ibs* 0) (aref *amr-bo-ibs* 1))
                     (/= (aref *amr-bo-ibs* 1) (aref *amr-bo-ibs* 2))
                     (/= (aref *amr-bo-ibs* 0) (aref *amr-bo-ibs* 2)))
                1 0)
            1)

(build-pic-shader)
(let* ((pipe (present-raster-module-pipeline))
       (w 16) (h 8)
       (want (make-array 6 :element-type 'u64 :initial-element 0))
       (taken 0) (hash-bad 0))
  ;; Frames 0, 1, 2 -> 3 in flight with ZERO WAIT_CS calls!
  (dotimes (k 3)
    (let* ((seed (wrap 32 (+ #x200000 (* k #x24681))))
           (img (render-pic-frame pipe seed w h)))
      (setf (aref want k) (cpu-pic-hash seed w h))
      (present-raster-hash-later img w h)
      (present-frame-end *present* img)))
  (ring-check "n3 f0..2 zero waits" (gputrack:gt-waits gputrack:*gputrack*) 0)
  (ring-check "n3 f0..2 in-flight==3" (gputrack:gt-slot-in-flight gputrack:*gputrack*) 3)
  (ring-check "n3 f0..2 ready==0" (present-raster-hashes) 0)

  ;; Non-blocking poll retires fences 1 & 2 with ZERO WAIT_CS!
  (amr-poll-complete 2)
  (ring-check "n3 poll-complete 2 zero waits" (gputrack:gt-waits gputrack:*gputrack*) 0)
  (ring-check "n3 poll-complete 2 in-flight==1" (gputrack:gt-slot-in-flight gputrack:*gputrack*) 1)
  (ring-check "n3 poll-complete 2 ready==2" (present-raster-hashes) 2)
  (loop while (> (present-raster-hashes) 0) do
    (unless (= (present-raster-hash-take) (aref want taken)) (incf hash-bad))
    (incf taken))

  ;; Frames 3, 4 fit in freed slots 0, 1 with ZERO extra waits!
  (dotimes (j 2)
    (let* ((k (+ 3 j))
           (seed (wrap 32 (+ #x200000 (* k #x24681))))
           (img (render-pic-frame pipe seed w h)))
      (setf (aref want k) (cpu-pic-hash seed w h))
      (present-raster-hash-later img w h)
      (present-frame-end *present* img)))
  (ring-check "n3 f3..4 still zero waits" (gputrack:gt-waits gputrack:*gputrack*) 0)
  (ring-check "n3 f3..4 in-flight==3" (gputrack:gt-slot-in-flight gputrack:*gputrack*) 3)

  ;; Frame 5 wraps ring -> waits ONLY for oldest fence 3 (1 wait total)!
  (let* ((seed (wrap 32 (+ #x200000 (* 5 #x24681))))
         (img (render-pic-frame pipe seed w h)))
    (setf (aref want 5) (cpu-pic-hash seed w h))
    (present-raster-hash-later img w h)
    (present-frame-end *present* img))
  (ring-check "n3 f5 waits==1" (gputrack:gt-waits gputrack:*gputrack*) 1)
  (ring-check "n3 f5 ready==1" (present-raster-hashes) 1)

  ;; Settle remaining -> strict FIFO order across all 6 frames!
  (present-raster-hashes-settle)
  (loop while (> (present-raster-hashes) 0) do
    (unless (= (present-raster-hash-take) (aref want taken)) (incf hash-bad))
    (incf taken))
  (ring-check "n3 all 6 deferred taken" taken 6)
  (ring-check "n3 all 6 hashes exact" hash-bad 0)
  (ring-check "n3 outputs shown" *amr-outputs* 6))
(present-close)

;;; ---- Test 3: 4 KiB dirty-chunk hash-skip, contiguous coalescing & GPU-write invalidation ---------

(format t "--- Test 3: 4 KiB dirty-chunk upload hash-skip & coalescing ---~%")
;; 1024 x 16 x 32-bit VRAM = 64 KiB = 16 x 4 KiB chunks (1 row == 1 chunk!)
;; Keep BOs compact so ka + mem + up + out + rb fits inside rdnaexec's 512 KiB flat store:
;;   mem=64K, ka=16K, up=64K (2x32K), out=16K, rb=32K -> total 192 KiB <= 512 KiB
(setq *amr-ring-slots* 2
      *amr-upload-bytes* 65536
      *amr-readback-bytes* 32768)
(present-open 32 16 2)
(ring-check "4k open 1024x16x32" (present-raster-memory 1024 16 32) 0)

(build-vram-xor-shader)
(let ((xor-pipe (present-raster-module-pipeline)))
  (flet ((upload-4rows (p0 p1 p2 p3)
           (let ((at (present-raster-upload-begin 1024 4))
                 (pats (vector p0 p1 p2 p3)))
             (dotimes (r 4)
               (let ((base (+ at (* r 4096)))
                     (pat (aref pats r)))
                 (dotimes (x 1024)
                   (present-raster-put32 (+ base (* x 4)) (wrap 32 (+ pat x))))))
             (present-raster-upload 0 0 1024 4 at)))
         (verify-4rows (p0 p1 p2 p3)
           (present-raster-read 0 0 1024 4)
           (let ((pats (vector p0 p1 p2 p3)) (bad 0))
             (dotimes (r 4)
               (let ((pat (aref pats r)))
                 (dotimes (x 1024)
                   (unless (= (present-raster-get (* (+ (* r 1024) x) 4) 4) (wrap 32 (+ pat x)))
                     (incf bad)))))
             bad)))
    ;; 1. Cold upload of 4 rows -> 1 coalesced GPU upload, 0 hash-skips
    (upload-4rows #x1000 #x2000 #x3000 #x4000)
    (ring-check "4k cold uploads==1" *amr-uploads* 1)
    (ring-check "4k cold hash-skips==0" (gputrack:gt-hash-skips gputrack:*gputrack*) 0)
    (ring-check "4k cold readback apart" (verify-4rows #x1000 #x2000 #x3000 #x4000) 0)

    ;; 2. Rows 0 & 2 unchanged, rows 1 & 3 changed -> 2 hash-skips, 2 disjoint GPU uploads!
    (upload-4rows #x1000 #x2222 #x3000 #x4444)
    (ring-check "4k split uploads==3" *amr-uploads* 3)
    (ring-check "4k split hash-skips==2" (gputrack:gt-hash-skips gputrack:*gputrack*) 2)
    (ring-check "4k split readback apart" (verify-4rows #x1000 #x2222 #x3000 #x4444) 0)

    ;; 3. Rows 0 & 3 unchanged, contiguous rows 1 & 2 changed -> 2 more hash-skips, 1 coalesced upload!
    (upload-4rows #x1000 #x5555 #x6666 #x4444)
    (ring-check "4k coal uploads==4" *amr-uploads* 4)
    (ring-check "4k coal hash-skips==4" (gputrack:gt-hash-skips gputrack:*gputrack*) 4)
    (ring-check "4k coal readback apart" (verify-4rows #x1000 #x5555 #x6666 #x4444) 0)

    ;; 4. All 4 rows unchanged -> 4 more hash-skips, ZERO GPU uploads!
    (upload-4rows #x1000 #x5555 #x6666 #x4444)
    (ring-check "4k noop uploads==4" *amr-uploads* 4)
    (ring-check "4k noop hash-skips==8" (gputrack:gt-hash-skips gputrack:*gputrack*) 8)

    ;; 5. GPU compute dispatch mutates row 0, then CPU re-uploads OLD row 0 data -> MUST NOT falsely skip!
    (let ((blk (present-raster-block)))
      (present-raster-put32 (+ blk (* 5 4)) #x5A5A5A5A)
      (present-raster-dispatch xor-pipe blk 4 1))
    (upload-4rows #x1000 #x5555 #x6666 #x4444)
    (ring-check "4k post-gpu-write re-uploaded (uploads==5)" *amr-uploads* 5)
    (ring-check "4k post-gpu-write readback restored" (verify-4rows #x1000 #x5555 #x6666 #x4444) 0)))

(present-close)

;;; ---- Test 4: Per-submit dispatch cap, wave32 work cap, no double-acquire & AT lifetime safety ----

(format t "--- Test 4: Per-submit dispatch & work caps ---~%")
;; Shader 3: write (param 5) + x into VRAM row (param 6)
(defun build-row-fill-shader ()
  (sx-begin)
  (let* ((x (sx-gid 0)) (y (sx-gid 1))
         (inv (sx (and (< x (param :w)) (< y (param :h)))))
         (m (sx-when-begin inv)))
    (sx-mem-write x (sx (+ (param 6) y)) (sx (+ (param 5) x)))
    (sx-when-end m))
  (sx-end))

(setq *amr-ring-slots* 2
      *amr-upload-bytes* 65536
      *amr-readback-bytes* 32768
      *amr-max-submit-dispatches* 3
      *amr-max-submit-work* 0)
(present-open 32 16 2)
(ring-check "cap open 64x64x32" (present-raster-memory 64 64 32) 0)

(build-row-fill-shader)
(let ((fill-pipe (present-raster-module-pipeline)))
  (build-pic-shader)
  (let ((pic-pipe (present-raster-module-pipeline)))
    (ring-check "cap compile pipes" *amr-npipes* 2)
    ;; 7 dispatches with cap=3:
    ;;   0,1,2 -> slot 0 (0 submits); 3's block flushes slot 0 (1 early, 3 disp, 4 acq: 1 icache + 3 disp, no dup!);
    ;;   3,4,5 -> slot 1 (1 submit);  6's block flushes slot 1 (2 early, 3 disp, 3 acq: no dup!);
    ;;   6     -> slot 0; final flush submits slot 0 (3 submits total).
    (dotimes (k 7)
      (let ((blk (present-raster-block)))
        (ring-check (format nil "cap d~D at-in-slot" k) (amr-at-in-slot-p blk *amr-slot*) 1)
        (present-raster-put32 (+ blk (* 5 4)) (wrap 32 (+ #xA000 (* k #x100))))
        (present-raster-put32 (+ blk (* 6 4)) k)
        (present-raster-dispatch fill-pipe blk 8 1)
        (when (= k 2)
          (ring-check "cap after 3rd disp submits==0" *amr-submits* 0)
          (ring-check "cap after 3rd disp pending==3" *amr-pending* 3))
        (when (= k 3)
          (ring-check "cap 4th block flushed early==1" *amr-early* 1)
          (ring-check "cap 1st submit dispatches==3" *ring-last-dispatches* 3)
          (ring-check "cap 1st submit no dup acquire (4)" *ring-last-acquires* 4))
        (when (= k 6)
          (ring-check "cap 7th block flushed early==2" *amr-early* 2)
          (ring-check "cap 2nd submit dispatches==3" *ring-last-dispatches* 3)
          (ring-check "cap 2nd submit no dup acquire (3)" *ring-last-acquires* 3))))
    (present-raster-flush)
    (ring-check "cap post-flush submits==3" *amr-submits* 3)
    (present-raster-read 0 0 8 7)
    (let ((bad 0))
      (dotimes (r 7)
        (dotimes (x 8)
          (let ((got (present-raster-get (* (+ (* r 8) x) 4) 4))
                (want (wrap 32 (+ #xA000 (* r #x100) x))))
            (unless (= got want) (incf bad)))))
      (ring-check "cap 7 rows exact" bad 0))

    ;; Work-unit cap test: *amr-max-submit-dispatches* = 0, *amr-max-submit-work* = 64
    (setq *amr-max-submit-dispatches* 0
          *amr-max-submit-work* 64)
    (let ((e0 *amr-early*))
      ;; A: 32x2 (2 waves) with 8192B bulk (scale 3) -> work = 6 (< 64)
      (let ((b0 (present-raster-block-data 8192)))
        (present-raster-put32 (+ b0 (* 5 4)) #xB100)
        (present-raster-put32 (+ b0 (* 6 4)) 10)
        (present-raster-dispatch fill-pipe b0 32 2))
      (ring-check "work after A early==0" (- *amr-early* e0) 0)
      ;; B: 64x16 (32 waves) with 12288B bulk (scale 4) -> work = 128 -> slot-work = 134 (>= 64), stays in same slot!
      (let ((b1 (present-raster-block-data 12288)))
        (ring-check "work B at-in-slot" (amr-at-in-slot-p b1 *amr-slot*) 1)
        (present-raster-put32 (+ b1 (* 5 4)) #xB200)
        (present-raster-put32 (+ b1 (* 6 4)) 12)
        (present-raster-dispatch fill-pipe b1 64 16))
      (ring-check "work after B still unsplit (early==0)" (- *amr-early* e0) 0)
      ;; C: present-raster-output BEFORE cap-triggered picture block -> must rotate cleanly & hash-later must match!
      (let* ((w 16) (h 8)
             (seed #x778899)
             (img (present-raster-output w h))
             (b2 (present-raster-block)))
        (ring-check "work C triggered cap flush (early==1)" (- *amr-early* e0) 1)
        (ring-check "work C at-in-slot" (amr-at-in-slot-p b2 *amr-slot*) 1)
        (present-raster-put32 (+ b2 (* 5 4)) seed)
        (present-raster-dispatch pic-pipe b2 w h)
        (ring-check "work C hash-later ok" (present-raster-hash-later img w h) 0)
        (present-frame-end *present* img)
        (present-raster-hashes-settle)
        (ring-check "work C deferred hash exact"
                    (if (= (present-raster-hash-take) (cpu-pic-hash seed w h)) 1 0) 1))
      ;; Verify row 12 written by B survived across the work-cap flush
      (present-raster-read 0 12 64 1)
      (let ((bad 0))
        (dotimes (x 64)
          (unless (= (present-raster-get (* x 4) 4) (wrap 32 (+ #xB200 x))) (incf bad)))
        (ring-check "work B row 12 exact" bad 0)))))
(present-close)

;;; ---- Test 5: Edge-case theta loops on grvrdna + rdnaexec (0-trip, divergent, nested, partial wave) ---

(format t "--- Test 5: Edge-case theta loops (0-trip, divergent, nested, partial wave) ---~%")
(defun build-theta-edge-shader ()
  (sx-begin)
  (let* ((x (sx-gid 0)) (y (sx-gid 1))
         (inv (sx (and (< x (param :w)) (< y (param :h)))))
         (en (sx (/= (param 5) 0)))
         ;; Outer trip count: 0 when param(5)==0 (0-trip test!), else (x & 3) (divergent 0..3 in same wave32!)
         (ny (sx (if (and inv en) (logand x 3) 0)))
         ;; Inner trip count: (x & 1) + 1 (divergent 1..2 in same wave32!)
         (nk (sx (+ (logand x 1) 1)))
         (vi (sx-private 0)) (vj (sx-private 0)) (vacc (sx-private 0)))
    (sx-store vacc 0 (sx-const #x1000))
    (sx-store vi 0 (sx-const 0))
    (sx-loop-enter)
    (let ((i (sx-load 0 vi)))
      (sx-loop-cond (sx (< i ny)))
      (sx-store vj 0 (sx-const 0))
      (sx-loop-enter)
      (let ((j (sx-load 0 vj)))
        (sx-loop-cond (sx (< j nk)))
        (sx-store vacc 0 (sx (+ (sx-load 0 vacc) (+ (* (+ i 1) 10) (+ j 1)))))
        (sx-loop-cont)
        (sx-store vj 0 (sx (+ j 1))))
      (sx-loop-exit)
      (sx-loop-cont)
      (sx-store vi 0 (sx (+ i 1))))
    (sx-loop-exit)
    (let ((m (sx-when-begin inv)))
      (sx-mem-write x y (sx (+ (sx-load 0 vacc) (* y 256))))
      (sx-when-end m)))
  (sx-end))

(setq *amr-ring-slots* 2
      *amr-max-submit-dispatches* 256
      *amr-max-submit-work* 524288)
(present-open 32 16 2)
(ring-check "theta open 64x64x32" (present-raster-memory 64 64 32) 0)
(build-theta-edge-shader)
(let ((th-pipe (present-raster-module-pipeline)))
  (ring-check "theta compile ok" (if (> th-pipe 0) 1 0) 1)
  ;; Case A: 0-trip loop (param 5 = 0), partial wave w=19 (< 32), h=2
  (let ((b (present-raster-block)))
    (present-raster-put32 (+ b (* 5 4)) 0)
    (present-raster-dispatch th-pipe b 19 2))
  (present-raster-read 0 0 32 2)
  (let ((bad 0))
    (dotimes (y 2)
      (dotimes (x 32)
        (let ((got (present-raster-get (* (+ (* y 32) x) 4) 4))
              (want (if (< x 19) (+ #x1000 (* y 256)) 0)))
          (unless (= got want) (incf bad)))))
    (ring-check "theta 0-trip + partial wave apart" bad 0))
  ;; Case B: divergent nested loops (param 5 = 1), partial wave w=19 (< 32), h=2
  (let ((b (present-raster-block)))
    (present-raster-put32 (+ b (* 5 4)) 1)
    (present-raster-dispatch th-pipe b 19 2))
  (present-raster-read 0 0 32 2)
  (let ((bad 0))
    (dotimes (y 2)
      (dotimes (x 32)
        (let ((got (present-raster-get (* (+ (* y 32) x) 4) 4))
              (want 0))
          (when (< x 19)
            (let ((acc #x1000) (ny (logand x 3)) (nk (+ (logand x 1) 1)))
              (dotimes (i ny)
                (dotimes (j nk)
                  (incf acc (+ (* (+ i 1) 10) (+ j 1)))))
              (setq want (+ acc (* y 256)))))
          (unless (= got want) (incf bad)))))
    (ring-check "theta divergent nested + partial wave apart" bad 0)))
(present-close)

;;; ---- Test 6: a B G R X window: the picture in its order, the frame hash fused into the show ------------
;;; The zero-copy plan of gs-picture (src/core/bufplan.lisp, the facts in amraster.lisp): the picture shader writes
;;; the byte order the window takes (XR24), the screen takes the out slice with no swap, each deferred frame hash is
;;; made by the show's own read, and the picture array (*AM-PIC*) is not written. The hashes are the CPU's, bit for
;;; bit, as with R G B X. The reference screen takes R G B X (HOST-SCR-BGRX 0), so the test gives the order a
;;; B G R X window gives at open (PRESENT-RASTER-MEMORY) before the shader is built.

(format t "--- Test 6: B G R X window, hash fused into the show ---~%")
(dotimes (i 512) (setf (aref *am-pic* i) #x5A5A5A5A))
(setq *amr-ring-slots* 2
      *amr-max-submit-dispatches* 256
      *amr-max-submit-work* 524288)
(present-open 32 16 2)
(ring-check "bgrx open" (present-raster-memory 64 64 32) 0)
(ring-check "bgrx out slice order of the reference screen" *amr-out-bgrx* 0)
(setq *amr-out-bgrx* 1 *sx-out-bgrx* 1)
(ring-check "bgrx class at open (no hashes asked)" (aref core::*bufplan-classes* 0) 0)
(build-pic-shader)
(let* ((pipe (present-raster-module-pipeline))
       (w 16) (h 8)
       (want (make-array 6 :element-type 'u64 :initial-element 0))
       (taken 0) (hash-bad 0) (last-seed 0))
  (dotimes (k 6)
    (let* ((seed (wrap 32 (+ #x0A0B0C (* k #x2468AC))))
           (img (render-pic-frame pipe seed w h)))
      (setf (aref want k) (cpu-pic-hash seed w h) last-seed seed)
      (ring-check "bgrx hash-later" (present-raster-hash-later img w h) 0)
      (present-frame-end *present* img)
      (loop while (> (present-raster-hashes) 0) do
        (unless (= (present-raster-hash-take) (aref want taken)) (incf hash-bad))
        (incf taken))))
  (present-raster-hashes-settle)
  (loop while (> (present-raster-hashes) 0) do
    (unless (= (present-raster-hash-take) (aref want taken)) (incf hash-bad))
    (incf taken))
  (ring-check "bgrx all 6 deferred taken" taken 6)
  (ring-check "bgrx all 6 hashes exact" hash-bad 0)
  (ring-check "bgrx class frame-hashes" (aref core::*bufplan-classes* 0) 2)
  (ring-check "bgrx hashes fused into the show" *amr-fused* 6)
  ;; the last picture's pixel (1, 0) in the out slice (B G R X), and as the screen takes it (R low)
  (let* ((v (wrap 32 (+ last-seed 17)))
         (r (ldb (byte 8 0) v)) (g (ldb (byte 8 8) v)) (b (ldb (byte 8 16) v))
         (px (host-amdgpu-map-read32 (aref (amdgpu-bo-map *am*) *amr-bo-out*) (+ *amr-last-out-off* 4))))
    (ring-check "bgrx slice pixel B G R X" (if (= px (logior b (ash g 8) (ash r 16) #xFF000000)) 1 0) 1)
    (ring-check "bgrx pixel as the presenters' (R low)"
                (if (= (amr-rgba px) (logior r (ash g 8) (ash b 16) #xFF000000)) 1 0) 1))
  ;; a synchronous hash in the same order, then the settled show of that picture
  (let* ((seed #x00C0FFEE)
         (img (render-pic-frame pipe seed w h)))
    (ring-check "bgrx sync hash exact" (if (= (present-raster-hash-rgb img w h) (cpu-pic-hash seed w h)) 1 0) 1)
    (present-frame-end *present* img))
  (ring-check "bgrx outputs shown" *amr-outputs* 7)
  (let ((kept 0))
    (dotimes (i 512) (when (= (aref *am-pic* i) #x5A5A5A5A) (incf kept)))
    (ring-check "bgrx picture array not written" kept 512)))
(present-close)

(ring-check "total failures" *ring-fail* 0)
(when (/= *ring-fail* 0) (error "am_raster_ring: ~D checks failed" *ring-fail*))
