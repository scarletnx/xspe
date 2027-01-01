;;;; multislot.lisp - end-to-end runtime multi-slot compute driving test (src/present/multislot.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;; Exercises without requiring physical multi-GPU hardware:
;;   1. Build-time TOPO-CPUS-MASK / TOPO-PLACEMENT-SLOT-MASKS affinity mask extraction.
;;   2. PRESENT-MULTISLOT-REGISTER-PCI + PRESENT-MULTISLOT-OPEN (valid PCI BDFs open, out-of-range BDF refused).
;;   3. Runtime :dynamic GPU + CPU calibration via PRESENT-MULTISLOT-CALIBRATE-GPU / CALIBRATE-CPU (probe_ns vs last_ns).
;;   4. Bounds enforcement in HOST-VKP-SLOT-DISPATCH (spv/params/window).
;;   5. WITH-PRESENT-MULTISLOT-DISPATCH splitting 256 items across sw CPU + 2 secondary Vulkan compute slots,
;;      verifying byte-identical output against a pure CPU reference pass.
;;   6. Contention-aware collapse (unknown shared DRAM -> single fastest slot) still produces byte-identical output.
;;   7. Transparent CPU fallback on dispatch failure, wait failure (verifying zero gpu/cpu item double-count),
;;      and out-of-window (+ doff dwords) > +vkp-slot-data-max+.

(in-package :present)

(let ((spv (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0))
      (params (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
      (data (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0))
      (ref (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)))
  (setf (aref spv 0) #x07230203)

  ;; 1. Build-time TOPO-CPUS-MASK + TOPO-PLACEMENT-SLOT-MASKS
  (let ((core::*cpu-clusters* '((0 :kind :p :cpus (0 1 2 3) :cores 4 :smt 1 :clock-mhz 5000 :l3-kib 32768 :capacity 1024)
                                (1 :kind :e :cpus (4 5 6 7) :cores 4 :smt 1 :clock-mhz 3600 :l3-kib 16384 :capacity 600))))
    (let ((place (core::topo-place '((:guest :need 2 :want :fast) (:sw :need 1 :want :work)) :affinity t)))
      (multiple-value-bind (lo hi nc) (topo-placement-slot-masks place :sw)
        (format t "place sw mask=~X hi=~X cores=~D~%" lo hi nc))))

  ;; 2. Configure 4 slots: 0 = sw CPU (:dynamic), 1 = secondary GPU A (:dynamic, 0000:74:00.0),
  ;;    2 = secondary GPU B (:dynamic, 0000:01:00.0), 3 = GPU C (invalid dev=32 -> must refuse open!)
  (rt-gpu-slots-reset)
  (present-multislot-reset)
  (rt-gpu-slot-set 0 +rt-gslot-cpu+ +rt-gslot-flag-dynamic+ 0 0 0 1)
  (rt-gpu-slot-set 1 +rt-gslot-gpu+ +rt-gslot-flag-dynamic+ 0 0 0 1)
  (rt-gpu-slot-set 2 +rt-gslot-gpu+ +rt-gslot-flag-dynamic+ 0 0 0 2)
  (rt-gpu-slot-set 3 +rt-gslot-gpu+ +rt-gslot-flag-dynamic+ 0 0 0 4)
  (present-multislot-register-pci 1 0 #x74 0 0)
  (present-multislot-register-pci 2 0 #x01 0 0)
  (present-multislot-register-pci 3 0 #x02 32 0)
  (let ((opened (present-multislot-open)))
    (format t "opened=~D dev1=~A dev2=~A dev3=~D~%"
            opened
            (> (host-vkp-slot-device 1) 0)
            (> (host-vkp-slot-device 2) 0)
            (host-vkp-slot-device 3)))

  ;; Install synthetic GPU compute kernel hook: transforms each item x -> (x * 3 + 7) mod 2^32
  (let ((gpu-calls 0))
    (setq *ref-vkp-slot-hook*
          (lambda (slot s sn p pn buf doff dwords gx gy gz)
            (declare (ignore s sn p pn gx gy gz))
            (incf gpu-calls)
            (when (= (aref *ref-vkp-slot-wait-fail* slot) 0)
              (dotimes (k dwords)
                (let ((v (aref buf (+ doff k))))
                  (setf (aref buf (+ doff k)) (logand (+ (* v 3) 7) #xFFFFFFFF)))))))

    ;; 3. Runtime calibration for all 3 :dynamic slots (distinct probe_ns vs last_ns -> verifies batch - probe)
    (setf (aref *ref-vkp-slot-probe-ns* 1) 20
          (aref *ref-vkp-slot-last-ns* 1) 84
          (aref *ref-vkp-slot-probe-ns* 2) 10
          (aref *ref-vkp-slot-last-ns* 2) 42)
    (let ((c0 (present-multislot-calibrate-cpu 0 512 256))
          (c1 (present-multislot-calibrate-gpu 1 spv 1 params 2 data 64 1 1 1 64))
          (c2 (present-multislot-calibrate-gpu 2 spv 1 params 2 data 64 1 1 1 64)))
      (format t "calibrated: ~D ~D ~D s1=(~D,~D) s2=(~D,~D)~%"
              c0 c1 c2
              (rt-gpu-slot-launch-fs 1) (rt-gpu-slot-per-fs 1)
              (rt-gpu-slot-launch-fs 2) (rt-gpu-slot-per-fs 2)))

    ;; 4. Bounds enforcement in host-vkp-slot-dispatch (oversized spv/params/data window must return -1)
    (format t "bounds: spv=~D params=~D window=~D~%"
            (host-vkp-slot-dispatch 1 spv 4097 params 2 data 0 64 1 1 1)
            (host-vkp-slot-dispatch 1 spv 1 params 65 data 0 64 1 1 1)
            (host-vkp-slot-dispatch 1 spv 1 params 2 data 65500 64 1 1 1))

    ;; Tune calibrated per-item times cleanly so all 3 slots share a 256-item dispatch
    (rt-gpu-slot-calibrate 0 0 2000)
    (rt-gpu-slot-calibrate 1 20000 1000)
    (rt-gpu-slot-calibrate 2 10000 500)

    ;; Initialize 256 input items and pure-CPU reference
    (dotimes (i 256)
      (setf (aref data i) (+ i 10)
            (aref ref i) (logand (+ (* (+ i 10) 3) 7) #xFFFFFFFF)))

    ;; 5. Multi-slot dispatch across CPU + 2 secondary Vulkan compute slots
    (setq gpu-calls 0)
    (let ((end (with-present-multislot-dispatch (256 4 1 spv 1 params 2 data 64 off cnt)
                 (dotimes (k cnt)
                   (let ((v (aref data (+ off k))))
                     (setf (aref data (+ off k)) (logand (+ (* v 3) 7) #xFFFFFFFF)))))))
      (let ((mismatch 0))
        (dotimes (i 256)
          (when (/= (aref data i) (aref ref i)) (incf mismatch)))
        (format t "split3: end=~D s0=~D s1=~D s2=~D gpu-calls=~D mismatch=~D~%"
                end
                (present-multislot-slice-count 0)
                (present-multislot-slice-count 1)
                (present-multislot-slice-count 2)
                gpu-calls mismatch)))

    ;; 6. Contention collapse: unknown DRAM capacity shared by slots 0 & 1 -> drops slower CPU slot 0
    (rt-gpu-res-set 0 0 1000 0)
    (dotimes (i 256) (setf (aref data i) (+ i 10)))
    (setq gpu-calls 0)
    (with-present-multislot-dispatch (256 4 1 spv 1 params 2 data 64 off cnt)
      (dotimes (k cnt)
        (let ((v (aref data (+ off k))))
          (setf (aref data (+ off k)) (logand (+ (* v 3) 7) #xFFFFFFFF)))))
    (let ((mismatch 0))
      (dotimes (i 256)
        (when (/= (aref data i) (aref ref i)) (incf mismatch)))
      (format t "contend-collapse: s0=~D s1=~D s2=~D mismatch=~D~%"
              (present-multislot-slice-count 0)
              (present-multislot-slice-count 1)
              (present-multislot-slice-count 2)
              mismatch))

    ;; 7. Wait-failure fallback on slot 2: gpu-items MUST NOT double-count failed slice (gpu+cpu == 3*256 = 768)
    (setf (aref *ref-vkp-slot-wait-fail* 2) 1)
    (dotimes (i 256) (setf (aref data i) (+ i 10)))
    (with-present-multislot-dispatch (256 4 1 spv 1 params 2 data 64 off cnt)
      (dotimes (k cnt)
        (let ((v (aref data (+ off k))))
          (setf (aref data (+ off k)) (logand (+ (* v 3) 7) #xFFFFFFFF)))))
    (setf (aref *ref-vkp-slot-wait-fail* 2) 0)
    (let ((mismatch 0))
      (dotimes (i 256)
        (when (/= (aref data i) (aref ref i)) (incf mismatch)))
      (multiple-value-bind (disp gitems citems fb) (present-multislot-stats)
        (format t "wait-fallback: mismatch=~D dispatches=~D fallbacks=~D gpu-items=~D cpu-items=~D total=~D~%"
                mismatch disp fb gitems citems (+ gitems citems))))

    ;; 8. Out-of-window (+ doff dwords) > +vkp-slot-data-max+ (256 * 512 = 131072 > 65536) triggers CPU fallback
    (let ((cpu-ran 0))
      (setq gpu-calls 0)
      (with-present-multislot-dispatch (256 4 512 spv 1 params 2 data 64 off cnt)
        (setq cpu-ran (+ cpu-ran cnt)))
      (multiple-value-bind (disp gitems citems fb) (present-multislot-stats)
        (format t "oversize-window: cpu-ran=~D gpu-calls=~D dispatches=~D fallbacks=~D total=~D~%"
                cpu-ran gpu-calls disp fb (+ gitems citems))))

    (setq *ref-vkp-slot-hook* nil))
  (present-multislot-close)
  (format t "closed: dev1=~D dev2=~D~%" (host-vkp-slot-device 1) (host-vkp-slot-device 2)))
