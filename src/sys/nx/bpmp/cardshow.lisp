;;;; cardshow.lisp - the display shows what the GPU drew without the way through memory (show.lisp says how), on Vulkan.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded by the binary only, after show.lisp (XSPE_MACHINE_MAIN).

(in-package :sys.nx.bpmp)

(defmacro bpmp-with-target ((slot img w h hbpp wb bh row mode flags bytes) else &body body)
  "BODY with what the shader needs of the target SLOT, as MX-VK-WRITEBACK-SLOT has it, or ELSE: the shader does not hold it"
  `(let* ((rc present:*rtcache*) (gfmt (aref (present:rtc-guest-fmt rc) ,slot)) (tile (aref (present:rtc-tile-mode rc) ,slot))
          (,img (aref (present:rtc-image rc) ,slot)) (,w (aref (present:rtc-width rc) ,slot)) (,h (aref (present:rtc-height rc) ,slot))
          (linear (if (/= (aref (present:rtc-layout rc) ,slot) (gfx-code texture-layout block-linear)) 1 0))
          (bpp (isel:mxgfx-texfmt-bytes gfmt)) (,hbpp (present:present-tex-host-bytes gfmt))
          (,mode (present:rtwbgrv-mode-of-xfm (present:present-tex-host-transform gfmt) bpp ,hbpp))
          (,wb (isel:mxgfx-surface-row-bytes ,w (aref (present:rtc-pitch rc) ,slot) linear bpp))
          (,bh (if (= linear 1) 255 (logand tile 15))) (,row (* ,w bpp)) (,flags 0)
          (,bytes (if (= linear 1) (* (the u64 ,wb) ,h) (the u64 (dev.gpu.nvgpu:mx-bl-size ,wb ,h 1 (logand tile 15) 0)))))
     (declare (type u32 gfmt tile ,img ,w ,h linear bpp ,hbpp ,mode ,wb ,bh ,row ,flags) (type u64 ,bytes) (ignorable ,row ,flags))
     (if (or (/= (aref (present:rtc-depth-p rc) ,slot) 0) (= ,img 0) (= ,w 0) (= ,h 0) (= bpp 0) (= ,mode #xFFFFFFFF) (/= (ash tile -4) 0)
             (not (dev.gpu.nvgpu::mx-rtwb-whole-gobs-p ,w ,h bpp ,wb (logand tile 15) linear)) (= ,bytes 0) (> ,bytes #x400000))
         ,else
         (progn ,@body))))

(defmacro define-bpmp-card-show ()
  "the two that show.lisp has empty, where the presenter's shader can write into the picture's place (src/present/detile.lisp)"
  (when (fboundp 'present:present-gpu-rtwb-at)
    '(progn
       (defun bpmp-card-target (c)
         "the target whose pages the picture's copies from C on are: planned -> how many copies, or 0"
         (declare (type u32 c))
         (let ((pa (aref (bpmp-card-pool) c)) (left (- (bpmp-card-used) c)) (found #xFFFFFFFF) (pages 0))
           (declare (type u64 pa) (type u32 left found pages))
           (present:do-rtcache-overlapping (slot 0 0 :dirty-only t)
             (when (= (dev.gpu.nvgpu:gmmu-translate (aref (present:rtc-address present:*rtcache*) slot)) pa) (setq found slot)))
           (when (or (= found #xFFFFFFFF) (= *bpmp-card-n* 4)) (return-from bpmp-card-target 0))
           (bpmp-with-target (found img w h hbpp wb bh row mode flags bytes) 0
             (let ((gva (aref (present:rtc-address present:*rtcache*) found)))
               (declare (type u64 gva))
               (setq pages (wrap 32 (ash (+ bytes 4095) -12)))
               ;; a window that sees less than the target takes the pages it sees
               (when (> pages left) (setq pages left))
               (loop for k of-type u32 from 1 below pages do
                 (when (/= (dev.gpu.nvgpu:gmmu-translate (+ gva (* 4096 (the u64 k)))) (aref (bpmp-card-pool) (+ c k)))
                   (setq pages k)
                   (return)))
               ;; the target's last page has more than the target, and one drawn after it may lie on its pages
               (when (or (< (* 4096 (the u64 pages)) bytes)
                         (and (/= (logand bytes 4095) 0) (< (+ c pages) (bpmp-card-used))
                              (= (aref (bpmp-card-pool) (+ c pages)) (+ (aref (bpmp-card-pool) (+ c pages -1)) 4096))))
                 (setq pages 0))
               (present:do-rtcache-overlapping (slot gva bytes :dirty-only t) (when (/= slot found) (setq pages 0)))
               (when (> pages 0)
                 (setf (aref *bpmp-card-first* *bpmp-card-n*) c (aref *bpmp-card-pages* *bpmp-card-n*) pages (aref *bpmp-card-slot* *bpmp-card-n*) found)
                 (setq *bpmp-card-n* (+ *bpmp-card-n* 1)))
               pages))))

       (defun dev.soc.tegra::tdc-card-copies (c at)
         (declare (type u32 c at))
         (dotimes (i *bpmp-card-n* 0)
           (when (= (aref *bpmp-card-first* i) c)
             (let ((slot (aref *bpmp-card-slot* i)) (pages (aref *bpmp-card-pages* i)) (made 0))
               (declare (type u32 slot pages made))
               (bpmp-with-target (slot img w h hbpp wb bh row mode flags bytes) nil
                 (setq made (present:present-gpu-rtwb-at present:*present* img w h hbpp wb bh row mode flags (- at (* 256 (- 4 i)))
                                                         (+ at (* 4096 c)) (wrap 32 (ash (min bytes (* 4096 (the u64 pages))) -2)))))
               (if (= made 1) (setq *bpmp-card-made* (wrap 32 (+ *bpmp-card-made* 1))) (setq *bpmp-card-missed* 1))
               (return-from dev.soc.tegra::tdc-card-copies pages))))))))
(define-bpmp-card-show)
