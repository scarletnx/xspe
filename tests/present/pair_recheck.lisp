;;;; pair_recheck.lisp - pair-texture-recheck and present-replay-texture-again invalidate pc-tex-looked
;;;; without clearing pc-tex-checked, so same-frame textures are re-checked/re-uploaded without being evicted.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun pair-recheck-main ()
  (let ((c (make-pair-cache))
        (p (make-present))
        (uploads-new 0)
        (uploads-hit 0))
    (pair-cache-open c)
    ;; Fill all texture slots in frame 1 while pc-tex-look is still 0.
    (dotimes (i (pair-textures))
      (let ((addr (+ #x10000 (* i #x100)))
            (key (+ 1 i))
            (h (+ 1000 i)))
        (pair-texture-ensure
          (c p addr key 1 img slot
           :w 16 :h 16 :hash-form h
           :on-upload-new (setq uploads-new (+ uploads-new 1))
           :on-upload-hit (setq uploads-hit (+ uploads-hit 1))))))
    (check "cache full in frame 1"
           (list (pc-tex-count c) (pc-tex-look c) uploads-new uploads-hit)
           (list (pair-textures) 0 (pair-textures) 0))
    (check "full frame-1 cache refuses same-frame eviction"
           (pair-texture-new c p 1)
           #xFFFFFFFF)

    ;; 1. pair-texture-recheck at pc-tex-look = 0 keeps frame-1 eviction protection and forces same-frame re-upload.
    (let ((img0 (aref (pc-tex-image c) 0)))
      (pair-texture-recheck c #x10000 #x10100)
      (check "pair-texture-recheck preserves pc-tex-checked at look=0"
             (list (aref (pc-tex-checked c) 0) (/= (aref (pc-tex-looked c) 0) (pc-tex-look c)))
             (list 1 t))
      (check "pair-texture-new still refuses eviction after pair-texture-recheck"
             (list (pair-texture-new c p 1) (aref (pc-tex-image c) 0) (pair-texture-find c #x10000 1))
             (list #xFFFFFFFF img0 0))
      (check "untouched slot outside range stays clean"
             (pair-texture-check c 1 1)
             0)
      (let ((got (pair-texture-ensure
                   (c p #x10000 1 1 img slot
                    :w 16 :h 16 :hash-form 9999
                    :on-upload-new (setq uploads-new (+ uploads-new 1))
                    :on-upload-hit (setq uploads-hit (+ uploads-hit 1))))))
        (check "rechecked slot hits same image and re-uploads in frame 1"
               (list got uploads-hit (aref (pc-tex-hash c) 0) (aref (pc-tex-checked c) 0))
               (list img0 1 9999 1)))
      (let ((got2 (pair-texture-ensure
                    (c p #x10000 1 1 img slot
                     :w 16 :h 16 :hash-form 8888
                     :on-upload-new (setq uploads-new (+ uploads-new 1))
                     :on-upload-hit (setq uploads-hit (+ uploads-hit 1))))))
        (check "second use in same frame skips redundant re-check"
               (list got2 uploads-hit (aref (pc-tex-hash c) 0))
               (list img0 1 9999))))

    ;; 2. pair-texture-recheck followed by pair-textures-stale stays stale and keeps eviction protection.
    (pair-textures-stale c)
    (check "slot 0 checked under look=1"
           (list (pc-tex-look c) (pair-texture-check c 0 1) (pair-texture-check c 0 1))
           (list 1 1 0))
    (pair-texture-recheck c #x10000 #x10100)
    (pair-textures-stale c)
    (check "recheck + stale stays stale and protected in frame 1"
           (list (pc-tex-look c) (pair-texture-new c p 1) (pair-texture-check c 0 1))
           (list 2 #xFFFFFFFF 1))

    ;; 3. present-replay-texture-again keeps frame-1 eviction protection and forces same-frame re-upload.
    (pair-texture-check c 2 1)
    (let ((img2 (aref (pc-tex-image c) 2))
          (full-before (pc-tex-full c)))
      (present-replay-texture-again c 2)
      (check "present-replay-texture-again clears hash, bumps full, preserves checked"
             (list (aref (pc-tex-hash c) 2) (aref (pc-tex-checked c) 2)
                   (/= (aref (pc-tex-looked c) 2) (pc-tex-look c))
                   (- (pc-tex-full c) full-before))
             (list 0 1 t 1))
      (check "pair-texture-new still refuses eviction after present-replay-texture-again"
             (list (pair-texture-new c p 1) (aref (pc-tex-image c) 2) (pair-texture-find c #x10200 3))
             (list #xFFFFFFFF img2 2))
      (let ((got (pair-texture-ensure
                   (c p #x10200 3 1 img slot
                    :w 16 :h 16 :hash-form 7777
                    :on-upload-new (setq uploads-new (+ uploads-new 1))
                    :on-upload-hit (setq uploads-hit (+ uploads-hit 1))))))
        (check "again slot hits same image and re-uploads in frame 1"
               (list got uploads-hit (aref (pc-tex-hash c) 2) (aref (pc-tex-checked c) 2))
               (list img2 2 7777 1))))

    ;; 4. present-replay-texture-again at initial pc-tex-look = 0 also forces recheck without eviction.
    (let ((c0 (make-pair-cache)))
      (pair-cache-open c0)
      (pair-texture-ensure
        (c0 p #x20000 1 1 img slot :w 8 :h 8 :hash-form 42))
      (present-replay-texture-again c0 0)
      (check "present-replay-texture-again at look=0 forces check and keeps checked=1"
             (list (pc-tex-look c0) (aref (pc-tex-checked c0) 0) (pair-texture-check c0 0 1))
             (list 0 1 1)))

    ;; 5. In frame 2, pair-texture-new evicts a frame-1 slot and clears its image/entry.
    (let ((evicted (pair-texture-new c p 2)))
      (check "frame 2 can evict a frame-1 slot and clear its image"
             (list (< evicted (pair-textures)) (aref (pc-tex-image c) evicted))
             (list t 0))))
  nil)

(pair-recheck-main)
