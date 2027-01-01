;; the presenter's pipeline cache: grows dynamically up to the host-RAM ceiling;
;; under an explicit budget, oldest-frame pipelines are evicted into the growable
;; retirement queue (destroyed when the next frame begins) without dropping draws.

(in-package :present)

(setq *print-pretty* nil)
(defvar *p* (make-present))
(present-pipe-set-budget *p* (* (present-pipelines) (present-pipe-entry-bytes *p*)))
(dotimes (i (present-pipelines)) (present-pipeline-store *p* (+ 1 i) (+ #x1000 i)))
(format t "full: ~D cached, ~D retired, room ~A~%" (pr-pipe-count *p*) (pr-pipe-retired-count *p*)
        (present-pipeline-room-p *p*))
(present-pipe-frame-roll *p*)
(present-pipeline-store *p* 5000 #x9000)
(present-pipeline-store *p* 5001 #x9001)
(format t "two more: ~D cached, ~D retired (~X ~X), slots 0 and 1 hold ~D ~D~%" (pr-pipe-count *p*)
        (pr-pipe-retired-count *p*) (present-pipe-retired-at *p* 0) (present-pipe-retired-at *p* 1)
        (present-pipe-key-at *p* 0) (present-pipe-key-at *p* 1))
(present-destroy-retired *p*)
(format t "the next frame: ~D retired~%" (pr-pipe-retired-count *p*))
(present-pipe-frame-roll *p*)
(dotimes (i (present-pipelines)) (present-pipeline-store *p* (+ 6000 i) (+ #xA000 i)))
(format t "a frame that put out every slot: ~D retired, room ~A~%" (pr-pipe-retired-count *p*)
        (present-pipeline-room-p *p*))
