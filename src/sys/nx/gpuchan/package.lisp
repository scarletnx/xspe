;;;; package.lisp - the SYS.NX.GPUCHAN package: the GM20B's channels, run from the board's clock (lle).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.nx.gpuchan
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx.soc)
  (:import-from :dev.gpu.nvgpu
    #:*sp-val* #:mx-syncpt-moved #:mx-channel-held-p #:*mx-njobs* #:*maxwell-ticks* #:maxwell-reset #:maxwell-run
    #:maxwell-submit-room-p #:maxwell-submit-begin #:maxwell-submit-entry #:maxwell-channel-close #:mx-channel-reset
    #:+no-syncpt+ #:+channels+ #:+job-entries+ #:mx-read32 #:mx-flush-all-targets
    #:gmmu-reset #:gmmu-set-big-page #:gmmu-map #:gmmu-unmap #:gmmu-translate #:gmmu-kind))
