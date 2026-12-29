;;;; show.lisp - the Switch's panel made by the graphics chip, by the display controller's own rules.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded by the binary only, after the presenter's pictures (XSPE_MACHINE_MAIN). The instructions are
;;;; src/isa/tegradc's, the rows src/dev/soc/tegra/dcrows.lisp's.

(in-package :sys.nx.bpmp)

(present:define-pixel-picture bpmp-panel :nodes core::tegradc-dcp-nodes :rows dev.soc.tegra:tdc-rows)

(defun bpmp-show-card (d)
  "the DC's picture by the graphics chip, as the frame -> 1, or 0: this host or these windows are the processor's"
  (declare (type tegra-dc d))
  (if (and (= (present:pr-open present:*present*) 1) (present:pixel-raster-open))
      (progn
        (tdc-prepare d)
        (if (= (tdc-rows-latch d *mc*) 1)
            ;; the GPU's draws (gpudraw.lisp) leave their pass open, and no dispatch may be recorded inside one
            (progn (present:present-end-pass present:*present*) (bpmp-panel))
            0))
      0))
