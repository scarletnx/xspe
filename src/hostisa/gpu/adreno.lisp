;;;; adreno.lisp - the Adreno raw host's present (XSPE_GPU=adreno, KGSL) as the frame's command ISA: src/isa/adreno's calls.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; docs/hostisa.md. The KGSL calls are src/isa/adreno/wait.lisp's DEFAPICALLs, priced by the build's model's
;;;; measures on its phone (:kgsl-calls). The present is the window's (android_sc: the GPU writes the window's own
;;;; scanout buffers in the layout the model bakes, src/isa/adreno/present.lisp): the frame's end submits the 2D
;;;; engine's copy, waiting on the GPU for the display's release fence of that buffer, takes the submission's sync
;;;; file, and hands it to the window's show as the acquire fence. The CPU waits for neither.

(in-package :isel)

(defhostisa adreno-kgsl
  :api :adreno
  :row ("XSPE_GPU" "adreno")
  :clock :monotonic
  :resources ((ring :queue) (pic :slots 3))
  :sources ((gpu :kind :fence)))
