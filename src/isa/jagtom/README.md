<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# jagtom

The video half of the Jaguar's Tom as instructions.

- `object.lisp`: the object list's phrases of 64 bits (bitmap, scaled bitmap, GPU, branch, stop), a bitmap's second
  phrase, what is written back after its line, and a pixel of the bitmap (fetch by depth, the transparent test, the colour
  table, the line buffer). The machine (`src/sys/jaguar/tom.lisp`) walks the list and counts the pixels.
- `screen.lisp`: a pixel of the line buffer as the screen shows it under VMODE (CRY16, RGB16, VARMOD, 24 bits).
- `blit.lisp`: the blitter's set-up from its registers, a pixel (place, pattern or source, store) and a row's end.
