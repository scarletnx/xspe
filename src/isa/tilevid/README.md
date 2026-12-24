# Arcade boards of tile maps and sprites

One description (`tilevid.lisp`, `deftileboard`) of the pictures of boards that have no video chip of their own to
describe: a few 64 x 64 maps of 8 x 8 cells, one list of 16 x 16 sprites in front of all maps but the last, 4 bits a
dot. `boards.lisp` says each board's numbers: CAVE's first 68000 board, Taito F2 and Toaplan 1.

It is a `DEFLAYERS` (`src/core/layers.lisp`): the processor's picture and a graphics chip's graph are made of it.
The tests are `<machine>_picture` and `<machine>_graph` (`tests/sys/<machine>/picture.lisp`), and
`tools/ci/picture-sweep.py <machine>` compares it with the text before a change.
