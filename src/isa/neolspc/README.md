# The picture of LSPC2

380 strips of 16 x 16 tiles, each up to 32 tiles high, that hang on one another, and in front a fixed layer of 40 x 32
cells of 8 x 8 dots. Shrinking is not drawn: the machine did not draw it either.

`lspc2.lisp` is a `DEFLAYERS` (`src/core/layers.lisp`): the processor's picture and a graphics chip's graph are made of it.
The tests are `neogeo_picture` and `neogeo_graph` (`tests/sys/neogeo/picture.lisp`), and `tools/ci/picture-sweep.py neogeo`
compares it with the text before a change.
