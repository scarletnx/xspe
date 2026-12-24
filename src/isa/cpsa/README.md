# The picture of CPS-A and CPS-B

Three scrolling maps of 64 x 64 cells of 8, 16 and 32 dots, and a table of 256 blocks of up to 16 x 16 tiles of 16 dots,
which ends at a mark. The maps, the table and the colours lie in the graphics RAM, at places that registers say.

`cps1.lisp` is a `DEFLAYERS` (`src/core/layers.lisp`): the processor's picture and a graphics chip's graph are made of it.
The tests are `cps1_picture` and `cps1_graph` (`tests/sys/cps1/picture.lisp`), and `tools/ci/picture-sweep.py cps1`
compares it with the text before a change.
