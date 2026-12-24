# Sega System 16B

`s16.lisp` is a `DEFLAYERS` (`src/core/layers.lisp`) of the board's picture: two planes of 8 x 8 cells out of pages of
tile RAM, and 128 sprites of free height and pitch in front of both, the last in front. The processor's picture and a
graphics chip's graph are made of it. The tests are `segas16_picture` and `segas16_graph`
(`tests/sys/segas16/picture.lisp`), and `tools/ci/picture-sweep.py segas16` compares it with the text before a change.
