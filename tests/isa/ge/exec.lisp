;;;; exec.lisp - static-subset tests for src/isa/ge (both evaluated and lowered to C99).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Exercises ge-decode, ge-execute, ge-word, ge-field, ge-get, address resolution
;;;; (BASE, OFFSET_ADDR, ORIGIN, VADDR, IADDR), control flow (JUMP, BJUMP, CALL, RET,
;;;; SIGNAL, FINISH, END), matrix upload banks (BONE/WORLD/VIEW/TGEN clamp, PROJ wrap),
;;;; combined 32-bit buffer/texture/CLUT/transfer addresses, float24 conversion, and
;;;; unassigned opcodes.

(in-package :isa.ge)

(declaim (type ge *g*) (type u32 *bad*))
(defvar *g* (make-ge))
(defparameter *bad* 0)

(defun want (what got value)
  (declare (type string what) (type u64 got value))
  (host-write-string (if (= got value) "ok " "FAIL "))
  (host-write-string what)
  (host-write-string " ")
  (host-write-hex got 1)
  (unless (= got value)
    (setq *bad* (wrap 32 (+ *bad* 1)))
    (host-write-string ", want ")
    (host-write-hex value 1))
  (host-newline)
  nil)

(defun test-addresses-and-control ()
  (ge-reset *g*)
  ;; BASE + OFFSET_ADDR + VADDR/IADDR resolution
  (ge-execute *g* (ge-word base :base #x08))
  (ge-execute *g* (ge-word offset-addr :offset #x000100)) ; << 8 = #x10000
  (ge-execute *g* (ge-word vaddr :addr #x002345))
  (ge-execute *g* (ge-word iaddr :addr #x006789))
  (want "VADDR resolved" (ge-vaddr *g*) #x08012345)
  (want "IADDR resolved" (ge-iaddr *g*) #x08016789)

  ;; ORIGIN latches current PC into OFFSET_ADDR, JUMP aligns to 4 bytes and sets jump-pending
  (ge-execute *g* (ge-word base :base #x00))
  (setf (ge-pc *g*) #x08800100)
  (ge-execute *g* (ge-word origin))
  (want "ORIGIN sets offset-addr" (ge-offset-addr *g*) #x08800100)
  (want "ORIGIN jump-pending clear" (ge-jump-pending *g*) 0)
  (ge-execute *g* (ge-word jump :addr #x00001D))
  (want "JUMP resolves and aligns" (ge-pc *g*) #x0880011C)
  (want "JUMP jump-pending set" (ge-jump-pending *g*) 1)

  ;; BOUNDING_BOX + BJUMP: count=0 tests outside (taken), non-zero tests visible (not taken)
  (ge-execute *g* (ge-word bounding-box :count 8))
  (want "BBOX count=8 visible" (ge-bbox-result *g*) 1)
  (ge-execute *g* (ge-word bjump :addr #x000040))
  (want "BJUMP not taken when visible" (ge-pc *g*) #x0880011C)
  (want "BJUMP not taken jump-pending clear" (ge-jump-pending *g*) 0)
  (ge-execute *g* (ge-word bounding-box :count 0))
  (want "BBOX count=0 outside" (ge-bbox-result *g*) 0)
  (ge-execute *g* (ge-word bjump :addr #x000043))
  (want "BJUMP taken when culled" (ge-pc *g*) #x08800140)
  (want "BJUMP taken jump-pending set" (ge-jump-pending *g*) 1)

  ;; CALL and RET preserve (PC + 4) and OFFSET_ADDR (hardware stack depth = 2)
  (ge-execute *g* (ge-word base :base #x08))
  (ge-execute *g* (ge-word offset-addr :offset 0))
  (setf (ge-pc *g*) #x08801000)
  (ge-execute *g* (ge-word call :addr #x002000))
  (want "CALL level 1 pc" (ge-pc *g*) #x08002000)
  (want "CALL level 1 sp" (ge-call-sp *g*) 1)
  (want "CALL level 1 jump-pending" (ge-jump-pending *g*) 1)
  ;; ORIGIN + BASE 0 + relative CALL at level 2
  (ge-execute *g* (ge-word base :base #x00))
  (ge-execute *g* (ge-word origin))
  (setf (ge-pc *g*) #x08002004)
  (ge-execute *g* (ge-word call :addr #x000020))
  (want "CALL level 2 pc" (ge-pc *g*) #x08002020)
  (want "CALL level 2 sp" (ge-call-sp *g*) 2)
  (want "CALL level 2 jump-pending" (ge-jump-pending *g*) 1)
  ;; Level 3 CALL overflows hardware 2-entry stack: does NOT jump, increments counter
  (ge-execute *g* (ge-word call :addr #x000080))
  (want "CALL overflow pc unchanged" (ge-pc *g*) #x08002020)
  (want "CALL overflow sp stays 2" (ge-call-sp *g*) 2)
  (want "CALL overflow jump-pending clear" (ge-jump-pending *g*) 0)
  (want "CALL overflow counted" (ge-call-overflows *g*) 1)
  ;; Unwind both levels and test empty-stack RET underflow
  (ge-execute *g* (ge-word ret))
  (want "RET level 2 pc" (ge-pc *g*) #x08002008)
  (want "RET level 2 offset" (ge-offset-addr *g*) #x08002000)
  (want "RET level 2 jump-pending" (ge-jump-pending *g*) 1)
  (ge-execute *g* (ge-word ret))
  (want "RET level 1 pc" (ge-pc *g*) #x08801004)
  (want "RET level 1 offset" (ge-offset-addr *g*) 0)
  (want "RET level 1 sp" (ge-call-sp *g*) 0)
  (ge-execute *g* (ge-word ret))
  (want "RET underflow pc unchanged" (ge-pc *g*) #x08801004)
  (want "RET underflow jump-pending clear" (ge-jump-pending *g*) 0)
  (want "RET underflow counted" (ge-ret-underflows *g*) 1)

  ;; SIGNAL, FINISH, END, PRIM, BEZIER, SPLINE, TRANSFER_START
  (ge-execute *g* (ge-word signal :behavior 3 :arg #x0064))
  (want "SIGNAL behavior" (ge-signal-behavior *g*) 3)
  (want "SIGNAL arg" (ge-signal-arg *g*) #x64)
  (want "SIGNAL pending" (ge-signal-pending *g*) 1)
  (ge-execute *g* (ge-word finish :arg #xBEEF))
  (want "FINISH arg" (ge-finish-arg *g*) #xBEEF)
  (want "FINISH pending" (ge-finish-pending *g*) 1)
  (ge-execute *g* (ge-word end :arg #x5678))
  (want "END halts" (ge-halted *g*) 1)
  (ge-execute *g* (ge-word prim :prim 3 :count 12))
  (ge-execute *g* (ge-word bezier :ucount 4 :vcount 4))
  (ge-execute *g* (ge-word spline :ucount 4 :vcount 4 :uedge 1 :vedge 2))
  (want "draws counted" (ge-draws *g*) 3)
  (ge-execute *g* (ge-word transfer-start :bpp32 1))
  (want "transfers counted" (ge-transfers *g*) 1)
  nil)

(defun test-matrices ()
  (ge-reset *g*)
  ;; BONE: write 100 values (0..99); hardware stops at 96 ([PSPAUTOTESTS] get.expected)
  (ge-execute *g* (ge-word bone-matrix-number :index 0))
  (dotimes (i 100)
    (ge-execute *g* (ge-word bone-matrix-data :data i)))
  (want "BONE[0] not overwritten" (aref (ge-bone-mtx *g*) 0) 0)
  (want "BONE[95]" (aref (ge-bone-mtx *g*) 95) 95)
  (want "BONE idx clamped" (ge-bone-idx *g*) 96)

  ;; WORLD, VIEW, TGEN: write 16 values; hardware stops at 12
  (ge-execute *g* (ge-word world-matrix-number :index 0))
  (ge-execute *g* (ge-word view-matrix-number :index 0))
  (ge-execute *g* (ge-word tgen-matrix-number :index 0))
  (dotimes (i 16)
    (ge-execute *g* (ge-word world-matrix-data :data i))
    (ge-execute *g* (ge-word view-matrix-data :data (+ #x100 i)))
    (ge-execute *g* (ge-word tgen-matrix-data :data (+ #x200 i))))
  (want "WORLD[0] not overwritten" (aref (ge-world-mtx *g*) 0) 0)
  (want "WORLD[11]" (aref (ge-world-mtx *g*) 11) 11)
  (want "VIEW[0] not overwritten" (aref (ge-view-mtx *g*) 0) #x100)
  (want "VIEW[11]" (aref (ge-view-mtx *g*) 11) #x10B)
  (want "TGEN[0] not overwritten" (aref (ge-tgen-mtx *g*) 0) #x200)
  (want "TGEN[11]" (aref (ge-tgen-mtx *g*) 11) #x20B)

  ;; PROJ: write 20 values (0..19); hardware wraps mod 16 -> [0..3] become 16..19
  (ge-execute *g* (ge-word proj-matrix-number :index 0))
  (dotimes (i 20)
    (ge-execute *g* (ge-word proj-matrix-data :data i)))
  (want "PROJ[0] wrapped to 16" (aref (ge-proj-mtx *g*) 0) 16)
  (want "PROJ[3] wrapped to 19" (aref (ge-proj-mtx *g*) 3) 19)
  (want "PROJ[4] kept 4" (aref (ge-proj-mtx *g*) 4) 4)
  (want "PROJ[15] kept 15" (aref (ge-proj-mtx *g*) 15) 15)
  nil)

(defun test-fields-buffers-and-float24 ()
  (ge-reset *g*)
  ;; Combined 32-bit addresses
  (ge-execute *g* (ge-word frame-buf-ptr :addr #x044000))
  (ge-execute *g* (ge-word frame-buf-width :stride 512 :addr-hi #x04))
  (want "FB addr" (ge-fb-addr *g*) #x04044000)
  (want "FB stride via ge-get" (ge-get *g* frame-buf-width stride) 512)

  (ge-execute *g* (ge-word z-buf-ptr :addr #x110000))
  (ge-execute *g* (ge-word z-buf-width :stride 512 :addr-hi #x04))
  (want "ZB addr" (ge-zb-addr *g*) #x04110000)

  (ge-execute *g* (ge-word tex-addr3 :addr #x220000))
  (ge-execute *g* (ge-word tex-buf-width3 :stride 256 :addr-hi #x08))
  (want "TEX3 addr" (ge-tex-addr *g* 3) #x08220000)

  (ge-execute *g* (ge-word clut-buf-ptr :addr #x330000))
  (ge-execute *g* (ge-word clut-buf-width :addr-hi #x09))
  (want "CLUT addr" (ge-clut-addr *g*) #x09330000)

  (ge-execute *g* (ge-word transfer-src :addr #x440000))
  (ge-execute *g* (ge-word transfer-src-w :stride 512 :addr-hi #x08))
  (ge-execute *g* (ge-word transfer-dst :addr #x000000))
  (ge-execute *g* (ge-word transfer-dst-w :stride 512 :addr-hi #x04))
  (want "XFER src" (ge-xfer-src-addr *g*) #x08440000)
  (want "XFER dst" (ge-xfer-dst-addr *g*) #x04000000)

  ;; Derived field accessors on packed state commands
  (ge-execute *g* (ge-word alpha-test :func 6 :ref #x7F :mask #xF0))
  (want "ALPHA_TEST func" (ge-get *g* alpha-test func) 6)
  (want "ALPHA_TEST ref" (ge-get *g* alpha-test ref) #x7F)
  (want "ALPHA_TEST mask" (ge-get *g* alpha-test mask) #xF0)

  (ge-execute *g* (ge-word blend-mode :src 10 :dst 3 :op 1))
  (want "BLEND_MODE src" (ge-get *g* blend-mode src) 10)
  (want "BLEND_MODE dst" (ge-get *g* blend-mode dst) 3)
  (want "BLEND_MODE op" (ge-get *g* blend-mode op) 1)

  (ge-execute *g* (ge-word scissor1 :x 16 :y 32))
  (ge-execute *g* (ge-word scissor2 :x 479 :y 271))
  (want "SCISSOR1 x" (ge-get *g* scissor1 x) 16)
  (want "SCISSOR1 y" (ge-get *g* scissor1 y) 32)
  (want "SCISSOR2 x" (ge-get *g* scissor2 x) 479)
  (want "SCISSOR2 y" (ge-get *g* scissor2 y) 271)

  ;; Float24 conversion
  (want "float24 1.0f -> u32" (ge-float24->u32 #x3F8000) #x3F800000)
  (want "u32 -0.5f -> float24" (ge-u32->float24 #xBF0000FF) #xBF0000)
  (want "float24 2048.0f -> u32" (ge-float24->u32 (ge-u32->float24 #x45000000)) #x45000000)

  ;; Unassigned opcodes: ge-decode returns -1, ge-unknown retains raw word and counts
  (want "decode unassigned 03h" (if (= (ge-decode #x03112233) -1) 1 0) 1)
  (want "decode unassigned F2h" (if (= (ge-decode #xF21337F2) -1) 1 0) 1)
  (ge-execute *g* #xF21337F2)
  (want "unknown word retained in cmds" (aref (ge-cmds *g*) #xF2) #xF21337F2)
  (want "unknowns counted" (ge-unknowns *g*) 1)
  (want "last-unknown recorded" (ge-last-unknown *g*) #xF21337F2)
  nil)

(define-entry main "main" ()
  (test-addresses-and-control)
  (test-matrices)
  (test-fields-buffers-and-float24)
  (if (= *bad* 0)
      (host-write-string "all ge_exec checks passed")
      (progn (host-write-string "FAILED ") (host-write-hex *bad* 1)))
  (host-newline)
  nil)
