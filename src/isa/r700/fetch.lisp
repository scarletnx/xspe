;;;; fetch.lisp - AMD R700 vertex fetch (VTX), texture fetch (TEX), memory read (MEM_RD), and LDS.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Implements [R700ISA] Chapters 5-8 and Sections 9.3-9.6:
;;;;   - Vertex fetch (VTX_INST_FETCH, VTX_INST_SEMANTIC): reads from state vertex buffers with
;;;;     stride, offset, endian swap (NONE / 8IN16 / 8IN32), common 8/16/32-bit int/norm/scaled/float
;;;;     data formats, and dst_sel_x/y/z/w swizzle/masking;
;;;;   - Memory read & Local Data Share (VTX_INST_MEM: MEM_OP_RD_SCRATCH, MEM_OP_RD_REDUC,
;;;;     MEM_OP_RD_SCATTER, MEM_OP_LOCAL_DS_WRITE, MEM_OP_LOCAL_DS_READ);
;;;;   - Texture fetch (TEX_INST_SAMPLE*, TEX_INST_LD, TEX_INST_GET_TEXTURE_RESINFO,
;;;;     TEX_INST_GET_NUMBER_OF_SAMPLES, TEX_INST_GET_COMP_TEX_LOD, TEX_INST_GET_LERP,
;;;;     TEX_INST_KEEP_GRADIENTS, TEX_INST_{SET,GET}_GRADIENTS_{H,V}) routed through NOTINLINE hooks
;;;;     R700-TEX-SAMPLE, R700-MEM-READ, and R700-MEM-WRITE so tests run full VS/PS pipelines
;;;;     end-to-end and lower cleanly to C99 while allowing host harnesses to override backends.

(in-package :isa.r700)

;;; ---- NOTINLINE hooks for memory & texture sampling ----------------------------------------------

(declaim (notinline r700-mem-read r700-mem-write r700-tex-sample))

(defun r700-mem-read (st kind dword-addr)
  "Read one 32-bit dword from shader memory KIND (0=scratch, 1=reduction, 2=scatter/mem, 3=stream/ring)."
  (declare (type r700 st) (type u8 kind) (type u32 dword-addr))
  (if (= kind 0)
      (if (< dword-addr +r700-scratch-words+)
          (aref (r700-scratch st) dword-addr)
          0)
      (if (< dword-addr +r700-mem-words+)
          (aref (r700-mem st) dword-addr)
          0)))

(defun r700-mem-write (st kind dword-addr val)
  "Write one 32-bit dword to shader memory KIND (0=scratch, 1=reduction, 2=scatter/mem, 3=stream/ring)."
  (declare (type r700 st) (type u8 kind) (type u32 dword-addr val))
  (if (= kind 0)
      (when (< dword-addr +r700-scratch-words+)
        (setf (aref (r700-scratch st) dword-addr) (wrap 32 val)))
      (when (< dword-addr +r700-mem-words+)
        (setf (aref (r700-mem st) dword-addr) (wrap 32 val))))
  nil)

(defun r700-clamp-coord (v lim)
  (declare (type s32 v) (type u32 lim))
  (cond ((<= lim 1) 0)
        ((< v 0) 0)
        ((>= v (the s32 lim)) (- lim 1))
        (t (wrap 32 v))))

(defun r700-tex-unclamped-lod (st w h coord-norm-mask)
  "Compute unclamped texture LOD from stored horizontal/vertical gradients and TEX_WORD1 LOD_BIAS."
  (declare (type r700 st) (type u32 w h) (type u8 coord-norm-mask))
  (let* ((gh (r700-grad-h st))
         (gv (r700-grad-v st))
         (fw (int-to-f :f32 :rne (the u64 w)))
         (fh (int-to-f :f32 :rne (the u64 h)))
         (nx (logand coord-norm-mask 1))
         (ny (logand coord-norm-mask 2))
         (dhx (if (/= nx 0) (fmul :f32 :rne (aref gh 0) fw) (aref gh 0)))
         (dhy (if (/= ny 0) (fmul :f32 :rne (aref gh 1) fh) (aref gh 1)))
         (dvx (if (/= nx 0) (fmul :f32 :rne (aref gv 0) fw) (aref gv 0)))
         (dvy (if (/= ny 0) (fmul :f32 :rne (aref gv 1) fh) (aref gv 1)))
         (rh2 (fadd :f32 :rne (fmul :f32 :rne dhx dhx) (fmul :f32 :rne dhy dhy)))
         (rv2 (fadd :f32 :rne (fmul :f32 :rne dvx dvx) (fmul :f32 :rne dvy dvy)))
         (rho2 (r700-fmax-dx10 rh2 rv2))
         ;; TEX_WORD1.LOD_BIAS is signed 7-bit S3.4 fixed-point ([-4.0, +4.0))
         (bias (fdiv :f32 :rne (int-to-f :f32 :rne (sext 7 (r700-tex-lod-bias st))) #x41800000))
         (base-lod (if (= (flt :f32 +r700-f32-zero+ rho2) 1)
                       (fmul :f32 :rne +r700-f32-half+ (r700-flog-ieee rho2))
                       +r700-f32-zero+)))
    (declare (type u32 fw fh dhx dhy dvx dvy rh2 rv2 rho2 bias base-lod) (type u8 nx ny))
    (fadd :f32 :rne base-lod bias)))

(defun r700-tex-clamp-lod (lod mips)
  "Clamp computed LOD to [0.0, max(0, mips - 1)]."
  (declare (type u32 lod mips))
  (let ((hi (if (> mips 1) (int-to-f :f32 :rne (the u64 (- mips 1))) +r700-f32-zero+)))
    (declare (type u32 hi))
    (r700-fmin-dx10 hi (r700-fmax-dx10 +r700-f32-zero+ lod))))

(defun r700-tex-lerp-weight (coord dim norm-p)
  "Bilinear fractional weight in [0.0, 1.0) for texel-centred coordinate."
  (declare (type u32 coord dim) (type u8 norm-p))
  (let* ((sc (if (/= norm-p 0) (fmul :f32 :rne coord (int-to-f :f32 :rne (the u64 dim))) coord))
         (tc (fsub :f32 :rne sc +r700-f32-half+))
         (fr (fsub :f32 :rne tc (fround-int :f32 :rdn tc))))
    (declare (type u32 sc tc fr))
    (if (fzero-p :f32 fr) +r700-f32-zero+ fr)))

(defun r700-tex-sample (st tex-inst resource-id sampler-id cx cy cz cw coord-norm-mask)
  "Default texture fetch/sample hook: writes 4 result channels into (r700-tex-out st).
   Backed by ST's texture descriptors (RGBA32F linear in ST's mem). Declared NOTINLINE for overriding."
  (declare (type r700 st) (type u32 tex-inst resource-id sampler-id cx cy cz cw)
           (type u8 coord-norm-mask))
  (declare (ignore sampler-id cw))
  (let ((out (r700-tex-out st)))
    (setf (aref out 0) 0 (aref out 1) 0 (aref out 2) 0 (aref out 3) +r700-f32-one+)
    (when (< resource-id +r700-tex-max+)
      (let ((base (aref (r700-tex-base st) resource-id))
            (w (aref (r700-tex-w st) resource-id))
            (h (aref (r700-tex-h st) resource-id))
            (d (aref (r700-tex-d st) resource-id))
            (mips (aref (r700-tex-mips st) resource-id))
            (samples (aref (r700-tex-samples st) resource-id)))
        (declare (type u32 base w h d mips samples))
        (cond
          ((= tex-inst 4)                                ; TEX_INST_GET_TEXTURE_RESINFO
           (setf (aref out 0) (int-to-f :f32 :rne (the u64 w))
                 (aref out 1) (int-to-f :f32 :rne (the u64 h))
                 (aref out 2) (int-to-f :f32 :rne (the u64 d))
                 (aref out 3) (int-to-f :f32 :rne (the u64 mips))))
          ((= tex-inst 5)                                ; TEX_INST_GET_NUMBER_OF_SAMPLES
           (setf (aref out 0) w
                 (aref out 1) h
                 (aref out 2) d
                 (aref out 3) samples))
          ((= tex-inst 6)                                ; TEX_INST_GET_COMP_TEX_LOD
           (let* ((lod-u (r700-tex-unclamped-lod st w h coord-norm-mask))
                  (lod-c (r700-tex-clamp-lod lod-u mips)))
             (declare (type u32 lod-u lod-c))
             (setf (aref out 0) lod-c
                   (aref out 1) lod-u
                   (aref out 2) +r700-f32-zero+
                   (aref out 3) +r700-f32-zero+)))
          ((= tex-inst 9)                                ; TEX_INST_GET_LERP
           (let* ((lod-c (r700-tex-clamp-lod (r700-tex-unclamped-lod st w h coord-norm-mask) mips))
                  (lw (fsub :f32 :rne lod-c (fround-int :f32 :rdn lod-c))))
             (declare (type u32 lod-c lw))
             (setf (aref out 0) (r700-tex-lerp-weight cx w (logand coord-norm-mask 1))
                   (aref out 1) (r700-tex-lerp-weight cy h (logand coord-norm-mask 2))
                   (aref out 2) (if (> d 1)
                                    (r700-tex-lerp-weight cz d (logand coord-norm-mask 4))
                                    +r700-f32-zero+)
                   (aref out 3) (if (fzero-p :f32 lw) +r700-f32-zero+ lw))))
          ((= tex-inst 10)                               ; TEX_INST_KEEP_GRADIENTS
           ;; Retain stored gradients; return border colour (0,0,0,0) when destination is unmasked
           (setf (aref out 0) +r700-f32-zero+
                 (aref out 1) +r700-f32-zero+
                 (aref out 2) +r700-f32-zero+
                 (aref out 3) +r700-f32-zero+))
          ((and (> w 0) (> h 0))
           (let ((tx 0) (ty 0))
             (declare (type u32 tx ty))
             (if (= tex-inst 3)                          ; TEX_INST_LD (integer coords)
                 (setq tx (r700-clamp-coord (sext 32 cx) w)
                       ty (r700-clamp-coord (sext 32 cy) h))
                 (let* ((fx (if (/= (logand coord-norm-mask 1) 0)
                                (fmul :f32 :rne cx (int-to-f :f32 :rne (the u64 w)))
                                cx))
                        (fy (if (/= (logand coord-norm-mask 2) 0)
                                (fmul :f32 :rne cy (int-to-f :f32 :rne (the u64 h)))
                                cy))
                        (ix (fcvt-to-int :f32 :rdn fx -32768 32767))
                        (iy (fcvt-to-int :f32 :rdn fy -32768 32767)))
                   (declare (type u32 fx fy) (type s32 ix iy))
                   (setq tx (r700-clamp-coord ix w)
                         ty (r700-clamp-coord iy h))))
             (let ((addr (+ base (* (+ (* ty w) tx) 16))))
               (declare (type u32 addr))
               (setf (aref out 0) (r700-mem-read32 st addr)
                     (aref out 1) (r700-mem-read32 st (+ addr 4))
                     (aref out 2) (r700-mem-read32 st (+ addr 8))
                     (aref out 3) (r700-mem-read32 st (+ addr 12))))))))))
  nil)

;;; ---- swizzle & format decoding helpers ----------------------------------------------------------

(defun r700-endian-swap32 (v mode)
  (declare (type u32 v) (type u8 mode))
  (case mode
    (1 (logior (ash (logand v #x00FF00FF) 8)
               (logand (ash v -8) #x00FF00FF)))          ; ENDIAN_8IN16
    (2 (logior (ash (logand v #xFF) 24)
               (ash (logand v #xFF00) 8)
               (logand (ash v -8) #xFF00)
               (logand (ash v -24) #xFF)))               ; ENDIAN_8IN32
    (t v)))

(defun r700-endian-swap16 (v mode)
  (declare (type u32 v) (type u8 mode))
  (if (or (= mode 1) (= mode 2))
      (logior (ash (logand v #xFF) 8) (logand (ash v -8) #xFF))
      (logand v #xFFFF)))

(defun r700-unpack-u8 (v num-fmt comp)
  (declare (type u32 v) (type u8 num-fmt comp))
  (let ((b (logand v #xFF)))
    (declare (type u32 b))
    (if (= comp 0)
        (case num-fmt
          (0 (fdiv :f32 :rne (int-to-f :f32 :rne (the u64 b)) #x437F0000)) ; UNORM / 255.0
          (2 (int-to-f :f32 :rne (the u64 b)))                             ; USCALED
          (t b))                                                           ; UINT
        (let ((s (sext 8 b)))
          (declare (type s32 s))
          (case num-fmt
            (0 (r700-fmax-dx9 #xBF800000 (fdiv :f32 :rne (int-to-f :f32 :rne s) #x42FE0000))) ; SNORM / 127.0
            (2 (int-to-f :f32 :rne s))                                     ; SSCALED
            (t (wrap 32 s)))))))                                           ; SINT

(defun r700-unpack-u16 (v num-fmt comp)
  (declare (type u32 v) (type u8 num-fmt comp))
  (let ((h (logand v #xFFFF)))
    (declare (type u32 h))
    (if (= comp 0)
        (case num-fmt
          (0 (fdiv :f32 :rne (int-to-f :f32 :rne (the u64 h)) #x477FFF00)) ; UNORM / 65535.0
          (2 (int-to-f :f32 :rne (the u64 h)))                             ; USCALED
          (t h))                                                           ; UINT
        (let ((s (sext 16 h)))
          (declare (type s32 s))
          (case num-fmt
            (0 (r700-fmax-dx9 #xBF800000 (fdiv :f32 :rne (int-to-f :f32 :rne s) #x46FFFE00))) ; SNORM / 32767.0
            (2 (int-to-f :f32 :rne s))                                     ; SSCALED
            (t (wrap 32 s)))))))                                           ; SINT

(defun r700-unpack-u32 (v num-fmt comp is-flt)
  (declare (type u32 v) (type u8 num-fmt comp is-flt))
  (cond ((/= is-flt 0) v)
        ((= num-fmt 2)
         (if (= comp 0)
             (int-to-f :f32 :rne (the u64 v))
             (int-to-f :f32 :rne (sext 32 v))))
        (t v)))

(defun r700-fetch-swizzle-write (st dst-gpr dst-rel sx sy sz sw v0 v1 v2 v3 is-mem-rd)
  "Write fetched vec4 (V0..V3) to GPR[dst-gpr (+ aL if dst-rel)] using dst_sel_x/y/z/w."
  (declare (type r700 st) (type u32 dst-gpr v0 v1 v2 v3) (type u8 dst-rel sx sy sz sw is-mem-rd))
  (let* ((eff (if (/= dst-rel 0) (+ (the s32 dst-gpr) (r700-al st)) (the s32 dst-gpr)))
         (gcnt (the s32 (r700-gpr-count st)))
         (tlo (- 128 (the s32 (r700-temp-count st))))
         (valid-dst (b2i (or (and (>= eff 0) (< eff gcnt))
                             (and (= dst-rel 0) (>= eff tlo) (< eff 128)))))
         (reg (if (/= valid-dst 0) (wrap 32 eff) 0)))
    (declare (type s32 eff gcnt tlo) (type u8 valid-dst) (type u32 reg))
    ;; Section 4.6.3: OOB VTX/TEX writes are inhibited; OOB MEM_RD writes go to GPR0
    (when (or (/= valid-dst 0) (/= is-mem-rd 0))
      (dotimes (c 4)
        (let ((sel (case c (0 sx) (1 sy) (2 sz) (t sw))))
          (declare (type u8 sel))
          (when (/= sel 7)
            (let ((val (case sel
                         (0 v0) (1 v1) (2 v2) (3 v3)
                         (4 +r700-f32-zero+)
                         (5 +r700-f32-one+)
                         (t 0))))
              (declare (type u32 val))
              (r700-gpr-set st reg c val)))))))
  nil)

(defun r700-read-gpr-rel-al (st reg rel chan)
  (declare (type r700 st) (type u32 reg chan) (type u8 rel))
  (if (= rel 0)
      (r700-gpr-get st reg chan)
      (let ((eff (+ (the s32 reg) (r700-al st))))
        (declare (type s32 eff))
        (if (and (>= eff 0) (< eff (the s32 (r700-gpr-count st))))
            (r700-gpr-get st (wrap 32 eff) chan)
            (r700-gpr-get st 0 chan)))))

;;; ---- vertex fetch (VTX_INST_FETCH & VTX_INST_SEMANTIC) ------------------------------------------

(defun r700-exec-vtx-fetch (st w0 w1 w2 is-semantic)
  (declare (type r700 st) (type u32 w0 w1 w2) (type u8 is-semantic))
  (let* ((fetch-type (r700-field vtx_word0 fetch_type w0))
         (buf-id (r700-field vtx_word0 buffer_id w0))
         (src-gpr (r700-field vtx_word0 src_gpr w0))
         (src-rel (r700-field vtx_word0 src_rel w0))
         (src-sel-x (r700-field vtx_word0 src_sel_x w0))
         (dst-gpr (if (/= is-semantic 0)
                      (let ((sem (r700-field vtx_word1_sem semantic_id w1)))
                        (declare (type u32 sem))
                        (if (< sem +r700-sem-max+) (aref (r700-sem-gpr st) sem) (logand sem #x7F)))
                      (r700-field vtx_word1_gpr dst_gpr w1)))
         (dst-rel (if (/= is-semantic 0) 0 (r700-field vtx_word1_gpr dst_rel w1)))
         (sx (r700-field vtx_word1 dst_sel_x w1))
         (sy (r700-field vtx_word1 dst_sel_y w1))
         (sz (r700-field vtx_word1 dst_sel_z w1))
         (sw (r700-field vtx_word1 dst_sel_w w1))
         (use-const (r700-field vtx_word1 use_const_fields w1))
         (dfmt (if (and (/= use-const 0) (< buf-id +r700-vbuf-max+))
                   (aref (r700-vbuf-fmt st) buf-id)
                   (r700-field vtx_word1 data_format w1)))
         (nfmt (if (and (/= use-const 0) (< buf-id +r700-vbuf-max+))
                   (aref (r700-vbuf-num st) buf-id)
                   (r700-field vtx_word1 num_format_all w1)))
         (comp (if (and (/= use-const 0) (< buf-id +r700-vbuf-max+))
                   (aref (r700-vbuf-comp st) buf-id)
                   (r700-field vtx_word1 format_comp_all w1)))
         (offset (r700-field vtx_word2 offset w2))
         (eswap (r700-field vtx_word2 endian_swap w2))
         (no-stride (r700-field vtx_word2 const_buf_no_stride w2))
         (idx (if (= fetch-type 2) 0 (r700-read-gpr-rel-al st src-gpr src-rel src-sel-x)))
         (base (if (< buf-id +r700-vbuf-max+) (aref (r700-vbuf-base st) buf-id) 0))
         (stride (if (and (= no-stride 0) (< buf-id +r700-vbuf-max+))
                     (aref (r700-vbuf-stride st) buf-id)
                     0))
         (addr (wrap 32 (+ base (* idx stride) offset)))
         (v0 +r700-f32-zero+) (v1 +r700-f32-zero+) (v2 +r700-f32-zero+) (v3 +r700-f32-one+))
    (declare (type u32 buf-id src-gpr dst-gpr offset idx base stride addr v0 v1 v2 v3)
             (type u8 fetch-type src-rel src-sel-x dst-rel sx sy sz sw use-const dfmt nfmt comp eswap no-stride))
    (case dfmt
      (1  ; FMT_8
       (setq v0 (r700-unpack-u8 (r700-mem-read8 st addr) nfmt comp)))
      (5  ; FMT_16
       (setq v0 (r700-unpack-u16 (r700-endian-swap16 (r700-mem-read16 st addr) eswap) nfmt comp)))
      (6  ; FMT_16_FLOAT
       (setq v0 (bits16-f32 (r700-endian-swap16 (r700-mem-read16 st addr) eswap))))
      (7  ; FMT_8_8
       (setq v0 (r700-unpack-u8 (r700-mem-read8 st addr) nfmt comp)
             v1 (r700-unpack-u8 (r700-mem-read8 st (+ addr 1)) nfmt comp)))
      ((13 14) ; FMT_32 / FMT_32_FLOAT
       (setq v0 (r700-unpack-u32 (r700-endian-swap32 (r700-mem-read32 st addr) eswap) nfmt comp (b2i (= dfmt 14)))))
      (15 ; FMT_16_16
       (setq v0 (r700-unpack-u16 (r700-endian-swap16 (r700-mem-read16 st addr) eswap) nfmt comp)
             v1 (r700-unpack-u16 (r700-endian-swap16 (r700-mem-read16 st (+ addr 2)) eswap) nfmt comp)))
      (16 ; FMT_16_16_FLOAT
       (setq v0 (bits16-f32 (r700-endian-swap16 (r700-mem-read16 st addr) eswap))
             v1 (bits16-f32 (r700-endian-swap16 (r700-mem-read16 st (+ addr 2)) eswap))))
      (26 ; FMT_8_8_8_8
       (let ((w (r700-endian-swap32 (r700-mem-read32 st addr) eswap)))
         (declare (type u32 w))
         (setq v0 (r700-unpack-u8 w nfmt comp)
               v1 (r700-unpack-u8 (ash w -8) nfmt comp)
               v2 (r700-unpack-u8 (ash w -16) nfmt comp)
               v3 (r700-unpack-u8 (ash w -24) nfmt comp))))
      ((29 30) ; FMT_32_32 / FMT_32_32_FLOAT
       (let ((flt (b2i (= dfmt 30))))
         (declare (type u8 flt))
         (setq v0 (r700-unpack-u32 (r700-endian-swap32 (r700-mem-read32 st addr) eswap) nfmt comp flt)
               v1 (r700-unpack-u32 (r700-endian-swap32 (r700-mem-read32 st (+ addr 4)) eswap) nfmt comp flt))))
      (31 ; FMT_16_16_16_16
       (setq v0 (r700-unpack-u16 (r700-endian-swap16 (r700-mem-read16 st addr) eswap) nfmt comp)
             v1 (r700-unpack-u16 (r700-endian-swap16 (r700-mem-read16 st (+ addr 2)) eswap) nfmt comp)
             v2 (r700-unpack-u16 (r700-endian-swap16 (r700-mem-read16 st (+ addr 4)) eswap) nfmt comp)
             v3 (r700-unpack-u16 (r700-endian-swap16 (r700-mem-read16 st (+ addr 6)) eswap) nfmt comp)))
      (32 ; FMT_16_16_16_16_FLOAT
       (setq v0 (bits16-f32 (r700-endian-swap16 (r700-mem-read16 st addr) eswap))
             v1 (bits16-f32 (r700-endian-swap16 (r700-mem-read16 st (+ addr 2)) eswap))
             v2 (bits16-f32 (r700-endian-swap16 (r700-mem-read16 st (+ addr 4)) eswap))
             v3 (bits16-f32 (r700-endian-swap16 (r700-mem-read16 st (+ addr 6)) eswap))))
      ((34 35) ; FMT_32_32_32_32 / FMT_32_32_32_32_FLOAT
       (let ((flt (b2i (= dfmt 35))))
         (declare (type u8 flt))
         (setq v0 (r700-unpack-u32 (r700-endian-swap32 (r700-mem-read32 st addr) eswap) nfmt comp flt)
               v1 (r700-unpack-u32 (r700-endian-swap32 (r700-mem-read32 st (+ addr 4)) eswap) nfmt comp flt)
               v2 (r700-unpack-u32 (r700-endian-swap32 (r700-mem-read32 st (+ addr 8)) eswap) nfmt comp flt)
               v3 (r700-unpack-u32 (r700-endian-swap32 (r700-mem-read32 st (+ addr 12)) eswap) nfmt comp flt))))
      ((47 48) ; FMT_32_32_32 / FMT_32_32_32_FLOAT
       (let ((flt (b2i (= dfmt 48))))
         (declare (type u8 flt))
         (setq v0 (r700-unpack-u32 (r700-endian-swap32 (r700-mem-read32 st addr) eswap) nfmt comp flt)
               v1 (r700-unpack-u32 (r700-endian-swap32 (r700-mem-read32 st (+ addr 4)) eswap) nfmt comp flt)
               v2 (r700-unpack-u32 (r700-endian-swap32 (r700-mem-read32 st (+ addr 8)) eswap) nfmt comp flt))))
      (t
       (r700-refuse st (r700-fetch-op w0 1) w0 w1)
       (return-from r700-exec-vtx-fetch 0)))
    (r700-fetch-swizzle-write st dst-gpr dst-rel sx sy sz sw v0 v1 v2 v3 0))
  1)

;;; ---- memory read & LDS instructions (VTX_INST_MEM) ----------------------------------------------

(defun r700-exec-mem-op (st w0 w1 w2)
  (declare (type r700 st) (type u32 w0 w1 w2))
  (let ((mem-op (r700-field mem_rd_word0 mem_op w0)))
    (declare (type u8 mem-op))
    (cond
      ((or (= mem-op 0) (= mem-op 1) (= mem-op 2))       ; MEM_OP_RD_{SCRATCH,REDUC,SCATTER}
       (let* ((esize (+ (r700-field mem_rd_word0 elem_size w0) 1))
              (indexed (r700-field mem_rd_word0 indexed w0))
              (src-gpr (r700-field mem_rd_word0 src_gpr w0))
              (src-rel (r700-field mem_rd_word0 src_rel w0))
              (src-sel-x (r700-field mem_rd_word0 src_sel_x w0))
              (burst (+ (r700-field mem_rd_word0 burst_cnt w0) 1))
              (dst-gpr (r700-field mem_rd_word1 dst_gpr w1))
              (dst-rel (r700-field mem_rd_word1 dst_rel w1))
              (sx (r700-field mem_rd_word1 dst_sel_x w1))
              (sy (r700-field mem_rd_word1 dst_sel_y w1))
              (sz (r700-field mem_rd_word1 dst_sel_z w1))
              (sw (r700-field mem_rd_word1 dst_sel_w w1))
              (abase (r700-field mem_rd_word2 array_base w2))
              (eswap (r700-field mem_rd_word2 endian_swap w2))
              (asize (r700-field mem_rd_word2 array_size w2))
              (idx (if (/= indexed 0) (r700-read-gpr-rel-al st src-gpr src-rel src-sel-x) 0))
              (first-dw (* (+ abase idx) esize))
              (max-dw (* (+ abase asize 1) esize)))
         (declare (type u32 esize src-gpr burst dst-gpr abase asize idx first-dw max-dw)
                  (type u8 indexed src-rel src-sel-x dst-rel sx sy sz sw eswap))
         (dotimes (b burst)
           (let* ((base-dw (+ first-dw (* b esize)))
                  (v0 (if (and (< base-dw max-dw) (> esize 0))
                          (r700-endian-swap32 (r700-mem-read st mem-op base-dw) eswap) 0))
                  (v1 (if (and (< (+ base-dw 1) max-dw) (> esize 1))
                          (r700-endian-swap32 (r700-mem-read st mem-op (+ base-dw 1)) eswap) 0))
                  (v2 (if (and (< (+ base-dw 2) max-dw) (> esize 2))
                          (r700-endian-swap32 (r700-mem-read st mem-op (+ base-dw 2)) eswap) 0))
                  (v3 (if (and (< (+ base-dw 3) max-dw) (> esize 3))
                          (r700-endian-swap32 (r700-mem-read st mem-op (+ base-dw 3)) eswap) 0)))
             (declare (type u32 base-dw v0 v1 v2 v3))
             (r700-fetch-swizzle-write st (+ dst-gpr b) dst-rel sx sy sz sw v0 v1 v2 v3 1))))
       1)
      ((= mem-op 4)                                      ; MEM_OP_LOCAL_DS_WRITE
       (let* ((sgpr (r700-field mem_dsw_word0 src_gpr w0))
              (srel (b2i (= (r700-field mem_dsw_word0 src_rel_mode w0) 1)))
              (sx (r700-field mem_dsw_word0 src_sel_x w0))
              (sy (r700-field mem_dsw_word0 src_sel_y w0))
              (sz (r700-field mem_dsw_word0 src_sel_z w0))
              (sw (r700-field mem_dsw_word0 src_sel_w w0))
              (didx (logior (r700-field mem_dsw_word1 dst_index w1)
                            (ash (r700-field mem_dsw_word1 dst_index_ext w1) 6)))
              (burst (+ (r700-field mem_dsw_word2 burst_cnt w2) 1))
              (lds (r700-lds st)))
         (declare (type u32 sgpr didx burst) (type u8 srel sx sy sz sw))
         (dotimes (b burst)
           (let ((base (* (+ didx b) 4)))
             (declare (type u32 base))
             (dotimes (c 4)
               (let ((sel (case c (0 sx) (1 sy) (2 sz) (t sw))))
                 (declare (type u8 sel))
                 (when (and (/= sel 7) (< (+ base c) +r700-lds-words+))
                   (let ((val (cond ((< sel 4) (r700-read-gpr-rel-al st (+ sgpr b) srel sel))
                                    ((= sel 4) +r700-f32-zero+)
                                    ((= sel 5) +r700-f32-one+)
                                    (t 0))))
                     (declare (type u32 val))
                     (setf (aref lds (+ base c)) val))))))))
       1)
      ((= mem-op 5)                                      ; MEM_OP_LOCAL_DS_READ
       (let* ((rd-off (r700-field mem_dsr_word0 rd_offset w0))
              (dgpr (r700-field mem_dsr_word1 dst_gpr w1))
              (drel (b2i (= (r700-field mem_dsr_word1 dst_rel_mode w1) 1)))
              (wx (r700-field mem_dsr_word1 dst_wr_x w1))
              (wy (r700-field mem_dsr_word1 dst_wr_y w1))
              (wz (r700-field mem_dsr_word1 dst_wr_z w1))
              (ww (r700-field mem_dsr_word1 dst_wr_w w1))
              (burst (+ (r700-field mem_dsr_word2 burst_cnt w2) 1))
              (lds (r700-lds st)))
         (declare (type u32 rd-off dgpr burst) (type u8 drel wx wy wz ww))
         (dotimes (b burst)
           (let ((base (* (+ rd-off b) 4)))
             (declare (type u32 base))
             (when (< (+ base 3) +r700-lds-words+)
               (r700-fetch-swizzle-write st (+ dgpr b) drel
                                         (if (/= wx 0) 0 7) (if (/= wy 0) 1 7)
                                         (if (/= wz 0) 2 7) (if (/= ww 0) 3 7)
                                         (aref lds base) (aref lds (+ base 1))
                                         (aref lds (+ base 2)) (aref lds (+ base 3)) 1)))))
       1)
      (t
       (r700-refuse st (r700-fetch-op w0 1) w0 w1)
       0))))

;;; ---- VTX & TEX clause executors -----------------------------------------------------------------

(defun r700-tex-src-elem (st reg rel sel)
  (declare (type r700 st) (type u32 reg) (type u8 rel sel))
  (cond ((< sel 4) (r700-read-gpr-rel-al st reg rel sel))
        ((= sel 4) +r700-f32-zero+)
        ((= sel 5) +r700-f32-one+)
        (t 0)))

(defun r700-exec-vtx-clause (st addr count)
  "Execute COUNT + 1 128-bit vertex/memory fetch instructions starting at qword ADDR."
  (declare (type r700 st) (type u32 addr count))
  (let ((prog (r700-prog st))
        (plen (r700-prog-len st))
        (n (+ count 1)))
    (declare (type u32 plen n))
    (dotimes (i n)
      (let ((dw (+ (* addr 2) (* i 4))))
        (declare (type u32 dw))
        (when (>= (+ dw 3) plen)
          (r700-fault st 0 0)
          (return-from r700-exec-vtx-clause 0))
        (let* ((w0 (aref prog dw))
               (w1 (aref prog (+ dw 1)))
               (w2 (aref prog (+ dw 2)))
               (vinst (r700-field vtx_word0 vtx_inst w0))
               (ok (case vinst
                     (0 (r700-exec-vtx-fetch st w0 w1 w2 0))
                     (1 (r700-exec-vtx-fetch st w0 w1 w2 1))
                     (2 (r700-exec-mem-op st w0 w1 w2))
                     (t (r700-refuse st (r700-fetch-op w0 1) w0 w1) 0))))
          (declare (type u32 w0 w1 w2) (type u8 vinst ok))
          (when (= ok 0) (return-from r700-exec-vtx-clause 0))))))
  1)

(defun r700-exec-tex-clause (st addr count)
  "Execute COUNT + 1 128-bit texture/fetch instructions starting at qword ADDR."
  (declare (type r700 st) (type u32 addr count))
  (let ((prog (r700-prog st))
        (plen (r700-prog-len st))
        (n (+ count 1)))
    (declare (type u32 plen n))
    (dotimes (i n)
      (let ((dw (+ (* addr 2) (* i 4))))
        (declare (type u32 dw))
        (when (>= (+ dw 3) plen)
          (r700-fault st 0 0)
          (return-from r700-exec-tex-clause 0))
        (let* ((w0 (aref prog dw))
               (w1 (aref prog (+ dw 1)))
               (w2 (aref prog (+ dw 2)))
               (tinst (r700-field tex_word0 tex_inst w0)))
          (declare (type u32 w0 w1 w2) (type u8 tinst))
          (cond
            ((= tinst 0)
             (when (= (r700-exec-vtx-fetch st w0 w1 w2 0) 0) (return-from r700-exec-tex-clause 0)))
            ((= tinst 1)
             (when (= (r700-exec-vtx-fetch st w0 w1 w2 1) 0) (return-from r700-exec-tex-clause 0)))
            ((= tinst 2)
             (when (= (r700-exec-mem-op st w0 w1 w2) 0) (return-from r700-exec-tex-clause 0)))
            ((or (= tinst 3) (= tinst 4) (= tinst 5) (= tinst 6) (= tinst 7) (= tinst 8)
                 (= tinst 9) (= tinst 10) (= tinst 11) (= tinst 12) (and (>= tinst 16) (<= tinst 31)))
             (let* ((res-id (r700-field tex_word0 resource_id w0))
                    (sgpr (r700-field tex_word0 src_gpr w0))
                    (srel (r700-field tex_word0 src_rel w0))
                    (dgpr (r700-field tex_word1 dst_gpr w1))
                    (drel (r700-field tex_word1 dst_rel w1))
                    (dx (r700-field tex_word1 dst_sel_x w1))
                    (dy (r700-field tex_word1 dst_sel_y w1))
                    (dz (r700-field tex_word1 dst_sel_z w1))
                    (dw-sel (r700-field tex_word1 dst_sel_w w1))
                    (cnorm (logior (r700-field tex_word1 coord_type_x w1)
                                   (ash (r700-field tex_word1 coord_type_y w1) 1)
                                   (ash (r700-field tex_word1 coord_type_z w1) 2)
                                   (ash (r700-field tex_word1 coord_type_w w1) 3)))
                    (samp-id (r700-field tex_word2 sampler_id w2))
                    (cx (r700-tex-src-elem st sgpr srel (r700-field tex_word2 src_sel_x w2)))
                    (cy (r700-tex-src-elem st sgpr srel (r700-field tex_word2 src_sel_y w2)))
                    (cz (r700-tex-src-elem st sgpr srel (r700-field tex_word2 src_sel_z w2)))
                    (cw (r700-tex-src-elem st sgpr srel (r700-field tex_word2 src_sel_w w2))))
               (declare (type u32 res-id sgpr dgpr samp-id cx cy cz cw)
                        (type u8 srel drel dx dy dz dw-sel cnorm))
               (cond
                 ((= tinst 11)                           ; TEX_INST_SET_GRADIENTS_H
                  (let ((gh (r700-grad-h st)))
                    (setf (aref gh 0) cx (aref gh 1) cy (aref gh 2) cz (aref gh 3) cw)))
                 ((= tinst 12)                           ; TEX_INST_SET_GRADIENTS_V
                  (let ((gv (r700-grad-v st)))
                    (setf (aref gv 0) cx (aref gv 1) cy (aref gv 2) cz (aref gv 3) cw)))
                 ((= tinst 7)                            ; TEX_INST_GET_GRADIENTS_H
                  (let ((gh (r700-grad-h st)))
                    (r700-fetch-swizzle-write st dgpr drel dx dy dz dw-sel
                                              (aref gh 0) (aref gh 1) (aref gh 2) (aref gh 3) 0)))
                 ((= tinst 8)                            ; TEX_INST_GET_GRADIENTS_V
                  (let ((gv (r700-grad-v st)))
                    (r700-fetch-swizzle-write st dgpr drel dx dy dz dw-sel
                                              (aref gv 0) (aref gv 1) (aref gv 2) (aref gv 3) 0)))
                 (t
                  (setf (r700-tex-lod-bias st) (r700-field tex_word1 lod_bias w1))
                  (r700-tex-sample st tinst res-id samp-id cx cy cz cw cnorm)
                  (let ((to (r700-tex-out st)))
                    (r700-fetch-swizzle-write st dgpr drel dx dy dz dw-sel
                                              (aref to 0) (aref to 1) (aref to 2) (aref to 3) 0))))))
            (t
             (r700-refuse st (r700-fetch-op w0 0) w0 w1)
             (return-from r700-exec-tex-clause 0)))))))
  1)
