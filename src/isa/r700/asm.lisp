;;;; asm.lisp - declarative R700 instruction word encoders driven directly by gen/enc.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;;   (r700-word FORMAT :field val ...)
;;;;
;;;; Packs a 32-bit doubleword of FORMAT using the field positions from GEN/ENC.LISP (FIND-R700-FORMAT).
;;;; A value that is a quoted symbol (e.g. 'cf_inst_alu, 'op2_inst_add, 'sel_x) is resolved at macroexpand
;;;; time against DEFR7ENUM entries for that format/field; runtime expressions are masked to the field's
;;;; bit width and shifted to its LSB, so R700-WORD works identically in Lisp and lowered C99.
;;;;
;;;;   (r700-enum-val FORMAT FIELD NAME)   compile-time integer value of an enumeration symbol

(in-package :isa.r700)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun r700-find-field (format field)
    (or (assoc (symbol-name field) (r7f-fields (find-r700-format format))
               :key #'symbol-name :test #'string=)
        (error "R700 format ~S has no field ~S" format field)))

  (defun r700-resolve-enum (format field name)
    (let ((fname (symbol-name format))
          (flname (symbol-name field))
          (ename (symbol-name name)))
      (or (loop for e in (r700-enums)
                when (and (string= (symbol-name (r7e-format e)) fname)
                          (member flname (r7e-fields e) :key #'symbol-name :test #'string=)
                          (string= (symbol-name (r7e-name e)) ename))
                  return (r7e-value e))
          (error "R700 format ~S field ~S has no enum ~S" format field name)))))

(defmacro r700-enum-val (format field name)
  "Compile-time integer value of enum NAME in FORMAT's FIELD."
  (r700-resolve-enum format field name))

(defmacro r700-word (format &rest pairs)
  "Pack a 32-bit R700 instruction doubleword of FORMAT from :FIELD VALUE pairs."
  (when (oddp (length pairs))
    (error "r700-word ~S requires even number of field/value arguments" format))
  (let ((terms nil))
    (loop for (k v) on pairs by #'cddr
          do (let* ((f (r700-find-field format k))
                    (lsb (second f))
                    (w (third f))
                    (mask (1- (ash 1 w)))
                    (val (if (and (consp v) (eq (car v) 'quote) (symbolp (second v)))
                             (r700-resolve-enum format k (second v))
                             v)))
               (if (integerp val)
                   (push (ash (logand val mask) lsb) terms)
                   (push `(ash (logand ,val ,mask) ,lsb) terms))))
    (if (null terms)
        0
        `(logior ,@(nreverse terms)))))

;;; ---- convenience word packers (work at compile time and run time in C99) ------------------------

(defmacro r700-enc-cf (addr cf-inst &key (pop-count 0) (cf-const 0) (cond 0) (count 0) (call-count 0)
                       (end-of-program 0) (valid-pixel-mode 0) (whole-quad-mode 0) (barrier 1))
  "Return (values w0 w1) for a CF_WORD0/CF_WORD1 instruction."
  `(values (r700-word cf_word0 :addr ,addr)
           (r700-word cf_word1 :pop_count ,pop-count :cf_const ,cf-const :cond ,cond
                      :count (logand ,count 7) :call_count ,call-count :count_3 (ash ,count -3)
                      :end_of_program ,end-of-program :valid_pixel_mode ,valid-pixel-mode
                      :cf_inst ,cf-inst :whole_quad_mode ,whole-quad-mode :barrier ,barrier)))

(defmacro r700-enc-cf-alu (addr count &key (cf-inst ''cf_inst_alu)
                           (kcache-bank0 0) (kcache-mode0 0) (kcache-addr0 0)
                           (kcache-bank1 0) (kcache-mode1 0) (kcache-addr1 0)
                           (alt-const 0) (whole-quad-mode 0) (barrier 1))
  "Return (values w0 w1) for a CF_ALU_WORD0/CF_ALU_WORD1 clause initiator (COUNT = slots - 1)."
  `(values (r700-word cf_alu_word0 :addr ,addr :kcache_bank0 ,kcache-bank0
                      :kcache_bank1 ,kcache-bank1 :kcache_mode0 ,kcache-mode0)
           (r700-word cf_alu_word1 :kcache_mode1 ,kcache-mode1 :kcache_addr0 ,kcache-addr0
                      :kcache_addr1 ,kcache-addr1 :count ,count :alt_const ,alt-const
                      :cf_inst ,cf-inst :whole_quad_mode ,whole-quad-mode :barrier ,barrier)))

(defmacro r700-enc-export (array-base type rw-gpr &key (cf-inst ''cf_inst_export_done)
                           (rw-rel 0) (index-gpr 0) (elem-size 0)
                           (sel-x 0) (sel-y 1) (sel-z 2) (sel-w 3)
                           (burst-count 0) (end-of-program 0) (valid-pixel-mode 0)
                           (whole-quad-mode 0) (barrier 1))
  "Return (values w0 w1) for a CF_ALLOC_EXPORT_WORD0 + WORD1_SWIZ export instruction."
  `(values (r700-word cf_alloc_export_word0 :array_base ,array-base :type ,type
                      :rw_gpr ,rw-gpr :rw_rel ,rw-rel :index_gpr ,index-gpr :elem_size ,elem-size)
           (logior (r700-word cf_alloc_export_word1_swiz :sel_x ,sel-x :sel_y ,sel-y
                              :sel_z ,sel-z :sel_w ,sel-w)
                   (r700-word cf_alloc_export_word1 :burst_count ,burst-count
                              :end_of_program ,end-of-program :valid_pixel_mode ,valid-pixel-mode
                              :cf_inst ,cf-inst :whole_quad_mode ,whole-quad-mode :barrier ,barrier))))

(defmacro r700-enc-mem-export (array-base type rw-gpr cf-inst &key (rw-rel 0) (index-gpr 0)
                               (elem-size 3) (array-size 15) (comp-mask 15)
                               (burst-count 0) (end-of-program 0) (valid-pixel-mode 0)
                               (whole-quad-mode 0) (barrier 1))
  "Return (values w0 w1) for a CF_ALLOC_EXPORT_WORD0 + WORD1_BUF memory write instruction."
  `(values (r700-word cf_alloc_export_word0 :array_base ,array-base :type ,type
                      :rw_gpr ,rw-gpr :rw_rel ,rw-rel :index_gpr ,index-gpr :elem_size ,elem-size)
           (logior (r700-word cf_alloc_export_word1_buf :array_size ,array-size :comp_mask ,comp-mask)
                   (r700-word cf_alloc_export_word1 :burst_count ,burst-count
                              :end_of_program ,end-of-program :valid_pixel_mode ,valid-pixel-mode
                              :cf_inst ,cf-inst :whole_quad_mode ,whole-quad-mode :barrier ,barrier))))

(defmacro r700-enc-alu-op2 (inst dst-gpr dst-elem src0-sel src0-chan &key
                            (src1-sel 0) (src1-chan 0)
                            (src0-rel 0) (src1-rel 0) (src0-neg 0) (src1-neg 0)
                            (src0-abs 0) (src1-abs 0)
                            (index-mode 0) (pred-sel 0) (last 1)
                            (update-exec 0) (update-pred 0) (write-mask 1)
                            (omod 0) (bank-swizzle 0) (dst-rel 0) (clamp 0))
  "Return (values w0 w1) for an ALU OP2 instruction pair."
  `(values (r700-word alu_word0 :src0_sel ,src0-sel :src0_rel ,src0-rel :src0_chan ,src0-chan
                      :src0_neg ,src0-neg :src1_sel ,src1-sel :src1_rel ,src1-rel
                      :src1_chan ,src1-chan :src1_neg ,src1-neg
                      :index_mode ,index-mode :pred_sel ,pred-sel :last ,last)
           (r700-word alu_word1_op2_v2 :src0_abs ,src0-abs :src1_abs ,src1-abs
                      :update_execute_mask ,update-exec :update_pred ,update-pred
                      :write_mask ,write-mask :omod ,omod :alu_inst ,inst
                      :bank_swizzle ,bank-swizzle :dst_gpr ,dst-gpr :dst_rel ,dst-rel
                      :dst_elem ,dst-elem :clamp ,clamp)))

(defmacro r700-enc-alu-op3 (inst dst-gpr dst-elem src0-sel src0-chan src1-sel src1-chan
                            src2-sel src2-chan &key
                            (src0-rel 0) (src1-rel 0) (src2-rel 0)
                            (src0-neg 0) (src1-neg 0) (src2-neg 0)
                            (index-mode 0) (pred-sel 0) (last 1)
                            (bank-swizzle 0) (dst-rel 0) (clamp 0))
  "Return (values w0 w1) for an ALU OP3 instruction pair."
  `(values (r700-word alu_word0 :src0_sel ,src0-sel :src0_rel ,src0-rel :src0_chan ,src0-chan
                      :src0_neg ,src0-neg :src1_sel ,src1-sel :src1_rel ,src1-rel
                      :src1_chan ,src1-chan :src1_neg ,src1-neg
                      :index_mode ,index-mode :pred_sel ,pred-sel :last ,last)
           (r700-word alu_word1_op3 :src2_sel ,src2-sel :src2_rel ,src2-rel :src2_chan ,src2-chan
                      :src2_neg ,src2-neg :alu_inst ,inst :bank_swizzle ,bank-swizzle
                      :dst_gpr ,dst-gpr :dst_rel ,dst-rel :dst_elem ,dst-elem :clamp ,clamp)))

;;; ---- direct program-store writers (no multiple-values, directly C99-lowerable) ------------------

(defmacro r700-put-cf (st qidx addr cf-inst &key (pop-count 0) (cf-const 0) (cond 0) (count 0)
                       (call-count 0) (end-of-program 0) (valid-pixel-mode 0)
                       (whole-quad-mode 0) (barrier 1))
  `(r700-prog-put64 ,st ,qidx
                    (r700-word cf_word0 :addr ,addr)
                    (r700-word cf_word1 :pop_count ,pop-count :cf_const ,cf-const :cond ,cond
                               :count (logand ,count 7) :call_count ,call-count :count_3 (ash ,count -3)
                               :end_of_program ,end-of-program :valid_pixel_mode ,valid-pixel-mode
                               :cf_inst ,cf-inst :whole_quad_mode ,whole-quad-mode :barrier ,barrier)))

(defmacro r700-put-cf-alu (st qidx addr count &key (cf-inst ''cf_inst_alu)
                           (kcache-bank0 0) (kcache-mode0 0) (kcache-addr0 0)
                           (kcache-bank1 0) (kcache-mode1 0) (kcache-addr1 0)
                           (alt-const 0) (whole-quad-mode 0) (barrier 1))
  `(r700-prog-put64 ,st ,qidx
                    (r700-word cf_alu_word0 :addr ,addr :kcache_bank0 ,kcache-bank0
                               :kcache_bank1 ,kcache-bank1 :kcache_mode0 ,kcache-mode0)
                    (r700-word cf_alu_word1 :kcache_mode1 ,kcache-mode1 :kcache_addr0 ,kcache-addr0
                               :kcache_addr1 ,kcache-addr1 :count ,count :alt_const ,alt-const
                               :cf_inst ,cf-inst :whole_quad_mode ,whole-quad-mode :barrier ,barrier)))

(defmacro r700-put-export (st qidx array-base type rw-gpr &key (cf-inst ''cf_inst_export_done)
                           (rw-rel 0) (index-gpr 0) (elem-size 0)
                           (sel-x 0) (sel-y 1) (sel-z 2) (sel-w 3)
                           (burst-count 0) (end-of-program 0) (valid-pixel-mode 0)
                           (whole-quad-mode 0) (barrier 1))
  `(r700-prog-put64 ,st ,qidx
                    (r700-word cf_alloc_export_word0 :array_base ,array-base :type ,type
                               :rw_gpr ,rw-gpr :rw_rel ,rw-rel :index_gpr ,index-gpr :elem_size ,elem-size)
                    (logior (r700-word cf_alloc_export_word1_swiz :sel_x ,sel-x :sel_y ,sel-y
                                       :sel_z ,sel-z :sel_w ,sel-w)
                            (r700-word cf_alloc_export_word1 :burst_count ,burst-count
                                       :end_of_program ,end-of-program :valid_pixel_mode ,valid-pixel-mode
                                       :cf_inst ,cf-inst :whole_quad_mode ,whole-quad-mode :barrier ,barrier))))

(defmacro r700-put-mem-export (st qidx array-base type rw-gpr cf-inst &key (rw-rel 0) (index-gpr 0)
                               (elem-size 3) (array-size 15) (comp-mask 15)
                               (burst-count 0) (end-of-program 0) (valid-pixel-mode 0)
                               (whole-quad-mode 0) (barrier 1))
  `(r700-prog-put64 ,st ,qidx
                    (r700-word cf_alloc_export_word0 :array_base ,array-base :type ,type
                               :rw_gpr ,rw-gpr :rw_rel ,rw-rel :index_gpr ,index-gpr :elem_size ,elem-size)
                    (logior (r700-word cf_alloc_export_word1_buf :array_size ,array-size :comp_mask ,comp-mask)
                            (r700-word cf_alloc_export_word1 :burst_count ,burst-count
                                       :end_of_program ,end-of-program :valid_pixel_mode ,valid-pixel-mode
                                       :cf_inst ,cf-inst :whole_quad_mode ,whole-quad-mode :barrier ,barrier))))

(defmacro r700-put-alu-op2 (st qidx inst dst-gpr dst-elem src0-sel src0-chan &key
                            (src1-sel 0) (src1-chan 0)
                            (src0-rel 0) (src1-rel 0) (src0-neg 0) (src1-neg 0)
                            (src0-abs 0) (src1-abs 0)
                            (index-mode 0) (pred-sel 0) (last 1)
                            (update-exec 0) (update-pred 0) (write-mask 1)
                            (omod 0) (bank-swizzle 0) (dst-rel 0) (clamp 0))
  `(r700-prog-put64 ,st ,qidx
                    (r700-word alu_word0 :src0_sel ,src0-sel :src0_rel ,src0-rel :src0_chan ,src0-chan
                               :src0_neg ,src0-neg :src1_sel ,src1-sel :src1_rel ,src1-rel
                               :src1_chan ,src1-chan :src1_neg ,src1-neg
                               :index_mode ,index-mode :pred_sel ,pred-sel :last ,last)
                    (r700-word alu_word1_op2_v2 :src0_abs ,src0-abs :src1_abs ,src1-abs
                               :update_execute_mask ,update-exec :update_pred ,update-pred
                               :write_mask ,write-mask :omod ,omod :alu_inst ,inst
                               :bank_swizzle ,bank-swizzle :dst_gpr ,dst-gpr :dst_rel ,dst-rel
                               :dst_elem ,dst-elem :clamp ,clamp)))

(defmacro r700-put-alu-op3 (st qidx inst dst-gpr dst-elem src0-sel src0-chan src1-sel src1-chan
                            src2-sel src2-chan &key
                            (src0-rel 0) (src1-rel 0) (src2-rel 0)
                            (src0-neg 0) (src1-neg 0) (src2-neg 0)
                            (index-mode 0) (pred-sel 0) (last 1)
                            (bank-swizzle 0) (dst-rel 0) (clamp 0))
  `(r700-prog-put64 ,st ,qidx
                    (r700-word alu_word0 :src0_sel ,src0-sel :src0_rel ,src0-rel :src0_chan ,src0-chan
                               :src0_neg ,src0-neg :src1_sel ,src1-sel :src1_rel ,src1-rel
                               :src1_chan ,src1-chan :src1_neg ,src1-neg
                               :index_mode ,index-mode :pred_sel ,pred-sel :last ,last)
                    (r700-word alu_word1_op3 :src2_sel ,src2-sel :src2_rel ,src2-rel :src2_chan ,src2-chan
                               :src2_neg ,src2-neg :alu_inst ,inst :bank_swizzle ,bank-swizzle
                               :dst_gpr ,dst-gpr :dst_rel ,dst-rel :dst_elem ,dst-elem :clamp ,clamp)))

(defmacro r700-put-vtx-fetch (st qidx buf-id src-gpr dst-gpr data-format &key
                              (vtx-inst ''vtx_inst_fetch) (fetch-type 0) (src-rel 0) (src-sel-x 0)
                              (dst-rel 0) (dst-sel-x 0) (dst-sel-y 1) (dst-sel-z 2) (dst-sel-w 3)
                              (use-const-fields 0) (num-format 0) (format-comp 0)
                              (offset 0) (endian-swap 0) (const-buf-no-stride 0))
  `(r700-prog-put128 ,st ,qidx
                     (r700-word vtx_word0 :vtx_inst ,vtx-inst :fetch_type ,fetch-type :buffer_id ,buf-id
                                :src_gpr ,src-gpr :src_rel ,src-rel :src_sel_x ,src-sel-x)
                     (r700-word vtx_word1_gpr :dst_gpr ,dst-gpr :dst_rel ,dst-rel
                                :dst_sel_x ,dst-sel-x :dst_sel_y ,dst-sel-y
                                :dst_sel_z ,dst-sel-z :dst_sel_w ,dst-sel-w
                                :use_const_fields ,use-const-fields :data_format ,data-format
                                :num_format_all ,num-format :format_comp_all ,format-comp)
                     (r700-word vtx_word2 :offset ,offset :endian_swap ,endian-swap
                                :const_buf_no_stride ,const-buf-no-stride)
                     0))

(defmacro r700-put-tex (st qidx tex-inst resource-id src-gpr dst-gpr &key
                        (src-rel 0) (dst-rel 0) (lod-bias 0)
                        (dst-sel-x 0) (dst-sel-y 1) (dst-sel-z 2) (dst-sel-w 3)
                        (coord-x 1) (coord-y 1) (coord-z 1) (coord-w 1)
                        (sampler-id 0) (src-sel-x 0) (src-sel-y 1) (src-sel-z 2) (src-sel-w 3))
  `(r700-prog-put128 ,st ,qidx
                     (r700-word tex_word0 :tex_inst ,tex-inst :resource_id ,resource-id
                                :src_gpr ,src-gpr :src_rel ,src-rel)
                     (r700-word tex_word1 :dst_gpr ,dst-gpr :dst_rel ,dst-rel
                                :dst_sel_x ,dst-sel-x :dst_sel_y ,dst-sel-y
                                :dst_sel_z ,dst-sel-z :dst_sel_w ,dst-sel-w
                                :lod_bias ,lod-bias
                                :coord_type_x ,coord-x :coord_type_y ,coord-y
                                :coord_type_z ,coord-z :coord_type_w ,coord-w)
                     (r700-word tex_word2 :sampler_id ,sampler-id
                                :src_sel_x ,src-sel-x :src_sel_y ,src-sel-y
                                :src_sel_z ,src-sel-z :src_sel_w ,src-sel-w)
                     0))
