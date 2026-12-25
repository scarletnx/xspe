;;;; cost.lisp - what each VAX instruction costs on each model: its class's cycles, the host's prices from them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A VAX model's cost is its cycles (docs/cost.md: a host whose timing
;;;; is known needs no generic model), as the SuperH's are. The maintainer
;;;; chose per-model costs of the VAX's own, so that its prices do not rest
;;;; on core's generic CPU model.
;;;;
;;;; The facts. No timing table of the four CPUs was at hand, so every
;;;; number here is an estimate *(unverified)*, of the right order and no
;;;; more:
;;;;
;;;;   - the VAX-11/780's cycles of each class of instruction (200 ns
;;;;     microcycles, register operands): from memory of the averages per
;;;;     instruction group that [EMER84] measured on the 780, whose mean is
;;;;     about 10 cycles an instruction;
;;;;   - the other models' cycles: the 780's times the model's :cycle-factor
;;;;     (a percentage, model/<name>.lisp), the ratio of its clock to its
;;;;     speed in VAX units of performance (VUP, the 780 = 1) against the
;;;;     780's 5 MHz, from memory of DEC's ratings: MicroVAX II 5 MHz and
;;;;     about 0.9 VUP, VAX 8600 12.5 MHz and about 4.2 VUP, NVAX about 83
;;;;     MHz and about 30 VUP *(unverified)*. A pipelined CPU gains more on
;;;;     simple instructions than on long ones; one factor a model does not
;;;;     say so.
;;;;
;;;; A memory operand's specifier adds cycles the class does not count, and
;;;; the string and decimal instructions take more per byte or digit: these
;;;; extras are named ((:per-specifier n) (:per-byte n) (:per-digit n)),
;;;; not added, as the SuperH's taken branches are.
;;;;
;;;; Gap (named): a table per instruction and specifier mode for each model
;;;; from DEC's timing documents, measured, is the next step.
;;;;
;;;; vax-insn-cost still gives core's generic CPU model's entry for a body
;;;; (cost-sem-entry), for comparison with the other hosts.
;;;;
;;;; [EMER84] Joel S. Emer and Douglas W. Clark, "A Characterization of
;;;; Processor Performance in the VAX-11/780", Proceedings of the 11th
;;;; International Symposium on Computer Architecture (ISCA), 1984,
;;;; pp. 301-310, doi:10.1145/800015.808199 *(unverified: the numbers used
;;;; are from memory of it)*.

(in-package :isa.vax)

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; (class cycles-on-the-780 extras)
  (defparameter *vax-class-cycles*
    '((:simple 2 ((:per-specifier 1)))
      (:branch 3 ())
      (:field 6 ((:per-specifier 1)))
      (:mul 15 ((:per-specifier 1)))
      (:div 40 ((:per-specifier 1)))
      (:call 40 ())
      (:queue 15 ())
      (:system 25 ())
      (:float 10 ((:per-specifier 1)))
      (:float-mul 15 ((:per-specifier 1)))
      (:float-div 30 ((:per-specifier 1)))
      (:float-h 60 ((:per-specifier 1)))
      (:string 20 ((:per-byte 4)))
      (:decimal 50 ((:per-digit 10))))
    "the VAX-11/780's cycles of each class (header: estimates, unverified)")

  (defparameter *vax-class-names*
    '((:branch brb brw bneq beql bgtr bleq bgeq blss bgtru blequ bvc bvs bcc blssu bsbb bsbw
       jmp jsb rsb bbs bbc bbss bbcs bbsc bbcc bbssi bbcci blbs blbc acbb acbw acbl
       aoblss aobleq sobgeq sobgtr caseb casew casel)
      (:field ffs ffc cmpv cmpzv extv extzv insv)
      (:mul mulb2 mulb3 mulw2 mulw3 mull2 mull3 emul)
      (:div divb2 divb3 divw2 divw3 divl2 divl3 ediv)
      (:call calls callg ret pushr popr)
      (:queue insque remque insqhi insqti remqhi remqti)
      (:system rei chmk chme chms chmu ldpctx svpctx mtpr mfpr prober probew bpt halt xfc
       bugl bugw index)
      (:string movc3 movc5 cmpc3 cmpc5 locc skpc scanc spanc matchc movtc movtuc crc)
      (:decimal addp4 addp6 subp4 subp6 mulp divp movp cmpp3 cmpp4 cvtlp cvtpl ashp cvtps
       cvtsp cvtpt cvttp editpc))
    "the instructions of each class but :simple and the floating ones")

  (defun vax-insn-class (name)
    "the class of instruction NAME (*vax-class-cycles*)"
    (let ((e (or (vax-encoding-entry name) (error "no VAX instruction ~S" name)))
          (s (string-downcase (symbol-name name))))
      (or (car (find-if (lambda (row) (member name (cdr row) :test #'string= :key #'symbol-name))
                        *vax-class-names*))
          ;; binutils' operand string: access and type letters in pairs
          (let ((types (loop for i from 1 below (length (fourth e)) by 2 collect (char (fourth e) i))))
            (cond ((member #\h types) :float-h)
                  ((notany (lambda (c) (find c "fdg")) types) :simple)
                  ((or (search "mul" s) (search "emod" s) (search "poly" s)) :float-mul)
                  ((search "div" s) :float-div)
                  (t :float))))))

  (defun vax-insn-cycles (m name)
    "-> the cycles of instruction NAME on model M (a keyword) and its extras
     (header); nil when the table has no NAME"
    (when (vax-encoding-entry name)
      (let* ((row (assoc (vax-insn-class name) *vax-class-cycles*))
             (f (model-prop (vax-model-isa m) :cycle-factor)))
        (values (max 1 (round (* (second row) f) 100))
                (mapcar (lambda (x) (list (first x) (max 1 (round (* (second x) f) 100)))) (third row))))))

  (defun vax-insn-cost-units (m name)
    "the price of instruction NAME on model M: its cycles (nil when there is no NAME)"
    (values (vax-insn-cycles m name))))

(defun vax-insn-cost (m insn &optional (model 'generic-cpu))
  "-> core's generic model's entry for instruction INSN (an insn-info or its
   name) of model M (a keyword) under MODEL, and the kind it is priced as;
   nil when INSN has no semantics in M (header)"
  (let ((i (if (symbolp insn)
               (find insn (isa-insn-list (vax-model-isa m)) :key #'insn-name)
               insn)))
    (when (and i (insn-body i))
      (cost-sem-entry (insn-body i) model nil i))))

;; GCC-derived fallback cost models from gcc/config/vax/vax.cc and vax.md
;; [GCC16] *(unverified)*, registered with :default nil and :priority :gcc so
;; VAX's own per-model *VAX-CLASS-CYCLES* / VAX-INSN-COST-UNITS keeps priority.
(defmacro define-vax-gcc-models (&body specs)
  `(progn
     ,@(loop for (name cpu doc . kw) in specs
             collect
             (destructuring-bind (&key (alu 2) (sh 4) (br 3) (ld 4) (st 4) (mul 15) (div 40)
                                       (fa 10) (fm 15) (fd32 30) (fd64 44) feat)
                 kw
               `(defarchcost ,name :isa :vax :default nil :src :gcc-rtx
                  :doc ,(format nil "~A derived from GCC gcc/config/vax/vax.cc [GCC16] *(unverified)*" doc)
                  :props (:source :gcc :priority :gcc :gcc-backend "vax"
                          :gcc-cpu ,cpu :gcc-tune ,cpu :arch "vax"
                          :issue-width 1 :in-order t :load-use-latency ,ld :mispredict ,(+ br 2)
                          :gpr-regs 16 :cpu-features ,feat :features ,feat)
                  :rows
                  (((:alu :carry :setcc) ,alu ,alu "ALU")
                   ((:shift :bitmanip) ,sh ,sh "ALU")
                   (:select ,(+ alu 2) ,(+ alu 2) 2 "ALU" :gcc-est)
                   ((:bitcnt :bitdeposit) ,(+ sh 2) ,(+ sh 2) "ALU")
                   (:mul ,mul ,mul "ALU") (:mulh ,(+ mul 4) ,(+ mul 4) "ALU")
                   (:div32 ,div ,div "ALU") (:div64 ,(+ div 12) ,(+ div 12) "ALU")
                   (:branch ,br ,br "ALU") (:load ,ld ,ld "MEM") (:store ,st ,st "MEM")
                   (:atomic ,(+ ld 8) ,(+ ld 8) "MEM") (:fence ,(+ ld 4) ,(+ ld 4) "MEM" :gcc-est)
                   (:pause 4 4 "ALU") (:timestamp 12 12 "ALU") (:crc 20 20 4 "ALU")
                   (:libm ,(* 3 fd32) ,(* 3 fd32) 24 "FPU" :gcc-est)
                   ((:fadd :fround :fcmp :fcvt :cvt-i2f :cvt-f2i) ,fa ,fa "FPU")
                   (:fminmax ,(+ fa 2) ,(+ fa 2) 2 "FPU" :gcc-est)
                   (:fmul ,fm ,fm "FPU") (:fma ,(+ fa fm) ,(+ fa fm) 2 "FPU" :gcc-est)
                   (:fdiv32 ,fd32 ,fd32 "FPU") (:fdiv64 ,fd64 ,fd64 "FPU")
                   (:frcp ,fd32 ,fd32 "FPU" :gcc-est)
                   (:fsqrt32 ,(+ fd32 10) ,(+ fd32 10) "FPU" :gcc-est)
                   (:fsqrt64 ,(+ fd64 16) ,(+ fd64 16) "FPU" :gcc-est)
                   ((:mov-f2i :mov-i2f) ,alu ,alu "ALU")))))))

(define-vax-gcc-models
  (vax-780-gcc "vax-780" "DEC VAX-11/780 microcoded 32-bit CISC"
   :alu 2 :sh 4 :br 3 :ld 4 :st 4 :mul 15 :div 40 :fa 10 :fm 15 :fd32 30 :fd64 44
   :feat ("vax" "f-float" "d-float" "g-float" "h-float" "decimal" "string"))
  (vax-microvax2-gcc "microvax2" "DEC MicroVAX II (78032 + 78132 FPU) VLSI CISC"
   :alu 2 :sh 4 :br 3 :ld 4 :st 4 :mul 17 :div 44 :fa 11 :fm 17 :fd32 33 :fd64 48
   :feat ("vax" "f-float" "d-float" "g-float" "movc"))
  (vax-8600-gcc "vax-8600" "DEC VAX 8600 pipelined ECL CISC"
   :alu 1 :sh 2 :br 2 :ld 2 :st 2 :mul 9 :div 24 :fa 6 :fm 9 :fd32 18 :fd64 26
   :feat ("vax" "f-float" "d-float" "g-float" "h-float" "decimal" "string"))
  (vax-nvax-gcc "nvax" "DEC NVAX superpipelined CMOS VAX"
   :alu 1 :sh 2 :br 2 :ld 2 :st 1 :mul 8 :div 22 :fa 4 :fm 6 :fd32 16 :fd64 24
   :feat ("vax" "f-float" "d-float" "g-float" "string")))
