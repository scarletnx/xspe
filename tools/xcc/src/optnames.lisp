;;;; optnames.lisp - the names of the options that xcc takes without effect
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The names alone of [GCC16-OPTIONS], [CLANG-CLREF] and [CLANG-DIAGREF], and of the older manuals that
;;;; [GCC-OLDOPTS] lists, without their "-f", "-m" and "-W". A name that ends in '=' or '-' takes the rest as its
;;;; argument. Each has its negative (-fno-, -mno-, -Wno-). An option that changes the program, its ABI or a promise
;;;; of safety is not here: it is in optab.lisp, with its class and its reason.

(in-package :xcc)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *quiet-f*
    (words "Note: Only PIC PIE aapcs-bitfield-load aapcs-bitfield-width aarch64-jump-table-hardening abi-compat-version=
access-control ada-spec-parent= addrsig aggressive-function-elimination aggressive-loop-optimizations
align-commons align-functions align-functions= align-jumps align-jumps= align-labels align-labels= align-loops
align-loops= aligned-allocation aligned-new= all-intrinsics alloc-token-max= allocation-dce
allow-editor-placeholders allow-leading-underscore allow-parameterless-variadic-functions
allow-runtime-check-skip-hot-cutoff= allow-single-precision allow-store-data-races allow-unsupported
alt-external-templates altivec altivec-src-compat= analyzer analyzer-assume-nothrow analyzer-call-summaries
analyzer-checker= analyzer-debug-text-art analyzer-feasibility analyzer-fine-grained
analyzer-show-duplicate-count analyzer-show-events-in-system-headers analyzer-state-merge analyzer-state-purge
analyzer-suppress-followups analyzer-transitivity analyzer-undo-inlining analyzer-verbose-edges
analyzer-verbose-state-changes analyzer-verbosity= android-pad-segment ansi-escape-codes apinotes
apinotes-modules apinotes-swift-version= apple-link-rtlib application-extension approx-func argument-alias
argument-noalias argument-noalias-anything argument-noalias-global asan-shadow-offset= asm asm-blocks
associative-math assume-nothrow-exception-dtor assume-sane-operator-new assume-sane-operators-new-delete
assume-unique-vtables assumptions async-exceptions asynchronous-unwind-tables atomic-fine-grained-memory
atomic-ignore-denormal-mode atomic-remote-memory auto-import auto-inc-dec auto-profile auto-profile-accurate
auto-profile-inlining auto-profile= autolink automatic backtrace basic-block-address-map basic-block-sections=
binutils-version= bit-tests blas-matmul-limit= bootclasspath= borland-extensions bounds-check bpf-no-enum-reloc
bracket-depth= branch-count-reg branch-probabilities branch-target-load-optimize branch-target-load-optimize2
btr-bb-exclusive build-session-file= build-session-timestamp= building-libgcc building-libgfortran
building-libphobos-tests builtin builtin- c++-abi= c++-static-destructors c++-static-destructors= caller-saves
canon-prefix-map canonical-system-headers caret-diagnostics caret-diagnostics-max-lines= cf-runtime-abi=
check-array-temporaries strict-overflow checking check-data-deps check-new check= checking= chkp-check-incomplete-type chkp-check-read
chkp-check-write chkp-first-field-has-own-bounds chkp-flexible-struct-trailing-arrays chkp-instrument-calls
chkp-instrument-marked-only chkp-narrow-bounds chkp-narrow-to-innermost-array chkp-optimize chkp-store-bounds
chkp-treat-zero-dynamic-size-as-infinite chkp-use-fast-string-functions chkp-use-nochk-string-functions
chkp-use-static-bounds chkp-use-static-const-bounds chkp-use-wrappers chkp-zero-input-bounds-for-main clangir
clangir-analysis-warnings= clangir-call-conv-lowering classpath= code-hoisting codegen-data-generate
codegen-data-generate= codegen-data-use codegen-data-use= color-diagnostics combine-stack-adjustments
comment-block-commands= common compare-debug compare-debug-second compare-elim compile-resource=
complete-member-pointers complex-arithmetic= concepts concepts-diagnostics-depth= cond-mismatch conserve-space
conserve-stack const-strings constant-array-class= constant-cfstrings constant-dictionary-class=
constant-double-number-class= constant-float-number-class= constant-integer-number-class=
constant-nsarray-literals constant-nsdictionary-literals constant-nsnumber-literals constant-string-class=
constexpr-backtrace-limit= constexpr-cache-depth= constexpr-depth= constexpr-loop-limit= constexpr-ops-limit=
constexpr-steps= contract-checks-outlined contract-disable-optimized-checks contract-evaluation-semantic=
contracts contracts-client-check= contracts-conservative-ipa contracts-definition-check= convergent-functions
copyprof copyprof-static-size-threshold coro-aligned-allocation coroutines coverage-compilation-dir=
coverage-prefix-map= cprop-registers crash-diagnostics crash-diagnostics-dir= crash-diagnostics-tar=
crash-diagnostics= cray-pointer crossjumping cse-follow-jumps cse-skip-blocks cuda-approx-transcendentals
cuda-flush-denormals-to-zero cuda-rdc cuda-short-ptr cx-fortran-rules cx-limited-range cx-method cxx-exceptions
cxx-modules data-sections dbg-cnt-list dbg-cnt= dce debug-compilation-dir debug-compilation-dir= debug-cpp
debug-default-version= debug-info-for-profiling debug-macro debug-pass-arguments debug-pass-structure
debug-prefix-map= debug-ranges-base-address debug-record-sysroot debug-types-section declspec default-inline
defer-pop defer-ts define-target-os-macros defined-pointer-subtraction delayed-branch delayed-template-parsing
delete-dead-exceptions delete-null-pointer-checks dep-fusion depfile-entry= deps-file= deps-format= deps-target=
depscan-log-path devirtualize devirtualize-at-ltrans devirtualize-speculatively diagnostics-absolute-paths
diagnostics-add-output= diagnostics-all-candidates diagnostics-column-origin= diagnostics-column-unit=
diagnostics-escape-format= diagnostics-fixit-info diagnostics-format= diagnostics-generate-patch
diagnostics-hotness-threshold= diagnostics-json-formatting diagnostics-minimum-margin-width=
diagnostics-misexpect-tolerance= diagnostics-parseable-fixits diagnostics-path-format= diagnostics-plain-output
diagnostics-print-source-range-info diagnostics-set-output= diagnostics-show-caret diagnostics-show-category=
diagnostics-show-context diagnostics-show-cwe diagnostics-show-event-links diagnostics-show-highlight-colors
diagnostics-show-hotness diagnostics-show-inlining-chain diagnostics-show-labels diagnostics-show-line-numbers
diagnostics-show-location= diagnostics-show-nesting diagnostics-show-nesting-levels
diagnostics-show-nesting-locations diagnostics-show-note-include-stack diagnostics-show-option
diagnostics-show-path-depths diagnostics-show-rules diagnostics-show-template-tree diagnostics-text-art-charset=
diagnostics-urls= digraphs direct-access-external-data disable- disable-block-signature-string
discard-value-names dollar-ok dollars-in-identifiers double-square-bracket-attributes driver-only dse dump-
dump-go-spec= dwarf-directory-asm dwarf-exceptions dwarf2-cfi-asm dx-rootsignature-define=
dx-rootsignature-version= dx-semantic-signature-packing-mode dynamic-debugging early-inlining elide-constructors
elide-type eliminate-dwarf2-dups eliminate-unused-debug-symbols eliminate-unused-debug-types embed-bitcode
embed-bitcode-marker embed-bitcode= embed-offload-object= emit-all-decls emit-class-debug-always
emit-compact-unwind-non-canonical emit-dwarf-unwind= emit-struct-debug-baseonly emit-struct-debug-detailed=
emit-struct-debug-reduced emscripten-exceptions emulated-tls enable- enable-matrix enable-new-pm-codegen
encoding= enforce-eh-specs error-limit= escaping-block-tail-calls expensive-optimizations
experimental-allow-pointer-field-protection-attr experimental-call-graph-section experimental-isel
experimental-late-parse-attributes experimental-library experimental-loop-fusion
experimental-modules-reduced-bmi experimental-new-constant-interpreter experimental-openacc-macro-override
experimental-pointer-field-protection-abi experimental-pointer-field-protection-tagged
experimental-sanitize-metadata-ignorelist= experimental-sanitize-metadata= experimental-strict-floating-point
ext-dce ext-numeric-literals extdirs= extend-arguments= extend-variable-liveness extend-variable-liveness=
extended-identifiers external-blas external-templates f2c fast-math fat-lto-objects file-compilation-dir=
file-reproducible fine-grained-bitfield-accesses finite-loops finite-math-only fix-and-continue fixed-point
float-store fold-mem-offsets fold-simple-inlines for-scope force-addr force-check-cxx20-modules-input-files
force-dwarf-frame force-emit-vtables force-enable-int128 force-mem forward-propagate fp-int-builtin-inexact
fpe-trap= free-line-length- friend-injection frontend-optimize fuchsia-api-level= function-cse function-sections
fuse-ops-with-volatile-access gcse gcse-after-reload gcse-las gcse-lm gcse-sm gimple global-isel gnat-encodings=
gnu-inline-asm gnu-keywords gnu-linker gnu-runtime gnu-unique gnuc-version= gpu-allow-device-init
gpu-approx-transcendentals gpu-default-stream= gpu-defer-diag gpu-exclude-wrong-side-overloads
gpu-flush-denormals-to-zero gpu-inline-threshold= gpu-rdc gpu-sanitize graphite graphite-identity
guess-branch-probability guiding-decls handle-signatures hardcfr-check-exceptions hardcfr-check-noreturn-calls=
hardcfr-check-returning-calls hardcfr-skip-leaf heinous-gnu-extensions hip-dump-offload-linker-script
hip-emit-relocatable hip-fp32-correctly-rounded-divide-sqrt hip-kernel-arg-name hip-new-launch-api
hlsl-strict-availability hlx-vector-stack-limit hoist-adjacent-loads honor-infinites honor-infinities honor-nans
honor-std ident if-conversion if-conversion2 ignore-exceptions ilelist immediate-escalation implement-inlines
implicit-constexpr implicit-inline-templates implicit-module-maps implicit-modules
implicit-modules-lock-timeout= implicit-modules-validation-key implicit-templates incremental-extensions
indirect-data indirect-inlining indirect-virtual-calls inhibit-size-directive init-character= init-integer=
init-local-zero init-logical= init-priority init-real= inline inline-atomics inline-functions
inline-functions-called-once inline-hint-functions inline-limit- inline-limit= inline-max-stacksize=
inline-small-functions inline-stringops inline-stringops= instrument-functions-exclude-file-list=
instrument-functions-exclude-function-list= integer-4-integer-8 integrated-as integrated-cc1
integrated-objemitter ipa-bit-cp ipa-cp ipa-cp-alignment ipa-cp-clone ipa-icf ipa-icf-functions
ipa-icf-variables ipa-matrix-reorg ipa-modref ipa-profile ipa-pta ipa-pure-const ipa-ra ipa-reference
ipa-reference-addressable ipa-reorder-for-locality ipa-sra ipa-stack-alignment ipa-strict-aliasing
ipa-struct-reorg ipa-vrp ira-algorithm= ira-hoist-pressure ira-loop-pressure ira-region= ira-share-save-slots
ira-share-spill-slots ira-verbose= isolate-erroneous-paths-attribute isolate-erroneous-paths-dereference
ivar-visibility= ivopts jmc jump-tables keep-gc-roots-live keep-inline-functions
keep-persistent-storage-variables keep-static-consts keep-static-functions keep-system-includes knr-functions
lang-info-include-translate lang-info-include-translate-not lang-info-module-cmi large-source-files
late-combine-instructions lax-vector-conversions lax-vector-conversions= lifetime-dse lifetime-dse=
lifetime-safety-c limit-debug-info limit-function-alignment limited-precision= link-libatomic live-patching
live-patching= live-range-shrinkage local-ivars loop-block loop-flatten loop-interchange loop-nest-optimize
loop-optimize loop-parallelize-all loop-strip-mine loop-unroll-and-jam lra-remat lto lto-compression-level=
lto-incremental-cache-size= lto-incremental= lto-jobs= lto-odr-type-merging lto-partitions= lto-report
lto-report-wpa lto-toplevel-asm-heuristics macro-backtrace-limit= malloc-dce math-errno matrix-memory-layout=
max-array-constructor= max-errors= max-identifier-length max-include-depth= max-stack-var-size=
max-subrecord-length= max-tokens= max-type-align max-type-align= mem-report mem-report-wpa memory-profile-use=
merge-all-constants merge-constants merge-debug-strings message-length= min-function-alignment=
minimize-whitespace module-file-deps module-file-deps= module-file= module-header module-header=
module-implementation-of module-implicit-inline module-lazy module-local-hints module-map-file= module-mapper=
module-maps module-name= module-only module-output module-output= module-private
modulemap-allow-subdirectory-search modules modules-cache-path= modules-decluse
modules-disable-diagnostic-validation modules-driver modules-embed-all-files modules-force-validate-user-headers
modules-ignore-macro= modules-ignore-search-path modules-prune-after= modules-prune-interval=
modules-reduced-bmi modules-search-all modules-strict-decluse modules-user-build-path
modules-validate-directory-dependencies modules-validate-input-files-content
modules-validate-once-per-build-session modules-validate-system-headers modules-validate-textual-header-includes
modulo-sched modulo-sched-allow-regmoves move-all-movables move-loop-invariants move-loop-stores
ms-anonymous-structs ms-compatibility ms-define-stdc ms-extensions multiflags ms-hotpatch ms-memptr-rep=
ms-omit-default-lib ms-runtime-lib= ms-secure-hotpatch-functions-file= ms-secure-hotpatch-functions-list=
ms-tls-guards multilib-flag named-loops nested-functions new-alignment= new-infallible new-inheriting-ctors
new-ra new-ttp-matching next-runtime nil-receivers nonansi-builtins nothrow-opt objc-abi-version=
objc-arc-exceptions objc-avoid-heapify-local-blocks objc-call-cxx-cdtors objc-constant-literals
objc-convert-messages-to-runtime-calls objc-direct-dispatch objc-direct-precondition-thunk
objc-disable-direct-methods-for-testing objc-encode-cxx-class-template-spec objc-exceptions
objc-infer-related-result-type objc-legacy-dispatch objc-link-runtime objc-msgsend-class-selector-stubs
objc-msgsend-selector-stubs objc-nilcheck objc-nonfragile-abi objc-nonfragile-abi-version= objc-runtime=
objc-sender-dependent-dispatch objc-std= objc-weak offload-abi= offload-implicit-host-device-templates
offload-lto offload-lto= offload-options= offload-uniform-block offload-via-llvm old-unroll-all-loops
old-unroll-loops omit-frame-pointer openacc-dim= openmp-assume-no-nested-parallelism
openmp-assume-no-thread-state openmp-assume-teams-oversubscription openmp-assume-threads-oversubscription
openmp-cuda-blocks-per-sm= openmp-cuda-mode openmp-cuda-number-of-sm= openmp-cuda-teams-reduction-recs-num=
openmp-enable-irbuilder openmp-extensions openmp-force-usm openmp-new-driver openmp-offload-mandatory
openmp-optimistic-collapse openmp-relocatable-target openmp-simd openmp-target-atomic-reduction
openmp-target-debug openmp-target-debug= openmp-target-fast openmp-target-jit openmp-target-new-runtime
openmp-target-simd-clone openmp-target-simd-clone= openmp-targets= openmp-use-tls operator-arrow-depth=
operator-names opt-info opt-info- optimization-record-file= optimization-record-passes= optimize-crc
optimize-register-move optimize-register-moves optimize-sibling-calls optimize-strlen optional-diags
output-class-dir= p pack-derived parse-all-comments partial-inlining partition-static-data-sections
pass-plugin-arg pch-base-dir-is-cwd pch-codegen pch-debuginfo pch-deps pch-instantiate-templates pch-preprocess
pch-validate-input-files-content peel-loops peephole peephole2 permitted-flt-eval-methods= pic pie
plan9-extensions plt plugin-arg- pointer-tbaa post-ipa-mem-report pre-include= pre-ipa-mem-report
prebuilt-implicit-modules prebuilt-module-path= predictive-commoning preferred-function-alignment=
prefetch-loop-arrays preprocessed preserve-as-comments pretty-templates printf-return-value proc-stat-report
proc-stat-report= profile-abs-path profile-continuous profile-correction profile-dir= profile-exclude-files=
profile-filter-files= profile-function-groups= profile-generate-cold-function-coverage
profile-generate-cold-function-coverage= profile-info-section profile-info-section= profile-instr-use
profile-instr-use= profile-list= profile-note= profile-partial-training profile-prefix-map= profile-prefix-path=
profile-remapping-file= profile-reorder-functions profile-report profile-reproducible= profile-sample-accurate
profile-sample-use profile-sample-use= profile-selected-function-group= profile-update= profile-use profile-use=
profile-values protect-parens pseudo-probe-for-profiling random-seed random-seed= range-check
range-for-ext-temps raw-string-literals real-4-real-10 real-4-real-16 real-4-real-8 real-8-real-10
real-8-real-16 real-8-real-4 reciprocal-math record-command-line record-gcc-switches record-marker= recursive
reduce-all-givs ree reflection register-global-dtors-with-atexit regmove rename-registers reorder-blocks
reorder-blocks-algorithm= reorder-blocks-and-partition reorder-functions replace-objc-classes repo report-bug
rerun-cse-after-loop rerun-loop-opt reschedule-modulo-scheduled-loops retain-comments
retain-comments-from-system-headers rtlib-add-rpath rtlib-defaultlib rtti rtti-data
safe-buffer-usage-suggestions sample-profile-use-profi sanitize-address-destructor=
sanitize-address-field-padding= sanitize-address-globals-dead-stripping sanitize-address-outline-instrumentation
sanitize-address-poison-custom-array-cookie sanitize-address-use-after-return= sanitize-address-use-after-scope
sanitize-address-use-odr-indicator sanitize-address-vcasan-lib sanitize-alloc-token-extended
sanitize-alloc-token-fast-abi sanitize-annotate-debug-info sanitize-annotate-debug-info= sanitize-blacklist
sanitize-blacklist= sanitize-cfi-canonical-jump-tables sanitize-cfi-cross-dso
sanitize-cfi-icall-experimental-normalize-integers sanitize-cfi-icall-generalize-pointers
sanitize-compilation-dir sanitize-coverage-allowlist= sanitize-coverage-ignorelist=
sanitize-coverage-stack-depth-callback-min= sanitize-debug-trap-reasons sanitize-debug-trap-reasons=
sanitize-handler-preserve-all-regs sanitize-hwaddress-abi= sanitize-hwaddress-experimental-aliasing
sanitize-ignore-for-ubsan-feature= sanitize-ignorelist sanitize-ignorelist= sanitize-kcfi-arity
sanitize-kcfi-hash= sanitize-link-c++-runtime sanitize-link-runtime sanitize-memory-param-retval
sanitize-memory-track-origins sanitize-memory-track-origins= sanitize-memory-use-after-dtor
sanitize-memtag-mode= sanitize-merge sanitize-merge= sanitize-minimal-runtime sanitize-recover sanitize-recover=
sanitize-sections= sanitize-skip-hot-cutoff= sanitize-stable-abi sanitize-stats sanitize-system-ignorelist=
sanitize-thread-atomics sanitize-thread-func-entry-exit sanitize-thread-memory-access sanitize-trap
sanitize-trap-loop sanitize-trap= sanitize-type-outline-instrumentation
sanitize-undefined-ignore-overflow-pattern= sanitize-undefined-strip-path-components=
sanitize-undefined-trap-on-error save-optimization-record save-optimization-record=
sched-critical-path-heuristic sched-dep-count-heuristic sched-group-heuristic sched-interblock
sched-last-insn-heuristic sched-pressure sched-rank-heuristic sched-spec sched-spec-insn-heuristic
sched-spec-load sched-spec-load-dangerous sched-stalled-insns sched-stalled-insns-dep sched-stalled-insns-dep=
sched-stalled-insns= sched-verbose= sched2-use-superblocks sched2-use-traces schedule-fusion schedule-insns
schedule-insns2 second-underscore section-anchors see seh-exceptions sel-sched-dump-cfg sel-sched-pipelining
sel-sched-pipelining-outer-loops sel-sched-pipelining-verbose sel-sched-reschedule-pipelined sel-sched-verbose
selective-scheduling selective-scheduling2 semantic-interposition separate-named-sections set-stack-executable
show-column show-overloads= show-skipped-includes show-source-location shrink-wrap shrink-wrap-separate
sign-zero signed-zeros simd-cost-model= sized-deallocation sjlj-exceptions skip-odr-check-in-gmf slp-vectorize
speculatively-call-stored-functions spell-checking spell-checking-limit= split-dwarf-inlining
split-ivs-in-unroller split-loops split-lto-unit split-machine-functions split-paths split-wide-types
split-wide-types-early spv-extension= spv-target-env= ssa-backprop ssa-phiopt stack-size-section
standalone-debug stats stdarg-opt store-merging strength-reduce strict-aliasing strict-bool strict-bool=
strict-enums strict-flex-arrays strict-flex-arrays= strict-modules-decluse strict-prototype strict-return
strict-vtable-pointers strong-eval-order struct-path-tbaa swift-async-fp= swift-version-independent-apinotes
sycl-device-image-split sycl-device-image-split= sycl-device-only sycl-host-only symbol-partition= sync-libcalls
system-module tabstop= temp-file template-backtrace-limit= template-depth- template-depth= temporal-profile
terminated-vtables thin-link-bitcode= thinlto-distributor= thinlto-index= this-is-variable thread-jumps
threadsafe-statics time-report time-report-details time-report-json time-report= time-trace time-trace-compress
time-trace-granularity= time-trace-verbose time-trace= toplevel-reorder tracer track-macro-expansion
track-macro-expansion= trampoline-impl= trampolines trapping-math tree-bit-ccp tree-builtin-call-dce tree-ccp
tree-ch tree-coalesce-inline-vars tree-coalesce-inlined-vars tree-coalesce-vars tree-copy-prop tree-copyrename
tree-cselim tree-dce tree-dominator-opts tree-dse tree-forwprop tree-fre tree-loop-distribute-patterns
tree-loop-distribution tree-loop-if-convert tree-loop-if-convert-stores tree-loop-im tree-loop-ivcanon
tree-loop-linear tree-loop-optimize tree-loop-vectorize tree-lrs tree-parallelize-loops= tree-partial-pre
tree-phiprop tree-pre tree-pta tree-reassoc tree-salias tree-scev-cprop tree-sink tree-slp-vectorize tree-slsr
tree-sra tree-store-ccp tree-store-copy-prop tree-switch-conversion tree-tail-merge tree-ter
tree-vect-loop-version tree-vectorize tree-vectorizer-verbose= tree-vrp trivial-auto-var-init-max-size=
trivial-auto-var-init-stop-after= unconstrained-commons uncoverride unified-lto unique-basic-block-section-names
unique-internal-linkage-names unique-section-names unique-source-file-identifier= unique-source-file-names
unit-at-a-time unreachable-traps unroll-all-loops unroll-completely-grow-size unroll-loops
unsafe-loop-optimizations unsafe-math-optimizations unswitch-loops unwind-tables use-cuid= use-cxa-atexit
use-cxa-get-exception-ptr use-init-array use-line-directives use-linker-plugin use-lipo=
validate-ast-input-files-content var-tracking var-tracking-assignments var-tracking-assignments-toggle
var-tracking-uninit variable-expansion-in-unroller veclib= vect-cost-model vect-cost-model= vectorize
verbose-asm version-loops-for-strides virtual-function-elimination visibility-dllexport=
visibility-externs-dllimport= visibility-externs-nodllstorageclass= visibility-from-dllstorageclass
visibility-global-new-delete-hidden visibility-global-new-delete= visibility-inlines-hidden
visibility-inlines-hidden-static-local-var visibility-ms-compat visibility-nodllstorageclass= vpt vtv-counts
vtv-debug wasm-exceptions weak web whole-file whole-program whole-program-vtables win-cfg-mechanism=
winx64-eh-unwind= winx64-eh-unwindv2= working-directory wpa writable-relocated-rdata
xray-always-emit-customevents xray-always-emit-typedevents xray-always-instrument= xray-attr-list=
xray-function-groups= xray-function-index xray-ignore-loops xray-instruction-threshold=
xray-instrumentation-bundle= xray-link-deps xray-modes= xray-never-instrument= xray-selected-function-group=
xray-shared zee zero-init-padding-bits= zero-initialized-in-bss zero-link zos-extensions zos-le-char-mode
zvector")
    "-f: passes, limits, the form of the messages, and languages that xcc does not compile")

  (defparameter *quiet-m*
    (words "128bit-long-double 386 486 8bit-idiv accumulate-outgoing-args address-mode= align-branch-boundary=
align-branch= align-data= align-functions= align-jumps= align-loops= align-stringops amx-avx512 amx-bf16
amx-complex amx-fp16 amx-fp8 amx-int8 amx-movrs amx-tf32 amx-tile amx-transpose apx-features=
apx-inline-asm-use-gpr32 apxf att-syntax avx10.1 avx10.1-256 avx10.1-512 avx10.2
avx256-split-unaligned-load avx256-split-unaligned-store avx5124fmaps avx5124vnniw avx512bf16 avx512bmm avx512er
avx512fp16 avx512ifma avx512pf avx512vp2intersect avxneconvert branch-cost= call-ms2sysv-xlogues cld clflush
clflushopt clzero cmpccxadd console constructor-aliases crc32 direct-extern-access dispatch-scheduler
dump-tune-features early-ldp-fusion enqcmd evex512 fancy-math-387 fentry-name= fentry-section=
fix-cortex-a53-835769 fix-cortex-a53-843419 fma4 force-drap force-indirect-call fsgsbase fused-madd gather glibc
hreset ieee-fp implicit-float incremental-linker-compatible indirect-branch-cs-prefix inline-all-stringops
inline-plt-calls inline-stringops-dynamically instrument-return= invpcid kl lam=
large-data-threshold= late-ldp-fusion low-precision-div low-precision-recip-sqrt low-precision-sqrt lwp
manual-endbr memcpy-strategy= memset-strategy= movdir64b move-max= movrs mpx mwait needed no-cygwin noexecstack
noreturn-no-callee-saved-registers omit-leaf-frame-pointer outline outline-atomics partial-vector-fp-math
pc-relative-literal-loads pc80 pcommit pconfig pentium pentiumpro pku prefer-avx128 prefer-vector-width=
prefetchi prefetchwt1 ptwrite push-args raoint recip recip= record-return relax-all relax-cmpxchg-loop scatter
sched-weight sgx sha512 skip-rax-setup sm3 sm4 sse5 stack-alignment= stack-protector-guard-offset=
stack-protector-guard-reg= stack-protector-guard-symbol= stack-protector-guard= stackrealign store-max=
strict-align stringop-strategy= stv svr3-shlib tbm threads tls-dialect= tls-direct-seg-refs
tsxldtrk tune-ctrl= uintr unroll-only-small-loops user-msr usermsr veclibabi=
verbose-cost-dump vzeroupper wbnoinvd wide-multiply widekl xop xsavec xsaveopt xsaves")
    "-m: what only tunes an x86 or AArch64 target, or only permits instructions")

  (defparameter *quiet-w*
    (words "#pragma-messages #warnings CFString-literal CL4 IndependentClass-attribute NSObject-attribute
TU-local-entity-exposure aarch64-sme-attributes abbreviated-auto-in-template-arg abi abi-tag abi= absolute-value
abstract-final-class abstract-vbase-init addr-space-convert address address-of-packed-member
address-of-temporary aggregate-return aggressive-loop-optimizations aix-compat
alias-template-in-declaration-name aliasing align-commons align-mismatch aligned-new aligned-new= all alloc-size
alloc-size-larger-than alloc-size-larger-than= alloc-zero alloca alloca-larger-than alloca-larger-than=
alloca-with-align-alignof always-inline-coroutine ambiguous-delete ambiguous-ellipsis ambiguous-macro
ambiguous-member-template ambiguous-reversed-operator amdgpu-unguarded-builtin-usage amdgpu-wait-event-mask
ampersand analyzer-allocation-size analyzer-deref-before-check analyzer-double-fclose analyzer-double-free
analyzer-exposure-through-output-file analyzer-exposure-through-uninit-copy analyzer-fd-access-mode-mismatch
analyzer-fd-double-close analyzer-fd-leak analyzer-fd-phase-mismatch analyzer-fd-type-mismatch
analyzer-fd-use-after-close analyzer-fd-use-without-check analyzer-file-leak analyzer-free-of-non-heap
analyzer-imprecise-fp-arithmetic analyzer-incompatible-plugin analyzer-infinite-loop analyzer-infinite-recursion
analyzer-jump-through-null analyzer-malloc-leak analyzer-mismatching-deallocation analyzer-null-argument
analyzer-null-dereference analyzer-out-of-bounds analyzer-overlapping-buffers analyzer-possible-null-argument
analyzer-possible-null-dereference analyzer-putenv-of-auto-var analyzer-shift-count-negative
analyzer-shift-count-overflow analyzer-stale-setjmp-buffer analyzer-symbol-too-complex
analyzer-tainted-allocation-size analyzer-tainted-array-index analyzer-tainted-assertion
analyzer-tainted-divisor analyzer-tainted-offset analyzer-tainted-size analyzer-too-complex
analyzer-undefined-behavior-strtok analyzer-unsafe-call-within-signal-handler analyzer-use-after-free
analyzer-use-of-pointer-in-stale-stack-frame analyzer-use-of-uninitialized-value analyzer-va-arg-type-mismatch
analyzer-va-list-exhausted analyzer-va-list-leak analyzer-va-list-use-after-va-end analyzer-write-to-const
analyzer-write-to-string-literal android-unversioned-fallback anon-enum-enum-conversion anonymous-pack-parens
apinotes arc arc-bridge-casts-disallowed-in-nonarc arc-maybe-repeated-use-of-weak arc-non-pod-memaccess
arc-performSelector-leaks arc-repeated-use-of-weak arc-retain-cycles arc-unsafe-retained-assign
argument-outside-range argument-undefined-behaviour arith-conversion arm-interrupt-save-fp-no-vfp-unit
arm-interrupt-vfp-clobber array-bounds array-bounds-pointer-arithmetic array-bounds= array-compare
array-compare-cxx26 array-parameter array-parameter= array-temporaries asm asm-operand-widths assign-enum
assign-intercept assume at-protocol atimport-in-framework-header atomic-access atomic-alignment
atomic-implicit-seq-cst atomic-memory-ordering atomic-properties atomic-property-with-user-defined-accessor
attribute-alias attribute-alias= attribute-packed-for-bitfield attribute-preprocessor-tokens attribute-statement
attribute-warning attributes attributes= auto-decl-extensions auto-disable-vptr-sanitizer auto-import
auto-profile auto-storage-class auto-var-id availability avr-rtlib-linking-quirks backend-plugin
backslash-newline-escape bad-function-cast bidi-chars bidi-chars= binary-literal bind-to-temporary-copy
bit-int-extension bitfield-constant-conversion bitfield-enum-conversion bitfield-width
bitwise-conditional-parentheses bitwise-instead-of-logical bitwise-op-parentheses block-capture-autoreleasing
bool-compare bool-conversion bool-conversions bool-operation bounds-safety-counted-by-elt-type-unknown-size
braced-scalar-init branch-protection bridge-cast builtin-assume-aligned-alignment builtin-declaration-mismatch
builtin-macro-redefined builtin-memcpy-chk-size builtin-requires-header c++-compat c++-hidden-decl c++-keyword
c++-unterminated-string-initialization c++0x-compat c++0x-extensions c++0x-narrowing c++11-compat
c++11-compat-deprecated-writable-strings c++11-compat-pedantic c++11-compat-reserved-user-defined-literal
c++11-extensions c++11-extra-semi c++11-inline-namespace c++11-long-long c++11-narrowing
c++11-narrowing-const-reference c++14-attribute-extensions c++14-binary-literal c++14-compat
c++14-compat-pedantic c++14-extensions c++17-attribute-extensions c++17-compat c++17-compat-mangling
c++17-compat-pedantic c++17-extensions c++1y-extensions c++1z-compat c++1z-compat-mangling c++1z-extensions
c++20-attribute-extensions c++20-compat c++20-compat-pedantic c++20-designator c++20-extensions
c++23-attribute-extensions c++23-compat c++23-extensions c++23-lambda-attributes c++26-compat c++26-extensions
c++2a-compat c++2a-compat-pedantic c++2a-extensions c++2b-extensions c++2c-compat c++2c-extensions
c++2d-extensions c++98-c++11-c++14-c++17-compat c++98-c++11-c++14-c++17-compat-pedantic c++98-c++11-c++14-compat
c++98-c++11-c++14-compat-pedantic c++98-c++11-compat c++98-c++11-compat-binary-literal
c++98-c++11-compat-pedantic c++98-compat c++98-compat-bind-to-temporary-copy c++98-compat-extra-semi
c++98-compat-local-type-template-args c++98-compat-pedantic c++98-compat-unnamed-type-template-args
c-attribute-extension c-binding-type c11-c23-compat c11-c2x-compat c11-extensions c23-c2y-compat c23-compat
c23-extensions c2x-compat c2x-extensions c2y-extensions c90-c99-compat c99-c11-compat c99-compat c99-designator
c99-extensions call-to-pure-virtual-from-ctor-dtor called-once-parameter calloc-transposed-args cannot-profile
cast-align cast-align= cast-calling-convention cast-function-type cast-function-type-mismatch
cast-function-type-strict cast-of-sel-type cast-qual cast-qual-unrelated cast-result cast-user-defined
catch-value catch-value= cfi-unchecked-callee changes-meaning char-align char-subscripts character-conversion
character-truncation chkp clang-cl-pch class-conversion class-memaccess class-varargs clobbered cmse-union-leak
co-re comma comma-subscript comment comments compare-distinct-pointer-types compare-reals complain-wrong-lang
completion-handler complex-component-init compound-token-split compound-token-split-by-macro
compound-token-split-by-space conditional-type-mismatch conditional-uninitialized conditionally-supported
config-macros constant-conversion constant-evaluated constant-logical-operand constexpr-not-const consumed
conversion conversion-extra conversion-null coro-non-aligned-allocation-function
coro-type-aware-allocation-function coroutine coroutine-missing-unhandled-exception
coroutines-unsupported-target coverage-invalid-line-number coverage-mismatch coverage-too-many-conditions
covered-switch-default cpp cstring-format-directive ctad-maybe-unsupported ctor-dtor-privacy ctu ctu-remarks
cuda-compat custom-atomic-properties cxx-attribute-extension dangling dangling-assignment
dangling-assignment-gsl dangling-capture dangling-else dangling-field dangling-gsl dangling-initializer-list
dangling-pointer dangling-pointer= dangling-reference darwin-sdk-settings date-time dealloc-in-category
debug-compression-unavailable declaration-after-statement declaration-missing-parameter-type
decls-in-multiple-modules default-const-init default-const-init-field default-const-init-field-unsafe
default-const-init-unsafe default-const-init-var default-const-init-var-unsafe defaulted-function-deleted
delayed-template-parsing-in-cxx20 delegating-ctor-cycles delete-abstract-non-virtual-dtor delete-incomplete
delete-non-abstract-non-virtual-dtor delete-non-virtual-dtor delimited-escape-sequence-extension
deprecate-lax-vec-conv-all deprecated deprecated-altivec-src-compat deprecated-anon-enum-enum-conversion
deprecated-array-compare deprecated-attributes deprecated-builtins deprecated-comma-subscript deprecated-copy
deprecated-copy-dtor deprecated-copy-with-dtor deprecated-copy-with-user-provided-copy
deprecated-copy-with-user-provided-dtor deprecated-coroutine deprecated-declarations
deprecated-declarations-switch-case deprecated-dynamic-exception-spec deprecated-enum-compare
deprecated-enum-compare-conditional deprecated-enum-enum-conversion deprecated-enum-float-conversion
deprecated-implementations deprecated-increment-bool deprecated-literal-operator
deprecated-missing-comma-variadic-parameter deprecated-module-dot-map deprecated-non-prototype
deprecated-objc-isa-usage deprecated-objc-pointer-introspection
deprecated-objc-pointer-introspection-performSelector deprecated-octal-literals deprecated-ofast
deprecated-pragma deprecated-redundant-constexpr-static-def deprecated-register deprecated-this-capture
deprecated-type deprecated-variadic-comma-omission deprecated-volatile deprecated-writable-strings
designated-init direct-ivar-access disabled-macro-expansion disabled-optimization discard-qual
discarded-array-qualifiers discarded-qualifiers distributed-object-modifiers div-by-zero division-by-zero
dll-attribute-on-redeclaration dllexport-explicit-instantiation dllexport-explicit-instantiation-decl
dllimport-static-field-def do-subscript documentation documentation-deprecated-sync documentation-html
documentation-pedantic documentation-unknown-command dollar-in-identifier-extension double-promotion dtor-name
dtor-typedef duplicate-decl-specifier duplicate-enum duplicate-header-ownership duplicate-method-arg
duplicate-method-match duplicate-protocol duplicated-branches duplicated-cond dxil-validation
dynamic-class-memaccess dynamic-exception-spec eager-load-cxx-named-modules effc++ elaborated-enum-base
elaborated-enum-class embedded-directive empty-body empty-decomposition empty-init-stmt empty-translation-unit
encode-type endif-labels enum-compare enum-compare-conditional enum-compare-switch enum-compare-typo
enum-conversion enum-enum-conversion enum-float-conversion enum-int-mismatch enum-too-large
error-implicit-function-declaration exceptions excess-initializers excessive-regsave exit-time-destructors
expansion-stmt-missing-braces expansion-to-defined experimental-header-units experimental-option
explicit-initialize-call explicit-ownership-type explicit-specialization-storage-class export-unnamed
ext-cxx-type-aware-allocators extern-c-compat extern-initializer extra extra-qualification extra-semi
extra-semi-stmt extra-tokens extractapi-misuse extraneous-template-head final-dtor-non-final-class final-macro
fixed-point-overflow flag-enum flex-array-member-not-at-end flexible-array-extensions float-conversion
float-equal float-overflow-conversion float-zero-conversion for-loop-analysis format format-contains-nul
format-diag format-extra-args format-insufficient-args format-invalid-specifier format-non-iso format-nonliteral
format-overflow format-overflow-non-kprintf format-overflow= format-pedantic format-security format-signedness
format-truncation format-truncation-non-kprintf format-truncation= format-type-confusion format-y2k
format-zero-length format= fortify-source four-char-constants frame-address frame-larger-than frame-larger-than=
framework-include-private-from-public free-labels free-nonheap-object friend-enum function-def-in-objc-container
function-effect-redeclarations function-effects function-elimination function-multiversion fuse-ld-path
future-attribute-extensions future-compat gcc-compat gcc-install-dir-libstdcxx global-constructors global-isel
global-module gnu gnu-alignof-expression gnu-anonymous-struct gnu-array-member-paren-init gnu-auto-type
gnu-binary-literal gnu-case-range gnu-complex-integer gnu-compound-literal-initializer
gnu-conditional-omitted-operand gnu-designator gnu-empty-initializer gnu-empty-struct
gnu-flexible-array-initializer gnu-flexible-array-union-member gnu-folding-constant gnu-imaginary-constant
gnu-include-next gnu-inline-cpp-without-extern gnu-label-as-value gnu-line-marker gnu-null-pointer-arithmetic
gnu-offsetof-extensions gnu-pointer-arith gnu-redeclared-enum gnu-statement-expression
gnu-statement-expression-from-macro-expansion gnu-static-float-init gnu-string-literal-operator-template
gnu-union-cast gnu-variable-sized-type-not-at-end gnu-zero-line-directive gnu-zero-variadic-macro-arguments
gpu-maybe-wrong-side groupshared-initializer hardened header-guard header-hygiene hexagon-reserved-caller-saved
higher-precision-for-complex-division hip-deprecated-builtins hip-omp-target-directives hip-only
hlsl-202y-extensions hlsl-availability hlsl-dxc-compatability hlsl-explicit-binding hlsl-extensions
hlsl-implicit-binding hsa id-clash- idiomatic-parentheses if-not-aligned ignored-attributes
ignored-availability-without-sdk-settings ignored-base-class-qualifiers ignored-gch
ignored-optimization-argument ignored-pragma-intrinsic ignored-pragma-optimize ignored-pragmas
ignored-qualifiers ignored-reference-qualifiers implicit implicit-atomic-properties
implicit-const-int-float-conversion implicit-conversion-floating-point-to-bool implicit-enum-enum-cast
implicit-exception-spec-mismatch implicit-fallthrough implicit-fallthrough-per-function implicit-fallthrough=
implicit-fixed-point-conversion implicit-float-conversion implicit-function-declaration implicit-int
implicit-int-conversion implicit-int-conversion-on-negation implicit-int-enum-cast implicit-int-float-conversion
implicit-interface implicit-overflow-behavior-conversion implicit-overflow-behavior-conversion-assignment
implicit-overflow-behavior-conversion-assignment-pedantic
implicit-overflow-behavior-conversion-function-boundary
implicit-overflow-behavior-conversion-function-boundary-pedantic implicit-overflow-behavior-conversion-pedantic
implicit-procedure implicit-retain-self implicit-void-ptr-cast implicitly-unsigned-literal import
import-implementation-partition-unit-in-interface-unit import-preprocessor-directive-pedantic inaccessible-base
include-angled-in-module-purview include-next-absolute-path include-next-outside-header
incompatible-exception-spec incompatible-function-pointer-types incompatible-function-pointer-types-strict
incompatible-library-redeclaration incompatible-ms-pragma-section incompatible-ms-struct
incompatible-pointer-types incompatible-pointer-types-discards-overflow-behavior
incompatible-pointer-types-discards-qualifiers incompatible-property-type incompatible-sysroot
incomplete-framework-module-declaration incomplete-implementation incomplete-module
incomplete-setjmp-declaration incomplete-umbrella inconsistent-dllimport
inconsistent-missing-destructor-override inconsistent-missing-override increment-bool infinite-recursion
inherited-variadic-ctor init-list-lifetime init-priority-reserved init-self initializer-overrides
injected-class-name inline inline-asm inline-namespace-reopened-noninline inline-new-delete installapi-violation
instantiation-after-specialization int-conversion int-conversions int-in-bool-context int-to-pointer-cast
int-to-void-pointer-cast integer-division integer-overflow interference-size intrinsic-shadow intrinsics-std
invalid-command-line-argument invalid-constexpr invalid-feature-combination invalid-gnu-asm-cast
invalid-iboutlet invalid-imported-macros invalid-initializer-from-system-header invalid-ios-deployment-target
invalid-memory-model invalid-no-builtin-names invalid-noreturn invalid-offsetof invalid-or-nonexistent-directory
invalid-partial-specialization invalid-pch invalid-pp-token invalid-source-encoding invalid-specialization
invalid-static-assert-message invalid-token-paste invalid-unevaluated-string invalid-utf8
invalid-version-availability jump-misses-init jump-seh-finally keyword-compat keyword-macro
knr-promoted-parameter language-extension-token large-by-value-copy larger-than larger-than- larger-than=
leading-whitespace= legacy-constant-register-binding liblto lifetime-safety lifetime-safety-all
lifetime-safety-annotation-placement lifetime-safety-annotation-verification
lifetime-safety-cross-tu-constructor-suggestions lifetime-safety-cross-tu-misplaced-lifetimebound
lifetime-safety-cross-tu-suggestions lifetime-safety-dangling-field lifetime-safety-dangling-field-moved
lifetime-safety-dangling-global lifetime-safety-dangling-global-moved lifetime-safety-inapplicable-lifetimebound
lifetime-safety-intra-tu-constructor-suggestions lifetime-safety-intra-tu-misplaced-lifetimebound
lifetime-safety-intra-tu-suggestions lifetime-safety-invalidation lifetime-safety-lifetimebound-violation
lifetime-safety-misplaced-lifetimebound lifetime-safety-noescape lifetime-safety-permissive
lifetime-safety-return-stack-addr lifetime-safety-return-stack-addr-moved lifetime-safety-strict
lifetime-safety-suggestions lifetime-safety-use-after-free lifetime-safety-use-after-scope
lifetime-safety-use-after-scope-moved lifetime-safety-validations line-truncation linker-warnings
literal-conversion literal-range literal-suffix local-type-template-args logical-not-parentheses logical-op
logical-op-parentheses long-long loop-analysis lto-type-mismatch macro-redefined main
main-attached-to-named-module main-return-type malformed-warning-check many-braces-around-scalar-init
math-errno-enabled-with-veclib mathematical-notation-identifier-extension matrix-conversion matrix-conversions
max-tokens max-unsigned-zero maybe-musttail-local-addr maybe-uninitialized memset-elt-size
memset-transposed-args memsize-comparison method-signatures microsoft microsoft-abstract microsoft-anon-tag
microsoft-cast microsoft-charize microsoft-comment-paste microsoft-const-init microsoft-cpp-macro
microsoft-default-arg-redefinition microsoft-drectve-section microsoft-empty-enum microsoft-end-of-file
microsoft-enum-forward-reference microsoft-enum-value microsoft-exception-spec microsoft-exists
microsoft-explicit-constructor-call microsoft-extra-qualification microsoft-fixed-enum microsoft-flexible-array
microsoft-goto microsoft-inaccessible-base microsoft-include microsoft-init-from-predefined
microsoft-inline-on-non-function microsoft-mutable-reference microsoft-pure-definition
microsoft-redeclare-static microsoft-sealed microsoft-string-literal-from-predefined microsoft-template
microsoft-template-shadow microsoft-union-member-reference microsoft-unqualified-friend microsoft-using-decl
microsoft-void-pseudo-dtor misexpect misleading-indentation mismatched-dealloc mismatched-new-delete
mismatched-parameter-types mismatched-return-types mismatched-special-enum mismatched-tags missing-attributes
missing-braces missing-constinit missing-declarations missing-designated-field-initializers
missing-exception-spec missing-field-initializers missing-format-attribute missing-include-dirs
missing-method-return-type missing-multilib missing-noescape missing-noreturn missing-parameter-name
missing-parameter-type missing-profile missing-prototype-for-cc missing-prototypes missing-requires
missing-selector-name missing-sysroot missing-template-arg-list-after-template-kw missing-template-keyword
missing-variable-declarations misspelled-assumption misspelled-isr mix-packoffset
mmap-deprecated-symlink-to-modular-header module-build module-conflict module-file-config-mismatch
module-file-extension module-file-mapping-mismatch module-import module-import-in-extern-c
module-include-translation module-lock module-map module-map-path-outside-directory module-validation
modules-ambiguous-internal-linkage modules-driver modules-import-nested-redundant most move ms-bitfield-padding
msvc-include msvc-not-found mudflap multi-gpu multichar multilib-not-found multiple-inheritance
multiple-move-vbase multiple-parameter-fwd-decl-lists multistatement-macros musttail-local-addr namespaces
nan-infinity-disabled narrowing nested-anon-types nested-externs new-returns-null newline-eof noderef noexcept
noexcept-type non-c-typedef-for-linkage non-gcc non-literal-null-conversion
non-modular-include-in-framework-module non-modular-include-in-module non-pod-varargs non-power-of-two-alignment
non-template-friend non-virtual-dtor nonnull nonnull-compare nonportable-cfstrings nonportable-include-path
nonportable-include-path-separator nonportable-private-apinotes-path nonportable-private-system-apinotes-path
nonportable-sycl nonportable-system-include-path nonportable-vector-initialization nontrivial-memaccess
nontrivial-memcall normalized normalized= nrvo nsconsumed-mismatch nsreturns-mismatch null-arithmetic
null-character null-conversion null-dereference null-pointer-arithmetic null-pointer-subtraction nullability
nullability-completeness nullability-completeness-on-arrays nullability-declspec nullability-extension
nullability-inferred-on-nested-type nullable-to-nonnull-conversion nvcc-compat
objc-autosynthesis-property-ivar-name-match objc-bool-constant-conversion objc-boxing objc-circular-container
objc-cocoa-api objc-designated-initializers objc-dictionary-duplicate-keys objc-duplicate-category-definition
objc-flexible-array objc-forward-class-redefinition objc-interface-ivars objc-literal-compare
objc-literal-conversion objc-macro-redefinition objc-messaging-id objc-method-access
objc-missing-property-synthesis objc-missing-super-calls objc-multiple-method-names
objc-noncopy-retain-block-property objc-nonunified-exceptions objc-property-assign-on-object-type
objc-property-implementation objc-property-implicit-mismatch objc-property-matches-cocoa-ownership-rule
objc-property-no-attribute objc-property-synthesis objc-protocol-method-implementation
objc-protocol-property-synthesis objc-protocol-qualifiers objc-readonly-with-setter-property
objc-redundant-api-use objc-redundant-literal-use objc-root-class objc-signed-char-bool
objc-signed-char-bool-implicit-float-conversion objc-signed-char-bool-implicit-int-conversion
objc-string-compare objc-string-concatenation objc-unsafe-perform-selector octal-prefix-extension odr
old-style-cast old-style-declaration old-style-definition openacc openacc-cache-var-inside-loop
openacc-confusing-routine-name openacc-deprecated-clause-alias openacc-dims openacc-extension
openacc-parallelism openacc-self-if-potential-conflict openacc-var-lacks-operation openacc-var-non-const-array
opencl-unsupported-rgba openmp openmp-51-extensions openmp-clauses openmp-extensions openmp-future
openmp-loop-form openmp-mapping openmp-simd openmp-target openmp-target-exception option-ignored
ordered-compare-function-pointers out-of-line-declaration out-of-scope-function over-aligned overflow
overflow-behavior-attribute-ignored overflow-behavior-conversion overlength-strings
overloaded-shift-op-parentheses overloaded-virtual overloaded-virtual= override-init override-init-side-effects
override-module overriding-complex-range overriding-deployment-version overriding-method-mismatch
overriding-option overwrite-recursive packed packed-bitfield-compat packed-non-pod packed-not-aligned padded
padded-bitfield parentheses parentheses-equality partial-availability pass pass-analysis pass-failed pass-missed
pch-date-time pch-vfs-diff pedantic-core-features pedantic-macros pedantic-ms-format
perf-constraint-implies-noexcept pessimizing-move pgo-coverage placement-new placement-new= pmf-conversions
pointer-arith pointer-bool-conversion pointer-compare pointer-integer-compare pointer-sign pointer-to-enum-cast
pointer-to-int-cast pointer-type-mismatch poison-system-directories potentially-direct-selector
potentially-evaluated-expression pragma-clang-attribute pragma-once-outside-header pragma-pack
pragma-pack-suspicious-include pragma-system-header-outside-header pragmas pre-c++14-compat
pre-c++14-compat-pedantic pre-c++17-compat pre-c++17-compat-pedantic pre-c++20-compat pre-c++20-compat-pedantic
pre-c++23-compat pre-c++23-compat-pedantic pre-c++26-compat pre-c++26-compat-pedantic pre-c++2c-compat
pre-c++2c-compat-pedantic pre-c++2d-compat pre-c++2d-compat-pedantic pre-c11-compat pre-c11-compat-pedantic
pre-c23-compat pre-c23-compat-pedantic pre-c2x-compat pre-c2x-compat-pedantic pre-c2y-compat
pre-c2y-compat-pedantic pre-openmp-51-compat predefined-identifier-outside-function
preferred-type-bitfield-enum-conversion preferred-type-bitfield-width prio-ctor-dtor private-extern
private-header private-module profile-instr-missing profile-instr-out-of-date profile-instr-unprofiled
property-access-dot-syntax property-assign-default property-attribute-mismatch protocol
protocol-property-synthesis-ambiguity psabi ptrauth-null-pointers qualified-void-return-type
quoted-include-in-framework-header range-loop-analysis range-loop-bind-reference range-loop-construct
read-only-types readonly-iboutlet-property real-q-constant realloc-lhs realloc-lhs-all receiver-expr
receiver-forward-class redeclared-class-member reduced-bmi-output-overrided redundant-attribute
redundant-consteval-if redundant-decls redundant-move redundant-parens redundant-tags
reference-tu-local-entity-in-other-tu register reinterpret-base-class remark-backend-plugin reorder reorder-ctor
reorder-init-list requires-super-attribute reserved-attribute-identifier reserved-id-macro reserved-identifier
reserved-macro-identifier reserved-module-identifier reserved-user-defined-literal restrict restrict-expansion
retained-language-linkage return-local-addr return-mismatch return-stack-address return-std-move return-type
return-type-c-linkage rewrite-not-bool riscv-be-experimental round-trip-cc1-args rtti sanitize-address
sarif-format-unstable scalable-static-analysis-framework scalar-storage-order search-path-usage section selector
selector-type-mismatch self-assign self-assign-field self-assign-overloaded self-move
semicolon-before-method-body sentinel sequence-point serialized-diagnostics shadow shadow-all
shadow-compatible-local shadow-field shadow-field-in-constructor shadow-field-in-constructor-modified
shadow-header shadow-ivar shadow-local shadow-uncaptured-local shadow= shift-bool shift-count-negative
shift-count-overflow shift-negative-value shift-op-parentheses shift-overflow shift-overflow=
shift-sign-overflow shorten-64-to-32 sign-compare sign-conversion sign-promo signed-enum-bitfield
signed-unsigned-wchar simdlen single-bit-bitfield-constant-conversion sized-deallocation sizeof-array-argument
sizeof-array-decay sizeof-array-div sizeof-pointer-div sizeof-pointer-memaccess slash-u-filename slh-asm-goto
sloc-usage sometimes-uninitialized source-mgr source-uses-openacc source-uses-openmp spir-compat spirv-compat
spirv-validation stack-exhausted stack-protector stack-usage stack-usage= static-float-init static-in-inline
static-inline-explicit-instantiation static-local-in-inline static-self-init stdlibcxx-not-found strict-aliasing
strict-aliasing= strict-flex-arrays strict-null-sentinel strict-overflow strict-overflow=
strict-potentially-direct-selector strict-primary-template-shadow strict-prototypes strict-selector-match
string-compare string-concatenation string-conversion string-plus-char string-plus-int stringop-overflow
stringop-overflow= stringop-overread stringop-truncation strlcpy-strlcat-size strncat-size subobject-linkage
suggest-attribute= suggest-destructor-override suggest-final-methods suggest-final-types suggest-override
super-class-method-mismatch surprising suspicious-bzero suspicious-memaccess swift-name-attribute switch
switch-bool switch-default switch-enum switch-outside-range switch-unreachable sync-alignment
sync-fetch-and-nand-semantics-changed sync-nand synth system-headers system-headers-in-module= tabs
target-clones-mixed-specifiers target-lifetime tautological-bitwise-compare tautological-compare
tautological-constant-compare tautological-constant-in-range-compare tautological-constant-out-of-range-compare
tautological-negation-compare tautological-objc-bool-compare tautological-overlap-compare
tautological-pointer-compare tautological-type-limit-compare tautological-undefined-compare
tautological-unsigned-char-zero-compare tautological-unsigned-enum-zero-compare
tautological-unsigned-zero-compare tautological-value-range-compare tcb-enforcement template-id-cdtor
template-in-declaration-name template-names-tu-local templates tentative-definition-array
tentative-definition-compat tentative-definition-incomplete-type terminate thread-safety thread-safety-analysis
thread-safety-attributes thread-safety-beta thread-safety-negative thread-safety-pointer thread-safety-precise
thread-safety-reference thread-safety-reference-return thread-safety-verbose traditional traditional-conversion
trailing-whitespace trailing-whitespace= trampolines trigraphs trivial-auto-var-init tsan type-limits
type-safety typedef-redefinition typename-missing unable-to-open-stats-file unaligned-access
unaligned-qualifier-implicit-cast unavailable-declarations undeclared-selector undef undef-prefix undef-prefix=
undef-true undefined-arm-za undefined-arm-zt0 undefined-bool-conversion undefined-do-loop
undefined-func-template undefined-inline undefined-internal undefined-internal-type undefined-reinterpret-cast
undefined-var-template underaligned-exception-object underflow underlying-atomic-qualifier-ignored
underlying-cv-qualifier-ignored unevaluated-expression unguarded-availability unguarded-availability-new unicode
unicode-homoglyph unicode-whitespace unicode-zero-width uninitialized uninitialized-const-pointer
uninitialized-const-reference uninitialized-explicit-init unique-object-duplication unknown-acc-extension-clause
unknown-argument unknown-assumption unknown-attributes unknown-cuda-version unknown-directives
unknown-escape-sequence unknown-pragmas unknown-sanitizers unnamed-type-template-args
unnecessary-virtual-specifier unneeded-internal-declaration unneeded-member-function unqualified-std-cast-call
unreachable-code unreachable-code-aggressive unreachable-code-break unreachable-code-fallthrough
unreachable-code-generic-assoc unreachable-code-loop-increment unreachable-code-return unsafe-buffer-usage
unsafe-buffer-usage-in-container unsafe-buffer-usage-in-format-attr-call unsafe-buffer-usage-in-libc-call
unsafe-buffer-usage-in-static-sized-array unsafe-buffer-usage-in-unique-ptr-array-access
unsafe-loop-optimizations unsequenced unsuffixed-float-constants unsupported-abi unsupported-abs
unsupported-availability-guard unsupported-cb unsupported-dll-base-class-template unsupported-floating-point-opt
unsupported-friend unsupported-gpopt unsupported-nan unsupported-target-opt unsupported-visibility
unterminated-string-initialization unusable-partial-specialization unused unused-argument unused-but-set-global
unused-but-set-parameter unused-but-set-parameter= unused-but-set-variable unused-but-set-variable=
unused-command-line-argument unused-comparison unused-const-variable unused-const-variable=
unused-dummy-argument unused-exception-parameter unused-function unused-getter-return-value unused-label
unused-lambda-capture unused-local-typedef unused-local-typedefs unused-macros unused-member-function
unused-parameter unused-private-field unused-property-ivar unused-result unused-template unused-value
unused-variable unused-volatile-lvalue use-after-free use-after-free= use-without-only used-but-marked-unused
useless-cast user-defined-literals user-defined-warnings varargs variadic-macro-arguments-omitted
variadic-macros vec-elem-size vector-conversion vector-conversions vector-operation-performance vexing-parse
virtual-inheritance virtual-move-assign visibility vla vla-cxx-extension vla-extension
vla-extension-static-assert vla-larger-than vla-larger-than= vla-parameter void-pointer-to-enum-cast
void-pointer-to-int-cast void-ptr-dereference volatile volatile-register-var wasm-exception-spec
weak-template-vtables weak-vtables writable-strings write-strings xor-used-as-pow zero-as-null-pointer-constant
zero-length-array zero-length-bounds zerotrip")
    "-W: the warnings of GCC and Clang (xcc gives those of optab.lisp, *opts-warn*)")

  (defparameter *debug-g*
    (words "-g1 -g2 -g3 -ggdb -ggdb0 -ggdb1 -ggdb2 -ggdb3 -gdwarf -gdwarf-1 -gdwarf-2 -gdwarf-3 -gdwarf-4 -gdwarf-5 -gdwarf-6 -gstabs
-gstabs0 -gstabs1 -gstabs2 -gstabs3 -gstabs+ -gcoff -gcoff0 -gcoff1 -gcoff2 -gcoff3 -gxcoff -gxcoff+ -gvms
-gvms0 -gvms1 -gvms2 -gvms3 -glldb -gdbx -gsce -gcodeview -gctf -gctf0 -gctf1 -gctf2 -gbtf -gfull -gused -gmlt
-gline-tables-only -gline-directives-only -gtoggle")
    "-g: the forms that ask for debug information, all one in xcc (and -g0 for none)")

  (defparameter *quiet-any*
    (words "-gas-loc-support -gno-as-loc-support -gas-locview-support -gno-as-locview-support -gcolumn-info -gno-column-info
-gdescribe-dies -gno-describe-dies -ginline-points -gno-inline-points -ginternal-reset-location-views
-gno-internal-reset-location-views -gpubnames -gno-pubnames -ggnu-pubnames -gno-gnu-pubnames
-grecord-gcc-switches -gno-record-gcc-switches -grecord-command-line -gno-record-command-line
-gstatement-frontiers -gno-statement-frontiers -gstrict-dwarf -gno-strict-dwarf -gvariable-location-views
-gno-variable-location-views -gsplit-dwarf -gno-split-dwarf -gmodules -gno-modules -gsctf -gno-sctf -gprune-btf
-gno-prune-btf -gcall-site-info -gno-call-site-info -gembed-source -gno-embed-source -ginline-line-tables
-gno-inline-line-tables -gkey-instructions -gno-key-instructions -gomit-unreferenced-methods
-gno-omit-unreferenced-methods -gsimple-template-names -gno-simple-template-names -gstructor-decl-linkage-names
-gno-structor-decl-linkage-names -gtemplate-alias -gno-template-alias -gcodeview-ghash -gno-codeview-ghash
-gcodeview-command-line -gno-codeview-command-line -gcodeview-cwd -gno-codeview-cwd -gdwarf-aranges
-gheterogeneous-dwarf -gno-heterogeneous-dwarf -gvariable-location-views=incompat5 -gdwarf32 -gdwarf64 -gz -gz=
-gsplit-dwarf= -gsrc-hash= -gsimple-template-names= -gpulibc -pipe --pipe -time -time= --save-stats -save-stats=
--save-stats= -pass-exit-codes -no-canonical-prefixes -canonical-prefixes -no-integrated-cpp -integrated-as
-no-integrated-as -remap --remap -stdlib= --stdlib= --rtlib= -rtlib= --unwindlib= -unwindlib=
--gcc-toolchain= --gcc-install-dir= --gcc-triple= --driver-mode=gcc --config= --no-default-config -resource-dir=
--ld-path= --rsp-quoting= --start-no-unused-arguments --end-no-unused-arguments -Qunused-arguments -Qy -Qn
-static-libgcc -shared-libgcc -static-libstdc++ -static-libasan -static-libtsan -static-liblsan -static-libubsan
-static-libhwasan -shared-libasan -shared-libsan -static-libsan -static-openmp -nostdlib++ -noprofilelib
-nolibdld -ObjC -ObjC++ -no-pthread -dA -dH -dp -dP -dx -da -bind_at_load -prebind -W --all-warnings
--extra-warnings --debug --debug=")
    "whole options: how the debug information and the driver of another compiler work"))
