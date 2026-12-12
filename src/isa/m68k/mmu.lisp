;;;; mmu.lisp - the 680x0 memory management units: 68851, 68030, 68040, 68060.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [MC68851UM], [MC68030UM] 9, [MC68040UM] 3, [MC68060UM] 4. A model
;;;; with an MMU makes every access through (M-READn cpu a fc) and
;;;; (M-WRITEn cpu a v fc), which translate the logical address A in the
;;;; address space FC.
;;;;
;;;; Described here: the 68040's and 68060's MMU (below), and the 68851's
;;;; and 68030's PMMU (transparent translation on 68030, configurable
;;;; multi-level table search with short/long/indirect/early-termination
;;;; descriptors, PMOVE/PMOVEFD, PTEST, PLOAD, PFLUSH/PFLUSHS/PFLUSHR,
;;;; 68851 PBcc/PDBcc/PScc/PTRAPcc, PSAVE/PRESTORE, PVALID).
;;;;
;;;; The address translation cache is not modelled on any MMU: every access
;;;; searches the tables directly (a program that changes a descriptor
;;;; without PFLUSH sees the new one at once), and PFLUSH* completes without
;;;; modifying cached entries. An access that crosses a page is translated
;;;; by its first address.

(in-package :isa.m68k)

;; is translation enabled? TC bit 31 (68851, 68030), bit 15 (68040, 68060)
(defmacro mmu-enabled-p (&environment env)
  (if (member (env-model-prop env :mmu) '(:68851 :68030))
      `(= (bit-at (m68k-tc cpu) 31) 1)
      `(= (bit-at (m68k-tc cpu) 15) 1)))

;;; ---- the 68851's and 68030's PMMU ---------------------------------------------------
;;;
;;; [MC68851UM] 5-6, [MC68030UM] 9.
;;; TC: E (31), SRE (25), FCL (24), PS (23-20: 8..15 -> 256B..32KB pages),
;;; IS (19-16), TIA (15-12), TIB (11-8), TIC (7-4), TID (3-0).
;;; Root pointers CRP/SRP (64-bit): L/U (63), LIMIT (62-48), DT (33-32:
;;; 0 invalid, 1 early-term page, 2 short table, 3 long table), address (31-4).
;;; 68030 TT0/TT1 (32-bit): base (31-24), mask (23-16), E (15), CI (10),
;;; R/W (9: 1 read, 0 write), RWM (8: 1 ignore R/W), FC base (6-4), FC mask (2-0).
;;; MMUSR/PSR (16-bit): B (15), L (14), S (13), A (12, 68851), W (11),
;;; I (10), M (9), G (8, 68851), C (7, 68851), T (6, 68030), N (2-0).

(defmacro tt030-match-p (tt a fc write)
  `(let ((r ,tt))
     (and (= (bit-at r 15) 1)
          (= (logand (logxor (bit-field ,a 24 8) (bit-field r 24 8)) (lognot (bit-field r 16 8)) #xFF) 0)
          (or (= (bit-at r 8) 1) (= (bit-at r 9) (- 1 ,write)))
          (= (logand (logxor ,fc (bit-field r 4 3)) (lognot (bit-field r 0 3)) 7) 0))))

;; Search the 68851/68030 translation tables for logical address A in space FC.
;; WRITE 1 for a write, 0 for a read. MAX-LEVEL 7 for normal access / PLOAD,
;; 0..7 for PTEST. UPDATE 1 updates U/M and returns PA in bits 31-0;
;; UPDATE 0 does not update U/M and returns last descriptor PA in bits 31-0.
;; Returns 64-bit packed: bit 48 fault, bits 47-32 16-bit MMUSR/PSR, bits 31-0 PA / desc PA.
(defm68kfn (mmu030-search (unsigned-byte 64))
    ((a (unsigned-byte 32)) (fc (unsigned-byte 3)) (write (unsigned-byte 1))
     (max-level (unsigned-byte 3)) (update (unsigned-byte 1)))
  (prop-case :mmu
    ((:68851 :68030)
     (cond
       ((and (= update 1) (= fc 7)) a)
       ((and (prop-case :mmu (:68030 t) (t nil))
             (or (tt030-match-p (m68k-tt0 cpu) a fc write)
                 (tt030-match-p (m68k-tt1 cpu) a fc write)))
        (logior (ash #x40 32) (if (= update 1) a 0)))
       ((and (= update 1) (= (bit-at (m68k-tc cpu) 31) 0)) a)
       ((and (= update 0) (= max-level 0) (= (bit-at (m68k-tc cpu) 31) 0))
        (ash #x0400 32))
       (t
        (let* ((tc (m68k-tc cpu))
               (sre (bit-at tc 25)) (fcl (bit-at tc 24))
               (ps (bit-field tc 20 4)) (is (bit-field tc 16 4))
               (tia (bit-field tc 12 4)) (tib (bit-field tc 8 4))
               (tic (bit-field tc 4 4)) (tid (bit-field tc 0 4))
               (rp (if (and (= sre 1) (= (bit-at fc 2) 1)) (m68k-srp cpu) (m68k-crp cpu)))
               (lu (bit-at rp 63)) (limit (bit-field rp 48 15))
               (dt (bit-field rp 32 2)) (has-limit 1)
               (table-addr (logand (wrap 32 rp) #xFFFFFFF0))
               (eff-max (if (= max-level 0) 7 max-level))
               (level 0) (bit-pos (- 32 is))
               (wp 0) (sup 0) (gate 0) (glob 0) (modb 0)
               (lim-viol 0) (sup-viol 0) (al-viol 0) (invalid 0) (done 0)
               (last-desc 0) (page-base 0)
               (is-851 (prop-case :mmu (:68851 1) (t 0))))
          (declare (type (unsigned-byte 32) table-addr last-desc page-base)
                   (type (unsigned-byte 16) limit)
                   (type (unsigned-byte 8) level bit-pos eff-max)
                   (type (unsigned-byte 2) dt)
                   (type (unsigned-byte 1) lu has-limit wp sup gate glob modb
                         lim-viol sup-viol al-viol invalid done is-851))
          (cond
            ((= dt 0) (setq invalid 1 done 1))
            ((= dt 1) (setq page-base (logand (wrap 32 rp) #xFFFFFF00) done 1)))
          (let ((stage (if (= fcl 1) 0 1)))
            (declare (type (unsigned-byte 8) stage))
            (loop while (and (= done 0) (<= stage 4) (< level eff-max))
                  do (let* ((ti (case stage (0 0) (1 tia) (2 tib) (3 tic) (t tid)))
                            (next-ti (case stage (0 tia) (1 tib) (2 tic) (3 tid) (t 0))))
                       (if (and (> stage 0) (= ti 0))
                           (setq done 1)
                           (let* ((idx (if (= stage 0)
                                           fc
                                           (progn
                                             (setq bit-pos (if (>= bit-pos ti) (- bit-pos ti) 0))
                                             (logand (ash a (- bit-pos)) (- (ash 1 ti) 1)))))
                                  (is-last (or (= next-ti 0) (<= bit-pos ps))))
                             (setq level (+ level 1))
                             (if (and (= has-limit 1)
                                      (if (= lu 0) (> idx limit) (< idx limit)))
                                 (setq lim-viol 1 invalid 1 done 1)
                                 (let* ((short-p (= dt 2))
                                        (desc-addr (wrap 32 (+ table-addr (if short-p (* 4 idx) (* 8 idx)))))
                                        (hi (bus-rd 32 desc-addr))
                                        (lo (if short-p 0 (bus-rd 32 (wrap 32 (+ desc-addr 4)))))
                                        (ndt (bit-field hi 0 2))
                                        (u (bit-at hi 3)))
                                   (setq last-desc desc-addr
                                         wp (logior wp (bit-at hi 2)))
                                   (unless short-p
                                     (setq sup (logior sup (bit-at hi 8)))
                                     (when (and (= sup 1) (= (bit-at fc 2) 0))
                                       (setq sup-viol 1)))
                                   (cond
                                     ((= ndt 0) (setq invalid 1 done 1))
                                     ((= ndt 1)
                                      (setq modb (bit-at hi 4)
                                            page-base (logand (if short-p hi lo) #xFFFFFF00))
                                      (when (= is-851 1)
                                        (setq gate (bit-at hi 7))
                                        (unless short-p
                                          (setq glob (bit-at hi 9))
                                          (when (= (bit-at (m68k-ac cpu) 7) 1)
                                            (let ((cal (bit-field (m68k-cal cpu) 5 3))
                                                  (req (if (= write 1) (bit-field hi 10 3) (bit-field hi 13 3))))
                                              (when (> cal req) (setq al-viol 1))))))
                                      (when (and (= update 1) (= sup-viol 0) (= al-viol 0)
                                                 (or (= write 0) (= wp 0)))
                                        (let ((nhi (logior hi 8 (if (= write 1) #x10 0))))
                                          (unless (= nhi hi) (bus-wr 32 desc-addr nhi)))
                                        (when (= write 1) (setq modb 1)))
                                      (setq dt 1 done 1))
                                     (is-last
                                      ;; Indirect page descriptor at the final level
                                      (let* ((ind-short (= ndt 2))
                                             (ind-addr (logand (if short-p hi lo) #xFFFFFFFC))
                                             (ihi (bus-rd 32 ind-addr))
                                             (ilo (if ind-short 0 (bus-rd 32 (wrap 32 (+ ind-addr 4)))))
                                             (idt (bit-field ihi 0 2)))
                                        (setq last-desc ind-addr
                                              wp (logior wp (bit-at ihi 2)))
                                        (unless ind-short
                                          (setq sup (logior sup (bit-at ihi 8)))
                                          (when (and (= sup 1) (= (bit-at fc 2) 0))
                                            (setq sup-viol 1)))
                                        (if (/= idt 1)
                                            (setq invalid 1 done 1)
                                            (progn
                                              (setq modb (bit-at ihi 4)
                                                    page-base (logand (if ind-short ihi ilo) #xFFFFFF00))
                                              (when (= is-851 1)
                                                (setq gate (bit-at ihi 7))
                                                (unless ind-short
                                                  (setq glob (bit-at ihi 9))
                                                  (when (= (bit-at (m68k-ac cpu) 7) 1)
                                                    (let ((cal (bit-field (m68k-cal cpu) 5 3))
                                                          (req (if (= write 1) (bit-field ihi 10 3) (bit-field ihi 13 3))))
                                                      (when (> cal req) (setq al-viol 1))))))
                                              (when (and (= update 1) (= sup-viol 0) (= al-viol 0)
                                                         (or (= write 0) (= wp 0)))
                                                (let ((nihi (logior ihi 8 (if (= write 1) #x10 0))))
                                                  (unless (= nihi ihi) (bus-wr 32 ind-addr nihi)))
                                                (when (= write 1) (setq modb 1)))
                                              (setq dt 1 done 1)))))
                                     (t
                                      ;; Table descriptor: advance to child table
                                      (when (and (= update 1) (= u 0) (= sup-viol 0))
                                        (bus-wr 32 desc-addr (logior hi 8)))
                                      (if short-p
                                          (setq table-addr (logand hi #xFFFFFFF0) has-limit 0)
                                          (setq lu (bit-at hi 31) limit (bit-field hi 16 15) has-limit 1
                                                table-addr (logand lo #xFFFFFFF0)))
                                      (setq dt ndt)))))))
                       (setq stage (+ stage 1)))))
          (when (and (= invalid 0) (/= dt 1) (= max-level 7))
            (setq invalid 1))
          (let* ((off-mask (if (>= bit-pos 32) #xFFFFFFFF (wrap 32 (- (ash 1 bit-pos) 1))))
                 (pa (wrap 32 (+ page-base (logand a off-mask))))
                 (n-out (if (= max-level 0) 0 (logand level 7)))
                 (mmusr (logior (ash lim-viol 14) (ash sup-viol 13) (ash al-viol 12)
                                (ash wp 11) (ash invalid 10)
                                (if (= invalid 0) (ash modb 9) 0)
                                (if (= invalid 0) (ash gate 8) 0)
                                (if (= invalid 0) (ash glob 7) 0)
                                n-out))
                 (fault (if (or (= invalid 1) (= lim-viol 1) (= sup-viol 1) (= al-viol 1)
                                (and (= write 1) (= wp 1)))
                            1 0)))
            (logior (ash fault 48) (ash mmusr 32) (if (= update 1) pa last-desc)))))))
    (t 0)))

;;; ---- the 68040's and 68060's MMU ----------------------------------------------------
;;;
;;; [MC68040UM] 3, [MC68060UM] 4. TC: E (15) enables translation, P (14)
;;; selects 8K pages (else 4K). The transparent translation registers
;;; (ITT0 ITT1 for program accesses, DTT0 DTT1 for the others; FC 7 is not
;;; translated) work whether E is set or not: base (31-24) and mask
;;; (23-16) of the address's top byte, E (15), S (14-13: 00 user, 01
;;; supervisor, 1x both), W (2) write protect. A match is untranslated.
;;; Else, with E, a three-level search from URP or SRP (FC bit 2): the
;;; root index (bits 31-25) in a 128-entry table (512-aligned), the pointer
;;; index (24-18) in a 128-entry table (512-aligned), the page index
;;; (17-12 for 4K pages, 17-13 for 8K) in a table aligned to its size (256
;;; or 128 bytes). Root and pointer descriptors: UDT (1-0) resident when
;;; bit 1 is set, W (2), U (3). Page descriptors: PDT (1-0) 00 invalid, 10
;;; indirect (bits 31-2 the address of the page descriptor), else
;;; resident; W (2), U (3), M (4), CM (6-5), S (7), the page frame (31-12
;;; or 31-13). The search sets U in every descriptor it reads, and M in the
;;; page descriptor of a write (as a locked read-modify-write).
;;;
;;; A fault (invalid, a supervisor-only page from user mode, a write to a
;;; write-protected page or TT) is an access error, the instruction
;;; restarted: the 68040's SSW has ATC (bit 10) [LINUX-M68K-TRAPS]
;;; ATC_040; the 68060's FSLW has PF (9), SP (8) or WP (7), and IO (15)
;;; for an instruction fetch (MMU060_*). The fault's bits go through
;;; m68k-fssw to exc.lisp's frame.
;;;
;;; The address translation cache is not modelled: every access searches
;;; the tables (the visible difference: a program that changes a
;;; descriptor and does not PFLUSH sees the new one at once). PFLUSH is
;;; then nothing to do. A bus error during a table search is not
;;; described (the memory has no errors). An access that crosses a page
;;; is translated by its first address (the 68040 splits it: a gap).

;; does the transparent translation register TT match top byte A of FC?
(defmacro tt-match-p (tt a fc)
  `(let ((r ,tt))
     (and (= (bit-at r 15) 1)
          (= (logand (logxor (bit-field ,a 24 8) (bit-field r 24 8)) (lognot (bit-field r 16 8)) #xFF) 0)
          (or (= (bit-at r 14) 1) (= (bit-at r 13) (bit-at ,fc 2))))))

;; the MMU's status of A, FC: bit 32 a fault, else bits 31-0 the 68040's
;; MMUSR (the physical page, S CM M W from the page descriptor, T for a
;; TT match, R resident); the fault's cause in bits 40-33: 1 invalid,
;; 2 supervisor only, 4 write protected. WRITE 1 a write. UPDATE 1 for an
;; access: the protection checked, U and M set; 0 for PTEST: neither, the
;; protection reported in the MMUSR *(unverified)*
(defm68kfn (mmu040-search (unsigned-byte 48)) ((a (unsigned-byte 32)) (fc (unsigned-byte 3)) (write (unsigned-byte 1)) (update (unsigned-byte 1)))
  (let* ((pg (or (= fc 2) (= fc 6)))
         (t0 (if pg (m68k-itt0 cpu) (m68k-dtt0 cpu)))
         (t1 (if pg (m68k-itt1 cpu) (m68k-dtt1 cpu))))
    (cond
      ((= fc 7) (logior (logand a #xFFFFF000) 3))
      ((or (tt-match-p t0 a fc) (tt-match-p t1 a fc))
       (let ((w (if (tt-match-p t0 a fc) (bit-at t0 2) (bit-at t1 2))))
         (if (and (= update 1) (= write 1) (= w 1))
             (logior (ash 1 32) (ash 4 33))
             (logior (logand a #xFFFFF000) 3))))
      ((= (bit-at (m68k-tc cpu) 15) 0) (logior (logand a #xFFFFF000) 1))
      (t
       (let* ((big (= (bit-at (m68k-tc cpu) 14) 1))
              (root (if (= (bit-at fc 2) 1) (m68k-srp cpu) (m68k-urp cpu)))
              (ra (wrap 32 (+ (logand root #xFFFFFE00) (* 4 (bit-field a 25 7)))))
              (rd (bus-rd 32 ra)) (wp 0))
         (if (= (bit-at rd 1) 0)
             (logior (ash 1 32) (ash 1 33))
             (progn
               (when (and (= update 1) (= (bit-at rd 3) 0)) (bus-wr 32 ra (logior rd 8)))
               (setq wp (bit-at rd 2))
               (let* ((pa (wrap 32 (+ (logand rd #xFFFFFE00) (* 4 (bit-field a 18 7)))))
                      (pd (bus-rd 32 pa)))
                 (if (= (bit-at pd 1) 0)
                     (logior (ash 1 32) (ash 1 33))
                     (progn
                       (when (and (= update 1) (= (bit-at pd 3) 0)) (bus-wr 32 pa (logior pd 8)))
                       (setq wp (logior wp (bit-at pd 2)))
                       (let* ((ga (wrap 32 (if big
                                              (+ (logand pd #xFFFFFF80) (* 4 (bit-field a 13 5)))
                                              (+ (logand pd #xFFFFFF00) (* 4 (bit-field a 12 6))))))
                              (gd (bus-rd 32 ga)))
                         ;; an indirect descriptor: the page descriptor at its address
                         (when (= (bit-field gd 0 2) 2)
                           (setq ga (logand gd #xFFFFFFFC) gd (bus-rd 32 ga)))
                         (cond
                           ((or (= (bit-field gd 0 2) 0) (= (bit-field gd 0 2) 2)) (logior (ash 1 32) (ash 1 33)))
                           ((and (= update 1) (= (bit-at gd 7) 1) (= (bit-at fc 2) 0)) (logior (ash 1 32) (ash 2 33)))
                           ((and (= update 1) (= write 1) (= (logior wp (bit-at gd 2)) 1)) (logior (ash 1 32) (ash 4 33)))
                           (t
                            (when (= update 1)
                              (let ((nd (logior gd 8 (if (= write 1) #x10 0))))
                                (unless (= nd gd) (bus-wr 32 ga nd))))
                            (logior (logand gd (if big #xFFFFE000 #xFFFFF000))
                                    (logand gd #x7F4) (ash wp 2) (if (and (= update 1) (= write 1)) #x10 0)
                                    1))))))))))))))

;; A (FC) translated for an access (WRITE 1 a write), or the access error
(defm68kfn (mmu-translate (unsigned-byte 32)) ((a (unsigned-byte 32)) (fc (unsigned-byte 3)) (write (unsigned-byte 1)))
  (prop-case :mmu
    ((:68040 :68060)
     (let ((s (mcall mmu040-search a fc write 1)))
       (if (= (bit-at s 32) 1)
           (let ((cause (bit-field s 33 8)) (fetch (or (= fc 2) (= fc 6))))
             (setf (m68k-fssw cpu)
                   (prop-case :mmu
                     (:68040 #x400)
                     (t (logior (if fetch #x8000 0)
                                (if (= (bit-at cause 0) 1) #x200 0)
                                (if (= (bit-at cause 1) 1) #x100 0)
                                (if (= (bit-at cause 2) 1) #x80 0)))))
             (if fetch
                 (raise :page-fault :address a :access :fetch)
                 (if (= write 1)
                     (raise :page-fault :address a :access :store)
                     (raise :page-fault :address a :access :load)))
             0)
           (if (= (bit-at s 1) 1)
               a
               (logior (logand s (if (= (bit-at (m68k-tc cpu) 14) 1) #xFFFFE000 #xFFFFF000))
                       (logand a (if (= (bit-at (m68k-tc cpu) 14) 1) #x1FFF #xFFF)))))))
    ((:68851 :68030)
     (let ((s (mcall mmu030-search a fc write 7 1)))
       (if (= (bit-at s 48) 1)
           (let ((fetch (or (= fc 2) (= fc 6))))
             (if fetch
                 (raise :page-fault :address a :access :fetch)
                 (if (= write 1)
                     (raise :page-fault :address a :access :store)
                     (raise :page-fault :address a :access :load)))
             0)
           (wrap 32 s))))
    (t a)))

(defmacro def-mmu-access (n)
  `(progn
     (defm68kfn (,(intern (format nil "READ~D" n) :isa.m68k) (unsigned-byte ,n)) ((a (unsigned-byte 32)) (fc (unsigned-byte 3)))
       (let ((pa (mcall mmu-translate a fc 0)))
         (exit-if-raised)
         (bus-rd ,n pa)))
     (defm68kfn ,(intern (format nil "WRITE~D" n) :isa.m68k) ((a (unsigned-byte 32)) (v (unsigned-byte ,n)) (fc (unsigned-byte 3)))
       (let ((pa (mcall mmu-translate a fc 1)))
         (exit-if-raised)
         (bus-wr ,n pa v))
       0)))

(def-mmu-access 8)
(def-mmu-access 16)
(def-mmu-access 32)

;;; ---- the 68040's and 68060's MMU instructions (privileged) ---------------------------

;; PFLUSH, PFLUSHN, PFLUSHA, PFLUSHAN: the ATC is not modelled (header)
(defm68k pflusha (:doc "PFLUSHA: the ATC is not modelled") (supervisor-only nil))
(defm68k pflushan (:doc "PFLUSHAN: the ATC is not modelled") (supervisor-only nil))
(defm68k pflush.ai (:doc "PFLUSH (An): the ATC is not modelled") (supervisor-only nil))
(defm68k pflushn.ai (:doc "PFLUSHN (An): the ATC is not modelled") (supervisor-only nil))

;; PTESTR, PTESTW (68040): the search of (An) in DFC's space; MMUSR the
;; result (0 for an invalid descriptor)
(defmacro ptest-body (write)
  `(supervisor-only
     (let ((s (mcall mmu040-search (reg a ay) (wrap 3 (reg dfc)) ,write 0)))
       (setf (m68k-mmusr cpu) (if (= (bit-at s 32) 1) 0 (wrap 32 s))))))
(defm68k ptestr.ai (:doc "PTESTR (An)") (ptest-body 0))
(defm68k ptestw.ai (:doc "PTESTW (An)") (ptest-body 1))

;; PLPAR, PLPAW (68060): An becomes its physical address (DFC's space); a
;; fault is an access error
(defmacro plpa-body (write)
  `(supervisor-only
     (let ((pa (mcall mmu-translate (reg a ay) (wrap 3 (reg dfc)) ,write)))
       (exit-if-raised)
       (set-reg a ay pa))))
(defm68k plpar.ai (:doc "PLPAR (An)") (plpa-body 0))
(defm68k plpaw.ai (:doc "PLPAW (An)") (plpa-body 1))

;;; ---- the 68851's and 68030's PMMU instructions --------------------------------------

(defmacro pmmu-cmd () `(rd-fc 16 (wrap 32 (+ (m68k-pc cpu) 2)) (prog-fc)))
(defmacro pmmu-ea (bytes)
  `(mcall ea (bit-field (m68k-ir cpu) 3 3) (bit-field (m68k-ir cpu) 0 3) ,bytes))

;; decode the 5-bit function code field in bits 4-0 of a 68851/68030 command word:
;; 1xxxx immediate (low 3 bits), 01ddd Dn[2:0], 00000 SFC, 00001 DFC
(defmacro pmmu-fc (cmd)
  `(let ((f (bit-field ,cmd 0 5)))
     (cond ((= (bit-at f 4) 1) (wrap 3 f))
           ((= (bit-at f 3) 1) (wrap 3 (reg d (wrap 3 f))))
           ((= (bit-at f 0) 1) (wrap 3 (reg dfc)))
           (t (wrap 3 (reg sfc))))))

(defmacro pmmu-touch ()
  `(prop-case :mmu
     (:68851 (when (= (m68k-pstate cpu) 0) (setf (m68k-pstate cpu) 1)))
     (t nil)))

(defmacro pmmu-reset-851 ()
  `(setf (m68k-tc cpu) 0 (m68k-mmusr cpu) 0 (m68k-pcsr cpu) 0
         (m68k-cal cpu) 0 (m68k-val cpu) 0 (m68k-scc cpu) 0
         (m68k-ac cpu) 0 (m68k-pstate cpu) 0))

;; PMOVE / PMOVEFD (68851, 68030; privileged)
(defm68kfn pmmu-move ((cmd (unsigned-byte 16)))
  (prop-case :mmu
    ((:68851 :68030)
     (pmmu-touch)
     (let* ((op (bit-field cmd 13 3))
            (preg (bit-field cmd 10 3))
            (rw (bit-at cmd 9))
            (num (bit-field cmd 2 3))
            (mode (bit-field (m68k-ir cpu) 3 3))
            (r (bit-field (m68k-ir cpu) 0 3))
            (is-851 (prop-case :mmu (:68851 t) (t nil)))
            (is-030 (prop-case :mmu (:68030 t) (t nil))))
       (cond
         ;; op 0: 68030 TT0 (preg 2) / TT1 (preg 3), 32-bit
         ((= op 0)
          (if (or (not is-030) (and (/= preg 2) (/= preg 3)))
              (raise :line-f)
              (let ((loc (pmmu-ea 4)))
                (exit-if-raised)
                (if (= rw 1)
                    (loc-write 32 loc (if (= preg 2) (m68k-tt0 cpu) (m68k-tt1 cpu)))
                    (let ((v (logand (loc-read 32 loc) #xFFFF8777)))
                      (if (= preg 2) (setf (m68k-tt0 cpu) v) (setf (m68k-tt1 cpu) v)))))))
         ;; op 2: TC (0), DRP (1, 68851), SRP (2), CRP (3), CAL (4, 68851), VAL (5, 68851), SCC (6, 68851), AC (7, 68851)
         ((= op 2)
          (cond
            ((= preg 0)
             ;; TC (32-bit)
             (let ((loc (pmmu-ea 4)))
               (exit-if-raised)
               (if (= rw 1)
                   (loc-write 32 loc (m68k-tc cpu))
                   (let ((v (logand (loc-read 32 loc) #x83FFFFFF)))
                     (when (= (bit-at v 31) 1)
                       (let* ((ps (bit-field v 20 4)) (is (bit-field v 16 4))
                              (tia (bit-field v 12 4)) (tib (bit-field v 8 4))
                              (tic (bit-field v 4 4)) (tid (bit-field v 0 4))
                              (sum (+ ps is tia
                                      (if (> tia 0)
                                          (+ tib (if (> tib 0)
                                                     (+ tic (if (> tic 0) tid 0))
                                                     0))
                                          0))))
                         (when (or (< ps 8) (> sum 32))
                           (raise :mmu-config))))
                     (setf (m68k-tc cpu) v)))))
            ((or (= preg 2) (= preg 3) (and is-851 (= preg 1)))
             ;; DRP / SRP / CRP (64-bit, memory-only EA)
             (let ((ok (if (= rw 1)
                           (or (and (>= mode 2) (<= mode 6)) (and (= mode 7) (<= r 1)))
                           (or (and (>= mode 2) (<= mode 6)) (and (= mode 7) (<= r 4))))))
               (if (not ok)
                   (raise :illegal)
                   (let ((loc (pmmu-ea 8)))
                     (exit-if-raised)
                     (let ((addr (loc-val loc))
                           (fc (if (= (loc-kind loc) 3) (prog-fc) (data-fc))))
                       (if (= rw 1)
                           (let ((rp (case preg (1 (m68k-drp cpu)) (2 (m68k-srp cpu)) (t (m68k-crp cpu)))))
                             (wr 32 addr (wrap 32 (ash rp -32)))
                             (wr 32 (wrap 32 (+ addr 4)) (wrap 32 rp)))
                           (let* ((hi (rd-fc 32 addr fc))
                                  (lo (rd-fc 32 (wrap 32 (+ addr 4)) fc)))
                             (if (= (bit-field hi 0 2) 0)
                                 (raise :mmu-config)
                                 (let ((rp (logior (ash hi 32) lo)))
                                   (case preg
                                     (1 (setf (m68k-drp cpu) rp))
                                     (2 (setf (m68k-srp cpu) rp))
                                     (t (setf (m68k-crp cpu) rp))))))))))))
            ((and is-851 (>= preg 4) (<= preg 6))
             ;; CAL (4), VAL (5), SCC (6) (8-bit)
             (let ((loc (pmmu-ea 1)))
               (exit-if-raised)
               (if (= rw 1)
                   (loc-write 8 loc (case preg (4 (m68k-cal cpu)) (5 (m68k-val cpu)) (t (m68k-scc cpu))))
                   (let ((v (loc-read 8 loc)))
                     (case preg
                       (4 (setf (m68k-cal cpu) (logand v #xE0)))
                       (5 (setf (m68k-val cpu) (logand v #xE0)))
                       (t (setf (m68k-scc cpu) v)))))))
            ((and is-851 (= preg 7))
             ;; AC (16-bit)
             (let ((loc (pmmu-ea 2)))
               (exit-if-raised)
               (if (= rw 1)
                   (loc-write 16 loc (m68k-ac cpu))
                   (setf (m68k-ac cpu) (logand (loc-read 16 loc) #x00B3)))))
            (t (raise :line-f))))
         ;; op 3: PSR/MMUSR (0), PCSR (1, 68851 read-only), BAD0-7 (4, 68851), BAC0-7 (5, 68851)
         ((= op 3)
          (cond
            ((= preg 0)
             (let ((loc (pmmu-ea 2)))
               (exit-if-raised)
               (if (= rw 1)
                   (loc-write 16 loc (wrap 16 (m68k-mmusr cpu)))
                   (setf (m68k-mmusr cpu) (loc-read 16 loc)))))
            ((and is-851 (= preg 1) (= rw 1))
             (let ((loc (pmmu-ea 2)))
               (exit-if-raised)
               (loc-write 16 loc (m68k-pcsr cpu))))
            ((and is-851 (= preg 4))
             (let ((loc (pmmu-ea 2)))
               (exit-if-raised)
               (if (= rw 1)
                   (loc-write 16 loc (aref (m68k-bad cpu) num))
                   (setf (aref (m68k-bad cpu) num) (loc-read 16 loc)))))
            ((and is-851 (= preg 5))
             (let ((loc (pmmu-ea 2)))
               (exit-if-raised)
               (if (= rw 1)
                   (loc-write 16 loc (aref (m68k-bac cpu) num))
                   (setf (aref (m68k-bac cpu) num) (loc-read 16 loc)))))
            (t (raise :line-f))))
         (t (raise :line-f)))))
    (t nil))
  0)

;; PFLUSH / PFLUSHS with <ea> (68851, 68030; privileged): evaluate <ea>; ATC is not modelled
(defm68kfn pmmu-flush-ea ()
  (prop-case :mmu
    ((:68851 :68030)
     (pmmu-touch)
     (pmmu-ea 4)
     (exit-if-raised))
    (t nil))
  0)

;; PFLUSHR <ea> (68851; privileged): reads 64-bit root pointer at <ea>
(defm68kfn pmmu-flushr ()
  (prop-case :mmu
    (:68851
     (pmmu-touch)
     (let ((loc (pmmu-ea 8)))
       (exit-if-raised)
       (let ((addr (loc-val loc)) (fc (if (= (loc-kind loc) 3) (prog-fc) (data-fc))))
         (rd-fc 32 addr fc)
         (rd-fc 32 (wrap 32 (+ addr 4)) fc))))
    (t nil))
  0)

;; PLOADR / PLOADW <fc>,<ea> (68851, 68030; privileged): search tables and update U (and M on write)
(defm68kfn pmmu-load ((cmd (unsigned-byte 16)))
  (prop-case :mmu
    ((:68851 :68030)
     (pmmu-touch)
     (let ((loc (pmmu-ea 4)))
       (exit-if-raised)
       (let ((fc (pmmu-fc cmd))
             (write (if (= (bit-at cmd 9) 1) 0 1)))
         (mcall mmu030-search (loc-val loc) fc write 7 1))))
    (t nil))
  0)

;; PTESTR / PTESTW <fc>,<ea>,#<level>[,An] (68851, 68030; privileged)
(defm68kfn pmmu-test ((cmd (unsigned-byte 16)))
  (prop-case :mmu
    ((:68851 :68030)
     (pmmu-touch)
     (let ((loc (pmmu-ea 4)))
       (exit-if-raised)
       (let* ((fc (pmmu-fc cmd))
              (write (if (= (bit-at cmd 9) 1) 0 1))
              (lvl (bit-field cmd 10 3))
              (has-an (= (bit-at cmd 8) 1))
              (an (bit-field cmd 5 3))
              (s (mcall mmu030-search (loc-val loc) fc write lvl 0)))
         (setf (m68k-mmusr cpu) (bit-field s 32 16))
         (when (and has-an (> lvl 0))
           (set-reg a an (wrap 32 s))))))
    (t nil))
  0)

;; 68851 PVALID VAL,<ea> and PVALID An,<ea> (unprivileged)
(defm68kfn pmmu-valid ((cmd (unsigned-byte 16)))
  (prop-case :mmu
    (:68851
     (pmmu-touch)
     (let ((loc (pmmu-ea 4)))
       (exit-if-raised)
       (when (= (bit-at (m68k-ac cpu) 7) 1)
         (let ((alc (bit-field (m68k-ac cpu) 4 2)))
           (when (> alc 0)
             (let* ((addr (loc-val loc))
                    (mask (case alc (1 4) (2 6) (t 7)))
                    (ea-al (logand (bit-field addr 29 3) mask))
                    (ref-al (logand (if (= (bit-at cmd 10) 1)
                                        (bit-field (reg a (bit-field cmd 0 3)) 29 3)
                                        (bit-field (m68k-val cpu) 5 3))
                                    mask)))
               ;; access level 0 is most privileged: violation if target is more privileged than caller
               (when (< ea-al ref-al)
                 (raise :mmu-level))))))))
    (t nil))
  0)

;; 68851 conditional predicates (bits 3-0): 0 BS, 1 BC, 2 LS, 3 LC, 4 SS, 5 SC,
;; 6 AS, 7 AC, 8 WS, 9 WC, 10 IS, 11 IC, 12 GS, 13 GC, 14 CS, 15 CC
(defm68kfn (pmmu-cond (unsigned-byte 1)) ((c (unsigned-byte 4)))
  (let* ((psr (m68k-mmusr cpu))
         (b (case (bit-field c 1 3)
              (0 (bit-at psr 15))
              (1 (bit-at psr 14))
              (2 (bit-at psr 13))
              (3 (bit-at psr 12))
              (4 (bit-at psr 11))
              (5 (bit-at psr 10))
              (6 (bit-at psr 8))
              (t (bit-at psr 7)))))
    (if (= (bit-at c 0) 0) b (- 1 b))))

;; PBcc (68851; privileged): word (bit 6 = 0) or long (bit 6 = 1) displacement from pc + 2
(defm68kfn pmmu-bcc ()
  (prop-case :mmu
    (:68851
     (pmmu-touch)
     (let* ((base (wrap 32 (+ (m68k-pc cpu) 2)))
            (disp (if (= (bit-at (m68k-ir cpu) 6) 1) (next-long) (wrap 32 (sext 16 (next-word))))))
       (exit-if-raised)
       (when (= (mcall pmmu-cond (bit-field (m68k-ir cpu) 0 4)) 1)
         (branch-to (wrap 32 (+ base disp))))))
    (t nil))
  0)

;; PDBcc Dn,<label> (68851; privileged)
(defm68kfn pmmu-dbcc ((cmd (unsigned-byte 16)))
  (prop-case :mmu
    (:68851
     (pmmu-touch)
     (let* ((base (m68k-npc cpu)) (disp (sext 16 (next-word))))
       (exit-if-raised)
       (when (= (mcall pmmu-cond (wrap 4 cmd)) 0)
         (let* ((r (bit-field (m68k-ir cpu) 0 3)) (n (wrap 16 (- (reg d r) 1))))
           (set-reg-ext d r 16 n :keep)
           (unless (= n #xFFFF) (branch-to (wrap 32 (+ base disp))))))))
    (t nil))
  0)

;; PScc <ea> (68851; privileged)
(defm68kfn pmmu-scc ((cmd (unsigned-byte 16)))
  (prop-case :mmu
    (:68851
     (pmmu-touch)
     (let ((t1 (mcall pmmu-cond (wrap 4 cmd)))
           (loc (pmmu-ea 1)))
       (exit-if-raised)
       (loc-write 8 loc (if (= t1 1) #xFF 0))))
    (t nil))
  0)

;; PTRAPcc (68851; privileged): 0, 1, or 2 immediate words read and ignored; vector 7 if true
(defm68kfn pmmu-trapcc ((cmd (unsigned-byte 16)) (size (unsigned-byte 2)))
  (prop-case :mmu
    (:68851
     (pmmu-touch)
     (dotimes (i size) (next-word))
     (exit-if-raised)
     (when (= (mcall pmmu-cond (wrap 4 cmd)) 1)
       (raise :trap)))
    (t nil))
  0)

;; PSAVE <ea> (68851; privileged): null frame ($00000000, 4 bytes) or idle ($18180000, 28 bytes)
(defm68kfn pmmu-save ()
  (prop-case :mmu
    (:68851
     (let* ((null-p (= (m68k-pstate cpu) 0))
            (head (if null-p 0 #x18180000))
            (size (if null-p 4 28))
            (mode (bit-field (m68k-ir cpu) 3 3)) (r (bit-field (m68k-ir cpu) 0 3))
            (at (if (= mode 4) (wrap 32 (- (reg a r) size)) (let ((loc (pmmu-ea 4))) (loc-val loc)))))
       (exit-if-raised)
       (wr 32 at head)
       (exit-if-raised)
       (loop for off from 4 below size by 4 do (wr 32 (wrap 32 (+ at off)) 0))
       (exit-if-raised)
       (when (= mode 4) (set-reg a r at))))
    (t nil))
  0)

;; PRESTORE <ea> (68851; privileged): restores null ($00) or idle ($18/$18) frame; else format error
(defm68kfn pmmu-restore ()
  (prop-case :mmu
    (:68851
     (let* ((mode (bit-field (m68k-ir cpu) 3 3)) (r (bit-field (m68k-ir cpu) 0 3))
            (at (if (= mode 3) (reg a r) (let ((loc (pmmu-ea 4))) (loc-val loc))))
            (head (rd 32 at))
            (ver (bit-field head 24 8))
            (sz (bit-field head 16 8))
            (size 4))
       (exit-if-raised)
       (cond
         ((= ver 0) (setq size 4) (pmmu-reset-851))
         ((and (= ver #x18) (= sz #x18)) (setq size 28) (setf (m68k-pstate cpu) 1))
         (t (raise :format-error)))
       (exit-if-raised)
       (when (= mode 3) (set-reg a r (wrap 32 (+ at size))))))
    (t nil))
  0)

;; 68851 and 68030 PMMU encodings (163 forms across 68020/68851 and 68030)
(defm68k* (pflusha-2 pflush.i.i pflush.d.i pflush.fc.i
           pflushs.i.i pflushs.d.i pflushs.fc.i)
  (:doc "PFLUSH / PFLUSHA / PFLUSHS (68851, 68030): the ATC is not modelled")
  (supervisor-only (pmmu-touch)))

(defm68k* (pflush.i.i.ea pflush.d.i.ea pflush.fc.i.ea
           pflushs.i.i.ea pflushs.d.i.ea pflushs.fc.i.ea)
  (:doc "PFLUSH / PFLUSHS <fc>,#<mask>,<ea> (68851, 68030)")
  (supervisor-only (mcall pmmu-flush-ea)))

(defm68k pflushr.ea (:doc "PFLUSHR <ea> (68851)")
  (supervisor-only (mcall pmmu-flushr)))

(defm68k* (ploadr.i.ea ploadr.d.ea ploadr.fc.ea
           ploadw.i.ea ploadw.d.ea ploadw.fc.ea)
  (:doc "PLOADR / PLOADW <fc>,<ea> (68851, 68030)")
  (supervisor-only (let ((c (pmmu-cmd))) (exit-if-raised) (mcall pmmu-load c))))

(defm68k* (pmove.ea.preg pmove.ea.preg-2 pmove.ea.preg-3
           pmove.preg.ea pmove.preg.ea-2 pmove.preg.ea-3
           pmove.ea.preg-4 pmove.preg.ea-4 pmove.preg.ea-5
           pmove.ea.preg-5 pmove.preg.ea-6 pmove.ea.preg-6
           pmove.preg.ea-7 pmovefd.ea.preg pmovefd.ea.preg-2)
  (:doc "PMOVE / PMOVEFD (68851, 68030)")
  (supervisor-only (let ((c (pmmu-cmd))) (exit-if-raised) (mcall pmmu-move c))))

(defm68k* (ptestr.i.ea.i ptestr.i.ea.i.a ptestr.d.ea.i ptestr.d.ea.i.a
           ptestr.fc.ea.i ptestr.fc.ea.i.a
           ptestw.i.ea.i ptestw.i.ea.i.a ptestw.d.ea.i ptestw.d.ea.i.a
           ptestw.fc.ea.i ptestw.fc.ea.i.a)
  (:doc "PTESTR / PTESTW <fc>,<ea>,#<level>[,An] (68851, 68030)")
  (supervisor-only (let ((c (pmmu-cmd))) (exit-if-raised) (mcall pmmu-test c))))

(defm68k* (pvalid.preg.ea pvalid.a.ea)
  (:doc "PVALID VAL|An,<ea> (68851)")
  (let ((c (pmmu-cmd))) (exit-if-raised) (mcall pmmu-valid c)))

(defm68k* (pbac.rel pbacw.rel pbas.rel pbasw.rel pbbc.rel pbbcw.rel pbbs.rel pbbsw.rel
           pbcc.rel pbccw.rel pbcs.rel pbcsw.rel pbgc.rel pbgcw.rel pbgs.rel pbgsw.rel
           pbic.rel pbicw.rel pbis.rel pbisw.rel pblc.rel pblcw.rel pbls.rel pblsw.rel
           pbsc.rel pbscw.rel pbss.rel pbssw.rel pbwc.rel pbwcw.rel pbws.rel pbwsw.rel)
  (:doc "PBcc <label> (68851)")
  (supervisor-only (mcall pmmu-bcc)))

(defm68k* (pdbac.d.rel pdbas.d.rel pdbbc.d.rel pdbbs.d.rel
           pdbcc.d.rel pdbcs.d.rel pdbgc.d.rel pdbgs.d.rel
           pdbic.d.rel pdbis.d.rel pdblc.d.rel pdbls.d.rel
           pdbsc.d.rel pdbss.d.rel pdbwc.d.rel pdbws.d.rel)
  (:doc "PDBcc Dn,<label> (68851)")
  (supervisor-only (let ((c (pmmu-cmd))) (exit-if-raised) (mcall pmmu-dbcc c))))

(defm68k* (psac.ea psas.ea psbc.ea psbs.ea pscc.ea pscs.ea psgc.ea psgs.ea
           psic.ea psis.ea pslc.ea psls.ea pssc.ea psss.ea pswc.ea psws.ea)
  (:doc "PScc <ea> (68851)")
  (supervisor-only (let ((c (pmmu-cmd))) (exit-if-raised) (mcall pmmu-scc c))))

(defm68k* (ptrapac ptrapas ptrapbc ptrapbs ptrapcc ptrapcs ptrapgc ptrapgs
           ptrapic ptrapis ptraplc ptrapls ptrapsc ptrapss ptrapwc ptrapws)
  (:doc "PTRAPcc (68851)")
  (supervisor-only (let ((c (pmmu-cmd))) (exit-if-raised) (mcall pmmu-trapcc c 0))))

(defm68k* (ptrapacw.i ptrapasw.i ptrapbcw.i ptrapbsw.i ptrapccw.i ptrapcsw.i ptrapgcw.i ptrapgsw.i
           ptrapicw.i ptrapisw.i ptraplcw.i ptraplsw.i ptrapscw.i ptrapssw.i ptrapwcw.i ptrapwsw.i)
  (:doc "PTRAPcc.W #<data> (68851)")
  (supervisor-only (let ((c (pmmu-cmd))) (exit-if-raised) (mcall pmmu-trapcc c 1))))

(defm68k* (ptrapacl.i ptrapasl.i ptrapbcl.i ptrapbsl.i ptrapccl.i ptrapcsl.i ptrapgcl.i ptrapgsl.i
           ptrapicl.i ptrapisl.i ptraplcl.i ptraplsl.i ptrapscl.i ptrapssl.i ptrapwcl.i ptrapwsl.i)
  (:doc "PTRAPcc.L #<data> (68851)")
  (supervisor-only (let ((c (pmmu-cmd))) (exit-if-raised) (mcall pmmu-trapcc c 2))))

(defm68k psave.ea (:doc "PSAVE <ea> (68851)")
  (supervisor-only (mcall pmmu-save)))

(defm68k prestore.ea (:doc "PRESTORE <ea> (68851)")
  (supervisor-only (mcall pmmu-restore)))
