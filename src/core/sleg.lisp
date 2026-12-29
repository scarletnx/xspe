;;;; sleg.lisp - build-time slotted e-graph core with binders and symmetry groups (#6028).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Host Common Lisp build-time slotted e-graph engine after [SLEG25]
;;;; (Rudi Schneider et al., "Slotted E-Graphs: First-Class Support for
;;;; (Bound) Variables in E-Graphs", PLDI 2025).
;;;;
;;;; Key invariants:
;;;;   - E-classes are parameterized by their sorted public slot set S (free variables of
;;;;     the represented terms); bound variables are internal slots of binder e-nodes and
;;;;     never escape into S.
;;;;   - Every e-class reference is an applied e-class id m * a (sleg-app), where m is a
;;;;     bijective slot renaming with dom(m) = slots(a) and im(m) in the caller's scope.
;;;;   - Each e-class carries a permutation subgroup G <= Sym(S) maintained by incremental
;;;;     Schreier-Sims stabilizer chains (O(|S|^2) space and membership), so symmetries
;;;;     such as commutativity (a + b = b + a) grow G instead of duplicating e-nodes.
;;;;   - Merging applied ids m1 * a1 and m2 * a2 intersects their public slots (closing
;;;;     redundant slots under G-orbits), grows G on self-merges, or merges e-classes with
;;;;     bridged renamings and conjugated symmetry groups.
;;;;   - E-nodes are decomposed into lexicographically minimal canonical shapes modulo
;;;;     alpha-renaming and child symmetry groups; congruence rebuilding restores hashcons
;;;;     uniqueness, propagates slot shrinking, and discovers induced parent symmetries to
;;;;     a fixed point.
;;;;
;;;; This file is strictly build-time host CL and is not read by plan searches: areas that
;;;; use it load XSPE_CORE_SLEG (src/files.cmake).

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(sleg-app make-sleg-app sleg-app-p sleg-app-id sleg-app-map
            sleg-group sleg-group-p sleg-group-slots sleg-group-order
            sleg-group-member-p sleg-group-elements
            sleg-class sleg-class-p sleg-class-id sleg-class-slots
            sleg-class-group sleg-class-nodes sleg-class-parents
            sleg-match sleg-match-p sleg-match-root sleg-match-subst
            sleg-match-slot-map sleg-match-bound-slots
            sleg-rule make-sleg-rule sleg-rule-p sleg-rule-name
            sleg-rule-lhs sleg-rule-rhs sleg-rule-when
            sleg make-sleg sleg-p
            sleg-map-identity sleg-map-inverse sleg-map-compose sleg-map-restrict
            sleg-map-domain sleg-map-image sleg-map-lookup
            sleg-fresh-slot sleg-class-of sleg-app-slots sleg-id-app
            sleg-canonicalize-node sleg-add-node sleg-add-expr
            sleg-find sleg-find-id sleg-equiv-p sleg-union sleg-rebuild
            sleg-stats sleg-ematch sleg-ematch-at sleg-slot-free-in-p
            sleg-subst sleg-apply-rule sleg-saturate sleg-extract
            *sleg-error-tag*))

  (defvar *sleg-error-tag* nil
    "When non-nil, SLEG-FAIL throws (:sleg-error msg) to this CATCH tag instead of signaling ERROR.")

  (defun sleg-fail (fmt &rest args)
    "Signal an explicit error, or THROW (:sleg-error msg) when *SLEG-ERROR-TAG* is bound."
    (let ((msg (apply #'format nil fmt args)))
      (if *sleg-error-tag*
          (throw *sleg-error-tag* (list :sleg-error msg))
          (error "~A" msg))))

  ;;; ==========================================================================
  ;;; 1. Slot sets and bijective slot renamings
  ;;; ==========================================================================

  (defun sleg-sort-slots (slots)
    "Return deduplicated ascending list of integer slot IDs."
    (let ((sorted (sort (copy-list slots) #'<))
          (out nil)
          (prev nil))
      (dolist (s sorted (nreverse out))
        (unless (and prev (= s prev))
          (push s out)
          (setq prev s)))))

  (defun sleg-slot-set-diff (a b)
    "Sorted difference A \\ B of sorted integer lists."
    (let ((out nil))
      (dolist (x a (nreverse out))
        (unless (member x b :test #'eql)
          (push x out)))))

  (defun sleg-slot-set-inter (a b)
    "Sorted intersection A cap B of sorted integer lists."
    (let ((out nil))
      (dolist (x a (nreverse out))
        (when (member x b :test #'eql)
          (push x out)))))

  (defun sleg-map-identity (slots)
    "Identity renaming ((s . s) ...) for sorted slot list SLOTS."
    (mapcar (lambda (s) (cons s s)) slots))

  (defun sleg-map-domain (m)
    "Sorted domain slot list of renaming M."
    (mapcar #'car m))

  (defun sleg-map-image (m)
    "Image slot list of renaming M in domain order."
    (mapcar #'cdr m))

  (defun sleg-map-image-set (m)
    "Sorted image slot set of renaming M."
    (sleg-sort-slots (mapcar #'cdr m)))

  (defun sleg-map-lookup (m slot)
    "Look up SLOT in renaming M, returning mapped slot or NIL."
    (let ((pair (assoc slot m :test #'eql)))
      (if pair (cdr pair) nil)))

  (defun sleg-map-sort (pairs)
    "Sort renaming alist PAIRS ascending by domain key."
    (sort (copy-list pairs) #'< :key #'car))

  (defun sleg-map-inverse (m)
    "Inverse bijection M^-1, sorted ascending by domain key."
    (sleg-map-sort (mapcar (lambda (p) (cons (cdr p) (car p))) m)))

  (defun sleg-map-compose (m1 m2)
    "Composition (M1 o M2)(k) = M1(M2(k)) for k in dom(M2)."
    (let ((out nil))
      (dolist (p m2 (nreverse out))
        (let ((v (sleg-map-lookup m1 (cdr p))))
          (unless v
            (error "sleg-map-compose: slot ~S missing in outer map ~S (inner ~S)"
                   (cdr p) m1 m2))
          (push (cons (car p) v) out)))))

  (defun sleg-map-restrict (m keep-slots)
    "Restrict renaming M to domain slots present in KEEP-SLOTS."
    (let ((out nil))
      (dolist (p m (nreverse out))
        (when (member (car p) keep-slots :test #'eql)
          (push p out)))))

  ;;; ==========================================================================
  ;;; 2. Permutation groups via incremental Schreier-Sims stabilizer chains
  ;;; ==========================================================================

  (defun sleg-perm-id (k)
    "Identity permutation vector #(0 1 ... K-1)."
    (let ((v (make-array k)))
      (dotimes (i k v)
        (setf (svref v i) i))))

  (defun sleg-perm-id-p (p)
    "True iff permutation vector P is the identity."
    (let ((k (length p)))
      (dotimes (i k t)
        (unless (= (svref p i) i)
          (return nil)))))

  (defun sleg-perm-compose (a b)
    "Permutation product (A o B)[i] = A[B[i]]."
    (let* ((k (length a))
           (r (make-array k)))
      (dotimes (i k r)
        (setf (svref r i) (svref a (svref b i))))))

  (defun sleg-perm-inv (p)
    "Inverse permutation vector P^-1."
    (let* ((k (length p))
           (r (make-array k)))
      (dotimes (i k r)
        (setf (svref r (svref p i)) i))))

  (defstruct (sleg-group (:constructor %make-sleg-group))
    (slots nil)         ; sorted list of k slot IDs
    (gens nil)          ; list of non-identity generator vectors
    (level-gens nil)    ; vector[k] of generator lists for G^(i)
    (transversals nil)  ; vector[k] of vector[k] coset representatives T_i
    (order 1))          ; cached |G|

  (defun sleg-make-group (slots)
    "Construct the trivial permutation group on sorted slot list SLOTS."
    (let* ((s (sleg-sort-slots slots))
           (k (length s))
           (lg (make-array k :initial-element nil))
           (tr (make-array k)))
      (dotimes (i k)
        (let ((ti (make-array k :initial-element nil)))
          (setf (svref ti i) (sleg-perm-id k))
          (setf (svref tr i) ti)))
      (%make-sleg-group :slots s :gens nil :level-gens lg :transversals tr :order 1)))

  (defun sleg-slot-pos (slots slot)
    "0-based index of SLOT in sorted slot list SLOTS."
    (let ((i 0))
      (dolist (s slots nil)
        (when (= s slot) (return i))
        (incf i))))

  (defun sleg-map->perm (slots m)
    "Convert bijection M : SLOTS -> SLOTS into a 0..k-1 permutation vector."
    (let* ((k (length slots))
           (p (make-array k))
           (i 0))
      (dolist (s slots p)
        (let* ((dst (sleg-map-lookup m s))
               (pos (and dst (sleg-slot-pos slots dst))))
          (unless pos
            (error "sleg-map->perm: map ~S is not a permutation of ~S" m slots))
          (setf (svref p i) pos))
        (incf i))))

  (defun sleg-perm->map (slots perm)
    "Convert 0..k-1 permutation vector PERM into a sorted slot renaming over SLOTS."
    (let* ((k (length slots))
           (sv (make-array k))
           (idx 0))
      (dolist (s slots)
        (setf (svref sv idx) s)
        (incf idx))
      (let ((out nil))
        (dotimes (i k (nreverse out))
          (push (cons (svref sv i) (svref sv (svref perm i))) out)))))

  (defun sleg-group-sift (group perm &optional (start 0))
    "Sift PERM through stabilizer chain from level START.
     Returns (values residue first-moved-level); first-moved-level is NIL iff PERM in G."
    (let* ((k (length (sleg-group-slots group)))
           (tr (sleg-group-transversals group))
           (h perm))
      (loop for i from start below k do
        (let ((p (svref h i)))
          (unless (= p i)
            (let ((u (svref (svref tr i) p)))
              (if u
                  (setq h (sleg-perm-compose (sleg-perm-inv u) h))
                  (return-from sleg-group-sift (values h i)))))))
      (values h nil)))

  (defun sleg-group-rebuild-transversal (group level)
    "Recompute orbit and coset transversal T_level of point LEVEL under level-gens[level]."
    (let* ((k (length (sleg-group-slots group)))
           (ti (make-array k :initial-element nil))
           (gens (svref (sleg-group-level-gens group) level))
           (queue (list level)))
      (setf (svref ti level) (sleg-perm-id k))
      (loop while queue do
        (let* ((pt (pop queue))
               (u (svref ti pt)))
          (dolist (g gens)
            (let ((nxt (svref g pt)))
              (unless (svref ti nxt)
                (setf (svref ti nxt) (sleg-perm-compose g u))
                (push nxt queue))))))
      (setf (svref (sleg-group-transversals group) level) ti)))

  (defun sleg-group-recompute-order (group)
    "Recompute exact group order |G| = prod_i |T_i|."
    (let* ((k (length (sleg-group-slots group)))
           (tr (sleg-group-transversals group))
           (ord 1))
      (dotimes (i k)
        (let ((ti (svref tr i))
              (cnt 0))
          (dotimes (q k)
            (when (svref ti q) (incf cnt)))
          (setq ord (* ord cnt))))
      (setf (sleg-group-order group) ord)))

  (defun sleg-group-member-p (group perm-or-map)
    "True iff permutation vector or slot map PERM-OR-MAP belongs to GROUP."
    (let ((k (length (sleg-group-slots group))))
      (if (= k 0)
          t
          (let ((perm (if (vectorp perm-or-map)
                          perm-or-map
                          (sleg-map->perm (sleg-group-slots group) perm-or-map))))
            (multiple-value-bind (res lvl) (sleg-group-sift group perm 0)
              (declare (ignore res))
              (null lvl))))))

  (defun sleg-group-add-gen (group perm-or-map)
    "Close GROUP with generator PERM-OR-MAP via incremental Schreier-Sims.
     Returns T if GROUP grew, NIL if PERM-OR-MAP was already a member."
    (let ((k (length (sleg-group-slots group))))
      (when (<= k 1)
        (return-from sleg-group-add-gen nil))
      (let ((perm (if (vectorp perm-or-map)
                      perm-or-map
                      (sleg-map->perm (sleg-group-slots group) perm-or-map))))
        (multiple-value-bind (res lvl) (sleg-group-sift group perm 0)
          (unless lvl
            (return-from sleg-group-add-gen nil))
          (let ((work (list (cons lvl res)))
                (changed nil))
            (loop while work do
              (let* ((item (pop work))
                     (w-gen (cdr item)))
                (multiple-value-bind (r2 lvl2) (sleg-group-sift group w-gen 0)
                  (when lvl2
                    (setq changed t)
                    (push r2 (sleg-group-gens group))
                    (loop for j from 0 to lvl2 do
                      (push r2 (svref (sleg-group-level-gens group) j)))
                    (loop for j from 0 to lvl2 do
                      (sleg-group-rebuild-transversal group j)
                      (let ((tj (svref (sleg-group-transversals group) j))
                            (gj (svref (sleg-group-level-gens group) j)))
                        (dotimes (q k)
                          (let ((u (svref tj q)))
                            (when u
                              (dolist (g gj)
                                (let* ((gq (svref g q))
                                       (w (svref tj gq))
                                       (sg (sleg-perm-compose (sleg-perm-inv w)
                                                              (sleg-perm-compose g u))))
                                  (multiple-value-bind (sr slvl)
                                      (sleg-group-sift group sg (1+ j))
                                    (when slvl
                                      (push (cons slvl sr) work))))))))))))))
            (when changed
              (sleg-group-recompute-order group))
            changed)))))

  (defun sleg-group-orbit-keep (group keep-slots)
    "Return largest subset of KEEP-SLOTS that is a union of GROUP-orbits.
     Any slot in the same orbit as a dropped slot is also dropped."
    (let* ((slots (sleg-group-slots group))
           (k (length slots)))
      (when (= k 0)
        (return-from sleg-group-orbit-keep nil))
      (let ((kept (make-array k :initial-element nil))
            (queue nil)
            (gens (sleg-group-gens group))
            (invs nil)
            (i 0))
        (dolist (s slots)
          (if (member s keep-slots :test #'eql)
              (setf (svref kept i) t)
              (push i queue))
          (incf i))
        (dolist (g gens)
          (push (sleg-perm-inv g) invs))
        (loop while queue do
          (let ((pt (pop queue)))
            (dolist (g gens)
              (let ((nxt (svref g pt)))
                (when (svref kept nxt)
                  (setf (svref kept nxt) nil)
                  (push nxt queue))))
            (dolist (gi invs)
              (let ((nxt (svref gi pt)))
                (when (svref kept nxt)
                  (setf (svref kept nxt) nil)
                  (push nxt queue))))))
        (let ((out nil) (idx 0))
          (dolist (s slots (nreverse out))
            (when (svref kept idx) (push s out))
            (incf idx))))))

  (defun sleg-group-restrict (group kept-slots)
    "Restrict GROUP to orbit-closed subset KEPT-SLOTS."
    (let* ((old-slots (sleg-group-slots group))
           (new-g (sleg-make-group kept-slots)))
      (dolist (gen (sleg-group-gens group) new-g)
        (let* ((gm (sleg-perm->map old-slots gen))
               (rm (sleg-map-restrict gm kept-slots)))
          (sleg-group-add-gen new-g rm)))))

  (defun sleg-group-conjugate (group bridge)
    "Conjugate GROUP over im(BRIDGE) to dom(BRIDGE): g -> bridge^-1 o g o bridge."
    (let* ((src-slots (sleg-group-slots group))
           (dst-slots (sleg-map-domain bridge))
           (binv (sleg-map-inverse bridge))
           (new-g (sleg-make-group dst-slots)))
      (dolist (gen (sleg-group-gens group) new-g)
        (let* ((gm (sleg-perm->map src-slots gen))
               (conj (sleg-map-compose binv (sleg-map-compose gm bridge))))
          (sleg-group-add-gen new-g conj)))))

  (defun sleg-group-elements (group &optional max-elems)
    "Return list of slot maps for elements of GROUP (up to MAX-ELEMS if non-NIL)."
    (let* ((slots (sleg-group-slots group))
           (k (length slots)))
      (when (= k 0)
        (return-from sleg-group-elements (list nil)))
      (let* ((tr (sleg-group-transversals group))
             (acc (list (sleg-perm-id k))))
        (dotimes (i k)
          (let ((ti (svref tr i))
                (reps nil))
            (dotimes (q k)
              (when (svref ti q)
                (push (svref ti q) reps)))
            (setq reps (nreverse reps))
            (let ((next nil)
                  (cnt 0))
              (block build-level
                (dolist (p acc)
                  (dolist (u reps)
                    (push (sleg-perm-compose p u) next)
                    (incf cnt)
                    (when (and max-elems (>= cnt max-elems))
                      (return-from build-level)))))
              (setq acc (nreverse next)))))
        (mapcar (lambda (p) (sleg-perm->map slots p)) acc))))

  ;;; ==========================================================================
  ;;; 3. Core data structures: applied ids, e-classes, e-graph
  ;;; ==========================================================================

  (defstruct (sleg-app (:constructor make-sleg-app (id map)))
    (id 0)
    (map nil))

  (defstruct (sleg-class (:constructor %make-sleg-class))
    (id 0)
    (slots nil)
    (group nil)
    (nodes nil)    ; equal hash-table: shape -> ren (dom(ren)=slots(shape), slots subseteq im(ren))
    (parents nil)) ; eql hash-table: parent leader cid -> t

  (defstruct (sleg (:constructor %make-sleg))
    (next-id 1)
    (next-slot 0)
    (uf nil)             ; eql hash-table: cid -> sleg-app
    (classes nil)        ; eql hash-table: cid -> sleg-class
    (hashcons nil)       ; equal hash-table: shape -> leader-cid
    (dirty nil)          ; eql hash-table: cid -> t (parents need repair)
    (self-repair nil)    ; eql hash-table: cid -> t (class itself needs repair)
    (free-slots nil)     ; equal hash-table: symbol -> slot integer
    (slot-names nil)     ; eql hash-table: slot integer -> symbol
    (max-sym-enum 4096)  ; upper bound on child-symmetry cartesian enumeration during canonicalization
    (max-group-enum 256) ; upper bound on per-class symmetry enumeration during e-matching
    (canon-truncations 0)  ; count of canonicalizations that exceeded max-sym-enum
    (ematch-truncations 0)) ; count of e-match class enumerations that exceeded max-group-enum

  (defun make-sleg (&key (max-sym-enum 4096) (max-group-enum 256))
    "Create an empty build-time slotted e-graph."
    (%make-sleg
     :next-id 1
     :next-slot 0
     :uf (make-hash-table :test 'eql)
     :classes (make-hash-table :test 'eql)
     :hashcons (make-hash-table :test 'equal)
     :dirty (make-hash-table :test 'eql)
     :self-repair (make-hash-table :test 'eql)
     :free-slots (make-hash-table :test 'equal)
     :slot-names (make-hash-table :test 'eql)
     :max-sym-enum max-sym-enum
     :max-group-enum max-group-enum
     :canon-truncations 0
     :ematch-truncations 0))

  (defun sleg-fresh-slot (eg)
    "Allocate a fresh integer slot ID in EG."
    (let ((s (sleg-next-slot eg)))
      (setf (sleg-next-slot eg) (1+ s))
      s))

  (defun sleg-free-slot-for (eg sym)
    "Return (or allocate) the public free slot ID associated with symbol SYM."
    (or (gethash sym (sleg-free-slots eg))
        (let ((s (sleg-fresh-slot eg)))
          (setf (gethash sym (sleg-free-slots eg)) s
                (gethash s (sleg-slot-names eg)) sym)
          s)))

  (defun sleg-app->arg (app)
    "Convert sleg-app or (:app id map) into canonical e-node child (:app id map)."
    (cond ((sleg-app-p app) (list :app (sleg-app-id app) (sleg-app-map app)))
          ((and (consp app) (eq (car app) :app)) app)
          (t (error "sleg-app->arg: invalid applied id ~S" app))))

  (defun sleg-arg->app (arg)
    "Convert (:app id map) or sleg-app into a sleg-app struct."
    (cond ((sleg-app-p arg) arg)
          ((and (consp arg) (eq (car arg) :app)) (make-sleg-app (second arg) (third arg)))
          (t (error "sleg-arg->app: invalid applied arg ~S" arg))))

  (defun sleg-id-app (eg cid)
    "Return identity applied id (id_slots(cid) * cid) for class CID."
    (let ((cls (gethash cid (sleg-classes eg))))
      (unless cls
        (error "sleg-id-app: unknown e-class id ~S" cid))
      (make-sleg-app cid (sleg-map-identity (sleg-class-slots cls)))))

  (defun sleg-find (eg app)
    "Path-compressing slotted union-find returning a canonical leader sleg-app."
    (let* ((a (sleg-arg->app app))
           (uf (sleg-uf eg))
           (id (sleg-app-id a))
           (m (sleg-app-map a))
           (path nil))
      (loop
        (let* ((entry (gethash id uf))
               (next-id (sleg-app-id entry))
               (next-m (sleg-app-map entry)))
          (if (and (= next-id id)
                   (= (length m) (length next-m)))
              (progn
                (when path
                  (let ((acc (sleg-map-identity (sleg-class-slots (gethash id (sleg-classes eg))))))
                    (dolist (step path)
                      (setq acc (sleg-map-compose (cdr step) acc))
                      (setf (gethash (car step) uf) (make-sleg-app id acc)))))
                (return (make-sleg-app id m)))
              (progn
                (unless (= next-id id)
                  (push (cons id next-m) path))
                (setq m (sleg-map-compose m next-m)
                      id next-id)))))))

  (defun sleg-find-id (eg cid)
    "Return canonical leader e-class ID for CID."
    (sleg-app-id (sleg-find eg (sleg-id-app eg cid))))

  (defun sleg-leader-p (eg cid)
    "True iff e-class CID is currently a union-find leader."
    (let ((entry (gethash cid (sleg-uf eg))))
      (and entry (= (sleg-app-id entry) cid))))

  (defun sleg-class-of (eg id-or-app)
    "Return canonical leader sleg-class struct for ID-OR-APP."
    (let ((cid (if (sleg-app-p id-or-app)
                   (sleg-app-id (sleg-find eg id-or-app))
                   (sleg-find-id eg id-or-app))))
      (gethash cid (sleg-classes eg))))

  (defun sleg-app-slots (eg app)
    "Sorted public slot set of applied id APP after union-find normalization."
    (sleg-map-image-set (sleg-app-map (sleg-find eg app))))

  (defun sleg-equiv-p (eg app1 app2)
    "True iff APP1 and APP2 are equivalent modulo union-find and symmetry group G."
    (let* ((a1 (sleg-find eg app1))
           (a2 (sleg-find eg app2))
           (id1 (sleg-app-id a1))
           (id2 (sleg-app-id a2)))
      (unless (= id1 id2)
        (return-from sleg-equiv-p nil))
      (let* ((m1 (sleg-app-map a1))
             (m2 (sleg-app-map a2))
             (im1 (sleg-map-image-set m1))
             (im2 (sleg-map-image-set m2)))
        (unless (equal im1 im2)
          (return-from sleg-equiv-p nil))
        (let* ((cls (gethash id1 (sleg-classes eg)))
               (perm-map (sleg-map-compose (sleg-map-inverse m2) m1)))
          (sleg-group-member-p (sleg-class-group cls) perm-map)))))

  ;;; ==========================================================================
  ;;; 4. E-node inspection, ordering, and canonical shape computation
  ;;; ==========================================================================

  (defun sleg-node-bound-slots (node)
    "Sorted list of slots bound by (:bind s) arguments in e-node NODE."
    (let ((out nil))
      (dolist (arg (cdr node))
        (when (and (consp arg) (eq (car arg) :bind))
          (push (second arg) out)))
      (sleg-sort-slots out)))

  (defun sleg-node-public-slots (node)
    "Sorted list of public (free) slots of e-node NODE: used \\ bound."
    (let ((bound (sleg-node-bound-slots node))
          (used nil))
      (dolist (arg (cdr node))
        (case (car arg)
          (:slot (push (second arg) used))
          (:app (dolist (p (third arg))
                  (push (cdr p) used)))
          (t nil)))
      (sleg-slot-set-diff (sleg-sort-slots used) bound)))

  (defun sleg-apply-ren-to-node (eg ren node)
    "Apply public slot renaming REN to e-node NODE with capture-avoiding fresh binders.
     Any public slot of NODE not in dom(REN) receives a fresh slot."
    (let ((bound (sleg-node-bound-slots node))
          (bind-map nil)
          (extra-map nil))
      (dolist (b bound)
        (push (cons b (sleg-fresh-slot eg)) bind-map))
      (labels ((subst-slot (s)
                 (let ((bp (assoc s bind-map :test #'eql)))
                   (if bp
                       (cdr bp)
                       (let ((rp (assoc s ren :test #'eql)))
                         (if rp
                             (cdr rp)
                             (let ((ep (assoc s extra-map :test #'eql)))
                               (if ep
                                   (cdr ep)
                                   (let ((f (sleg-fresh-slot eg)))
                                     (push (cons s f) extra-map)
                                     f)))))))))
        (cons (car node)
              (mapcar (lambda (arg)
                        (case (car arg)
                          (:slot (list :slot (subst-slot (second arg))))
                          (:bind (list :bind (subst-slot (second arg))))
                          (:const arg)
                          (:app (list :app (second arg)
                                      (mapcar (lambda (p) (cons (car p) (subst-slot (cdr p))))
                                              (third arg))))
                          (t (error "sleg-apply-ren-to-node: bad arg ~S" arg))))
                      (cdr node))))))

  (defun sleg-term-rank (x)
    (cond ((integerp x) 0)
          ((symbolp x) 1)
          ((stringp x) 2)
          ((consp x) 3)
          (t 4)))

  (defun sleg-term-cmp (a b)
    "Three-way total order (-1, 0, +1) on arbitrary Lisp constants/atoms."
    (if (equal a b)
        0
        (let ((ra (sleg-term-rank a))
              (rb (sleg-term-rank b)))
          (cond ((< ra rb) -1)
                ((> ra rb) 1)
                ((= ra 0) (if (< a b) -1 1))
                ((= ra 1)
                 (let ((na (symbol-name a)) (nb (symbol-name b)))
                   (cond ((string< na nb) -1)
                         ((string< nb na) 1)
                         (t (let ((pa (if (symbol-package a) (package-name (symbol-package a)) ""))
                                  (pb (if (symbol-package b) (package-name (symbol-package b)) "")))
                              (cond ((string< pa pb) -1)
                                    ((string< pb pa) 1)
                                    (t 0)))))))
                ((= ra 2) (if (string< a b) -1 1))
                ((= ra 3)
                 (let ((c (sleg-term-cmp (car a) (car b))))
                   (if (/= c 0) c (sleg-term-cmp (cdr a) (cdr b)))))
                (t (let ((sa (format nil "~S" a)) (sb (format nil "~S" b)))
                     (cond ((string< sa sb) -1)
                           ((string< sb sa) 1)
                           (t 0))))))))

  (defun sleg-arg-rank (arg)
    (case (car arg)
      (:slot 0)
      (:bind 1)
      (:const 2)
      (:app 3)
      (t 4)))

  (defun sleg-map-cmp (m1 m2)
    "Three-way lexicographical order on two sorted slot renamings."
    (loop
      (cond ((and (null m1) (null m2)) (return 0))
            ((null m1) (return -1))
            ((null m2) (return 1))
            (t (let ((k1 (caar m1)) (k2 (caar m2))
                     (v1 (cdar m1)) (v2 (cdar m2)))
                 (cond ((< k1 k2) (return -1))
                       ((> k1 k2) (return 1))
                       ((< v1 v2) (return -1))
                       ((> v1 v2) (return 1))
                       (t (setq m1 (cdr m1) m2 (cdr m2)))))))))

  (defun sleg-arg-cmp (a b)
    "Three-way lexicographical order on two canonical e-node arguments."
    (let ((ra (sleg-arg-rank a))
          (rb (sleg-arg-rank b)))
      (cond ((< ra rb) -1)
            ((> ra rb) 1)
            ((or (= ra 0) (= ra 1))
             (cond ((< (second a) (second b)) -1)
                   ((> (second a) (second b)) 1)
                   (t 0)))
            ((= ra 2) (sleg-term-cmp (second a) (second b)))
            ((= ra 3)
             (cond ((< (second a) (second b)) -1)
                   ((> (second a) (second b)) 1)
                   (t (sleg-map-cmp (third a) (third b)))))
            (t 0))))

  (defun sleg-node-cmp (n1 n2)
    "Three-way lexicographical order on two canonicalized e-nodes."
    (let ((oc (sleg-term-cmp (car n1) (car n2))))
      (if (/= oc 0)
          oc
          (let ((a1 (cdr n1)) (a2 (cdr n2)))
            (loop
              (cond ((and (null a1) (null a2)) (return 0))
                    ((null a1) (return -1))
                    ((null a2) (return 1))
                    (t (let ((ac (sleg-arg-cmp (car a1) (car a2))))
                         (if (/= ac 0)
                             (return ac)
                             (setq a1 (cdr a1) a2 (cdr a2)))))))))))

  (defun sleg-alpha-canon (op args bound-slots)
    "Alpha-canonicalize e-node (OP . ARGS) left-to-right to canonical slots 0, 1, 2, ...
     Returns (values shape ren) where dom(ren) = slots(shape) and im(ren) = public slots."
    (let ((old->canon nil)
          (next 0)
          (new-args nil))
      (labels ((canon-slot (s)
                 (let ((hit (assoc s old->canon :test #'eql)))
                   (if hit
                       (cdr hit)
                       (let ((c next))
                         (incf next)
                         (push (cons s c) old->canon)
                         c)))))
        (dolist (arg args)
          (case (car arg)
            (:slot (push (list :slot (canon-slot (second arg))) new-args))
            (:bind (push (list :bind (canon-slot (second arg))) new-args))
            (:const (push arg new-args))
            (:app (push (list :app (second arg)
                              (mapcar (lambda (p) (cons (car p) (canon-slot (cdr p))))
                                      (third arg)))
                        new-args))
            (t (error "sleg-alpha-canon: bad arg ~S" arg)))))
      (let ((ren nil))
        (dolist (pair old->canon)
          (unless (member (car pair) bound-slots :test #'eql)
            (push (cons (cdr pair) (car pair)) ren)))
        (values (cons op (nreverse new-args))
                (sleg-map-sort ren)))))

  (defun sleg-canonicalize-node (eg node)
    "Canonicalize e-node NODE via union-find, alpha-renaming, and child symmetry minimization.
     Returns (values best-shape best-ren extra-rens), where extra-rens lists every other
     public renaming that also achieved BEST-SHAPE (inducing symmetries on the parent class)."
    (let* ((op (car node))
           (norm-args (mapcar (lambda (arg)
                                (cond ((sleg-app-p arg)
                                       (let ((f (sleg-find eg arg)))
                                         (list :app (sleg-app-id f) (sleg-app-map f))))
                                      ((and (consp arg) (eq (car arg) :app))
                                       (let ((f (sleg-find eg (make-sleg-app (second arg) (third arg)))))
                                         (list :app (sleg-app-id f) (sleg-app-map f))))
                                      (t arg)))
                              (cdr node)))
           (bound (sleg-node-bound-slots (cons op norm-args)))
           (sym-children nil)
           (prod 1)
           (max-enum (sleg-max-sym-enum eg)))
      ;; Identify child positions whose e-classes have non-trivial symmetry groups
      (let ((idx 0))
        (dolist (arg norm-args)
          (when (eq (car arg) :app)
            (let* ((cls (gethash (second arg) (sleg-classes eg)))
                   (ord (sleg-group-order (sleg-class-group cls))))
              (when (> ord 1)
                (push (list idx cls (third arg)) sym-children)
                (setq prod (* prod ord)))))
          (incf idx)))
      (setq sym-children (nreverse sym-children))
      ;; Fast path: no child has non-trivial symmetries
      (when (null sym-children)
        (multiple-value-bind (sh ren) (sleg-alpha-canon op norm-args bound)
          (return-from sleg-canonicalize-node (values sh ren nil))))
      ;; Evaluate candidate argument vectors under child symmetry groups
      (let ((best-shape nil)
            (best-ren nil)
            (extra-rens nil)
            (arg-vec (coerce norm-args 'vector)))
        (labels ((consider (cur-args)
                   (multiple-value-bind (sh ren) (sleg-alpha-canon op cur-args bound)
                     (cond ((null best-shape)
                            (setq best-shape sh best-ren ren extra-rens nil)
                            :better)
                           (t
                            (let ((cmp (sleg-node-cmp sh best-shape)))
                              (cond ((< cmp 0)
                                     (setq best-shape sh best-ren ren extra-rens nil)
                                     :better)
                                    ((= cmp 0)
                                     (unless (or (equal ren best-ren)
                                                 (member ren extra-rens :test #'equal))
                                       (push ren extra-rens))
                                     :equal)
                                    (t :worse))))))))
          (if (<= prod max-enum)
              ;; Exact brute-force over the full product of child symmetry groups
              (let ((child-elems (mapcar (lambda (sc)
                                           (list (first sc)
                                                 (second sc)
                                                 (third sc)
                                                 (sleg-group-elements (sleg-class-group (second sc)))))
                                         sym-children)))
                (labels ((dfs (rem)
                           (if (null rem)
                               (consider (coerce arg-vec 'list))
                               (let* ((cur (car rem))
                                      (pos (first cur))
                                      (cid (sleg-class-id (second cur)))
                                      (base-m (third cur))
                                      (elems (fourth cur)))
                                 (dolist (g elems)
                                   (setf (svref arg-vec pos)
                                         (list :app cid (sleg-map-compose base-m g)))
                                   (dfs (cdr rem)))))))
                  (dfs child-elems)))
              ;; Bounded coordinate descent retaining winning permutations per child
              (progn
                (incf (sleg-canon-truncations eg))
                (let ((budget max-enum))
                  (consider (coerce arg-vec 'list))
                  (decf budget)
                  (loop while (> budget 0) do
                    (let ((pass-improved nil))
                      (dolist (sc sym-children)
                        (when (<= budget 0) (return))
                        (let* ((pos (first sc))
                               (cid (sleg-class-id (second sc)))
                               (base-m (third sc))
                               (best-arg (svref arg-vec pos))
                               (elems (sleg-group-elements (sleg-class-group (second sc)) budget)))
                          (dolist (g elems)
                            (when (<= budget 0) (return))
                            (let ((cand (list :app cid (sleg-map-compose base-m g))))
                              (setf (svref arg-vec pos) cand)
                              (when (eq (consider (coerce arg-vec 'list)) :better)
                                (setq best-arg cand
                                      pass-improved t))
                              (decf budget)))
                          (setf (svref arg-vec pos) best-arg)))
                      (unless pass-improved (return))))))))
        (values best-shape best-ren (nreverse extra-rens)))))

  ;;; ==========================================================================
  ;;; 5. E-graph mutation: add, shrink, union, and congruence rebuilding
  ;;; ==========================================================================

  (defun sleg-mark-dirty (eg cid)
    (setf (gethash cid (sleg-dirty eg)) t))

  (defun sleg-mark-self-repair (eg cid)
    (setf (gethash cid (sleg-self-repair eg)) t))

  (defun sleg-register-parents (eg parent-cid shape)
    "Record PARENT-CID as a parent of every child leader referenced by SHAPE."
    (dolist (arg (cdr shape))
      (when (eq (car arg) :app)
        (let ((child-cls (gethash (second arg) (sleg-classes eg))))
          (when child-cls
            (setf (gethash parent-cid (sleg-class-parents child-cls)) t))))))

  (defun sleg-shrink-class (eg cid keep-slots)
    "Shrink leader class CID's public slots to orbit-closed subset of KEEP-SLOTS.
     Returns T if slots shrank, NIL otherwise."
    (let* ((cls (gethash cid (sleg-classes eg)))
           (old-slots (sleg-class-slots cls))
           (new-slots (sleg-group-orbit-keep (sleg-class-group cls) keep-slots)))
      (when (= (length new-slots) (length old-slots))
        (return-from sleg-shrink-class nil))
      (setf (sleg-class-slots cls) new-slots
            (sleg-class-group cls) (sleg-group-restrict (sleg-class-group cls) new-slots)
            (gethash cid (sleg-uf eg)) (make-sleg-app cid (sleg-map-identity new-slots)))
      (sleg-mark-dirty eg cid)
      t))

  (defun sleg-add-node (eg node)
    "Intern e-node NODE = (op . args) into EG and return canonical sleg-app."
    (multiple-value-bind (shape ren extra-rens) (sleg-canonicalize-node eg node)
      (let ((hit (gethash shape (sleg-hashcons eg))))
        (when hit
          (let* ((cid (sleg-find-id eg hit))
                 (cls (gethash cid (sleg-classes eg)))
                 (ren-c (gethash shape (sleg-class-nodes cls) :missing)))
            (unless (eq ren-c :missing)
              ;; Map slots(cls) -> slots(shape) -> slots(node)
              (let* ((inv-c (sleg-map-restrict (sleg-map-inverse ren-c)
                                               (sleg-class-slots cls)))
                     (m (sleg-map-compose ren inv-c)))
                (return-from sleg-add-node (sleg-find eg (make-sleg-app cid m)))))))
        ;; Allocate new e-class
        (let* ((cid (sleg-next-id eg))
               (pub-slots (sleg-map-domain ren))
               (nodes (make-hash-table :test 'equal))
               (parents (make-hash-table :test 'eql))
               (id-map (sleg-map-identity pub-slots))
               (cls (%make-sleg-class
                     :id cid
                     :slots pub-slots
                     :group (sleg-make-group pub-slots)
                     :nodes nodes
                     :parents parents)))
          (setf (sleg-next-id eg) (1+ cid)
                (gethash cid (sleg-classes eg)) cls
                (gethash cid (sleg-uf eg)) (make-sleg-app cid id-map)
                (gethash shape nodes) id-map
                (gethash shape (sleg-hashcons eg)) cid)
          (sleg-register-parents eg cid shape)
          ;; Apply any symmetries discovered during canonicalization
          (when extra-rens
            (let ((ren-inv (sleg-map-inverse ren)))
              (dolist (er extra-rens)
                (let ((perm-map (sleg-map-compose ren-inv er)))
                  (sleg-union eg (make-sleg-app cid perm-map) (make-sleg-app cid id-map))))))
          (sleg-find eg (make-sleg-app cid ren))))))

  (defun sleg-union (eg app1 app2)
    "Record equivalence APP1 == APP2 in EG:
       1. Intersect public slots (closing redundant slots under G-orbits).
       2. If leaders coincide, grow the class's symmetry group G.
       3. Otherwise merge the smaller class into the larger with bridged renamings.
     Returns T if any change occurred (shrink, symmetry growth, or merge)."
    (let ((changed nil))
      (loop
        (let* ((a1 (sleg-find eg app1))
               (a2 (sleg-find eg app2))
               (id1 (sleg-app-id a1))
               (id2 (sleg-app-id a2))
               (m1 (sleg-app-map a1))
               (m2 (sleg-app-map a2))
               (im1 (sleg-map-image-set m1))
               (im2 (sleg-map-image-set m2)))
          (if (not (equal im1 im2))
              ;; Step 1: Shrink non-common slots (and their G-orbits) until im(m1) = im(m2)
              (let* ((common (sleg-slot-set-inter im1 im2))
                     (keep1 (let ((k nil))
                              (dolist (p m1 (nreverse k))
                                (when (member (cdr p) common :test #'eql)
                                  (push (car p) k)))))
                     (keep2 (let ((k nil))
                              (dolist (p m2 (nreverse k))
                                (when (member (cdr p) common :test #'eql)
                                  (push (car p) k)))))
                     (s1 (sleg-shrink-class eg id1 keep1))
                     (s2 (if (= id1 id2) nil (sleg-shrink-class eg id2 keep2))))
                (when (or s1 s2) (setq changed t))
                (unless (or s1 s2)
                  (error "sleg-union: slot intersection failed to converge (~S vs ~S)" a1 a2)))
              ;; Now im(m1) = im(m2)
              (cond
                ;; Step 2: Same leader -> add symmetry m2^-1 o m1 to G(id1)
                ((= id1 id2)
                 (let* ((cls (gethash id1 (sleg-classes eg)))
                        (perm-map (sleg-map-compose (sleg-map-inverse m2) m1)))
                   (when (sleg-group-add-gen (sleg-class-group cls) perm-map)
                     (sleg-mark-dirty eg id1)
                     (setq changed t)))
                 (return changed))
                ;; Step 3: Distinct leaders -> merge id2 into id1
                (t
                 (let ((c1 (gethash id1 (sleg-classes eg)))
                       (c2 (gethash id2 (sleg-classes eg))))
                   ;; Union-by-size: keep the class with more e-nodes as leader
                   (when (< (hash-table-count (sleg-class-nodes c1))
                            (hash-table-count (sleg-class-nodes c2)))
                     (rotatef id1 id2)
                     (rotatef m1 m2)
                     (rotatef c1 c2))
                   ;; bridge : slots(id1) -> slots(id2) with m2 o bridge = m1
                   (let* ((bridge (sleg-map-compose (sleg-map-inverse m2) m1))
                          (bridge-inv (sleg-map-inverse bridge))
                          (s1 (sleg-class-slots c1))
                          (s2 (sleg-class-slots c2))
                          (extra-unions nil))
                     ;; Point UF[id2] -> bridge * id1
                     (setf (gethash id2 (sleg-uf eg)) (make-sleg-app id1 bridge))
                     ;; Conjugate G(id2) into G(id1)
                     (let ((conj-g (sleg-group-conjugate (sleg-class-group c2) bridge)))
                       (dolist (gen (sleg-group-gens conj-g))
                         (sleg-group-add-gen (sleg-class-group c1) gen)))
                     ;; Move e-nodes from c2 into c1, transporting renamings across bridge^-1
                     (let ((n1 (sleg-class-nodes c1))
                           (n2 (sleg-class-nodes c2))
                           (hc (sleg-hashcons eg))
                           (moved (> (hash-table-count (sleg-class-nodes c2)) 0)))
                       (maphash
                        (lambda (sh ren2)
                          ;; Transport ren2 : slots(sh) -> im(ren2) supseteq s2 into c1's slots
                          (let ((ren1 nil))
                            (dolist (p ren2)
                              (let ((dst (cdr p)))
                                (if (member dst s2 :test #'eql)
                                    (push (cons (car p) (sleg-map-lookup bridge-inv dst)) ren1)
                                    (push (cons (car p) (sleg-fresh-slot eg)) ren1))))
                            (setq ren1 (nreverse ren1))
                            (let ((existing (gethash sh n1 :missing)))
                              (if (not (eq existing :missing))
                                  ;; Same shape already in c1: record induced symmetry/redundancy
                                  (let* ((sigma (sleg-map-compose ren1 (sleg-map-inverse existing)))
                                         (sig-m (sleg-map-restrict sigma s1)))
                                    (push sig-m extra-unions))
                                  (progn
                                    (setf (gethash sh n1) ren1
                                          (gethash sh hc) id1))))))
                        n2)
                       (clrhash n2)
                       (when moved
                         (sleg-mark-self-repair eg id1)))
                     ;; Merge parent sets
                     (let ((p1 (sleg-class-parents c1))
                           (p2 (sleg-class-parents c2)))
                       (maphash (lambda (pid v)
                                  (declare (ignore v))
                                  (setf (gethash pid p1) t))
                                p2)
                       (clrhash p2))
                     (sleg-mark-dirty eg id1)
                     (setq changed t)
                     ;; Apply any symmetries from colliding shapes
                     (dolist (sig-m extra-unions)
                       (sleg-union eg (make-sleg-app id1 sig-m) (sleg-id-app eg id1)))
                     (return changed))))))))))

  (defun sleg-repair-class (eg pid)
    "Repair all e-node shapes in leader class PID after child updates."
    (unless (sleg-leader-p eg pid)
      (sleg-mark-self-repair eg (sleg-find-id eg pid))
      (return-from sleg-repair-class nil))
    (let* ((cls (gethash pid (sleg-classes eg)))
           (nodes (sleg-class-nodes cls))
           (hc (sleg-hashcons eg))
           (snapshot nil))
      (maphash (lambda (sh ren) (push (cons sh ren) snapshot)) nodes)
      (dolist (entry snapshot)
        ;; Stop if a prior collision in this loop merged PID into another leader;
        ;; schedule the absorbing leader for self-repair so moved nodes are repaired.
        (unless (sleg-leader-p eg pid)
          (sleg-mark-self-repair eg (sleg-find-id eg pid))
          (return-from sleg-repair-class nil))
        (let* ((old-sh (car entry))
               (old-ren (cdr entry)))
          ;; Verify old-sh is still present in PID (could have been replaced earlier)
          (let ((cur-ren (gethash old-sh nodes :missing)))
          (when (and (not (eq cur-ren :missing)) (equal cur-ren old-ren))
            (let ((hydrated (sleg-apply-ren-to-node eg old-ren old-sh)))
              (multiple-value-bind (new-sh new-ren extra-rens)
                  (sleg-canonicalize-node eg hydrated)
                (let* ((changed-shape (not (equal new-sh old-sh)))
                       (changed-ren (not (equal new-ren old-ren)))
                       (hc-owner (gethash new-sh hc))
                       (hc-leader (and hc-owner (sleg-find-id eg hc-owner)))
                       (collision (and hc-leader (/= hc-leader pid)))
                       (cur-slots (sleg-class-slots cls))
                       (new-im (sleg-map-image-set new-ren))
                       (lost-slot (some (lambda (s) (not (member s new-im :test #'eql))) cur-slots)))
                  (when (or changed-shape changed-ren extra-rens collision lost-slot)
                    ;; Remove old entry first
                    (remhash old-sh nodes)
                    (when (eql (gethash old-sh hc) pid)
                      (remhash old-sh hc))
                    ;; 1. Propagate redundant slot loss up to PID
                    (when lost-slot
                      (sleg-shrink-class eg pid (sleg-slot-set-inter cur-slots new-im)))
                    ;; 2. Propagate induced symmetries from child symmetries
                    (when extra-rens
                      (dolist (er extra-rens)
                        (let* ((sigma (sleg-map-compose new-ren (sleg-map-inverse er)))
                               (sig-m (sleg-map-restrict sigma (sleg-class-slots cls))))
                          (sleg-union eg (make-sleg-app pid sig-m) (sleg-id-app eg pid)))))
                    ;; 3. Re-insert new-sh or resolve hashcons collision
                    (let* ((owner (gethash new-sh hc))
                           (owner-leader (and owner (sleg-find-id eg owner))))
                      (cond
                        ((null owner-leader)
                         (setf (gethash new-sh nodes) new-ren
                               (gethash new-sh hc) pid)
                         (sleg-register-parents eg pid new-sh))
                        ((= owner-leader pid)
                         (let ((prev-ren (gethash new-sh nodes :missing)))
                           (if (not (eq prev-ren :missing))
                               ;; Internal shape collision inside PID -> induced symmetry/redundancy
                               (let* ((sigma (sleg-map-compose new-ren (sleg-map-inverse prev-ren)))
                                      (sig-m (sleg-map-restrict sigma (sleg-class-slots cls))))
                                 (sleg-union eg (make-sleg-app pid sig-m) (sleg-id-app eg pid)))
                               (progn
                                 (setf (gethash new-sh nodes) new-ren
                                       (gethash new-sh hc) pid)
                                 (sleg-register-parents eg pid new-sh)))))
                        (t
                         ;; Cross-class congruence collision between PID and OWNER-LEADER
                         (let* ((qcls (gethash owner-leader (sleg-classes eg)))
                                (qren (gethash new-sh (sleg-class-nodes qcls) :missing)))
                           (if (not (eq qren :missing))
                               (let* ((mp (sleg-map-restrict (sleg-map-inverse new-ren)
                                                             (sleg-class-slots cls)))
                                      (mq (sleg-map-restrict (sleg-map-inverse qren)
                                                             (sleg-class-slots qcls))))
                                 (sleg-union eg
                                             (make-sleg-app pid mp)
                                             (make-sleg-app owner-leader mq)))
                               (progn
                                 (setf (gethash new-sh nodes) new-ren
                                       (gethash new-sh hc) pid)
                                 (sleg-register-parents eg pid new-sh)))))))))))))))))

  (defun sleg-rebuild (eg)
    "Restore congruence, slot-shrinking, and symmetry invariants to a fixed point."
    (loop while (or (> (hash-table-count (sleg-dirty eg)) 0)
                    (> (hash-table-count (sleg-self-repair eg)) 0)) do
      (let ((batch nil)
            (repair-set (make-hash-table :test 'eql)))
        (maphash (lambda (cid v)
                   (declare (ignore v))
                   (push cid batch))
                 (sleg-dirty eg))
        (clrhash (sleg-dirty eg))
        (maphash (lambda (cid v)
                   (declare (ignore v))
                   (setf (gethash (sleg-find-id eg cid) repair-set) t))
                 (sleg-self-repair eg))
        (clrhash (sleg-self-repair eg))
        (dolist (cid batch)
          (let* ((lead (sleg-find-id eg cid))
                 (cls (gethash lead (sleg-classes eg))))
            ;; Collect all parents of lead (and original cid if distinct)
            (maphash (lambda (pid v)
                       (declare (ignore v))
                       (setf (gethash (sleg-find-id eg pid) repair-set) t))
                     (sleg-class-parents cls))
            (when (/= lead cid)
              (let ((old-cls (gethash cid (sleg-classes eg))))
                (when old-cls
                  (maphash (lambda (pid v)
                             (declare (ignore v))
                             (setf (gethash (sleg-find-id eg pid) repair-set) t))
                           (sleg-class-parents old-cls)))))))
        (let ((parents nil))
          (maphash (lambda (pid v)
                     (declare (ignore v))
                     (push pid parents))
                   repair-set)
          (setq parents (sort parents #'<))
          (dolist (pid parents)
            (sleg-repair-class eg pid)))))
    eg)

  (defun sleg-stats (eg)
    "Return summary plist (:leaders L :classes C :nodes N :max-group-order G
     :canon-truncations CT :ematch-truncations ET)."
    (let ((leaders 0)
          (total-classes (hash-table-count (sleg-classes eg)))
          (nodes 0)
          (max-ord 1))
      (maphash (lambda (cid cls)
                 (when (sleg-leader-p eg cid)
                   (incf leaders)
                   (incf nodes (hash-table-count (sleg-class-nodes cls)))
                   (let ((ord (sleg-group-order (sleg-class-group cls))))
                     (when (> ord max-ord) (setq max-ord ord)))))
               (sleg-classes eg))
      (list :leaders leaders
            :classes total-classes
            :nodes nodes
            :max-group-order max-ord
            :canon-truncations (sleg-canon-truncations eg)
            :ematch-truncations (sleg-ematch-truncations eg))))

  ;;; ==========================================================================
  ;;; 6. S-expression front-end (sleg-add-expr)
  ;;; ==========================================================================

  (defun sleg-sym-named-p (x name)
    (and (symbolp x) (string= (symbol-name x) name)))

  (defun sleg-const-atom-p (x)
    (or (numberp x) (stringp x) (keywordp x) (null x) (eq x t)))

  (defun sleg-add-expr (eg expr &optional bound-env)
    "Lower Lisp S-expression EXPR with binders into EG and return canonical sleg-app.
     Supported special forms:
       (lam x body)          - lambda binder binding x in body
       (let (x rhs) body)    - let binder (rhs in outer scope, x bound in body)
       (theta (x init) body) - loop/theta binder (init in outer scope, x bound in body)
       (:const val)          - explicit constant value
       (var x)               - variable reference
       ((fn-expr) arg ...)   - curried application via APP
       (op arg ...)          - operator application (or APP if OP is a bound variable)"
    (cond
      ((and (symbolp expr) (assoc expr bound-env :test #'eq))
       (sleg-add-node eg (list 'var (list :slot (cdr (assoc expr bound-env :test #'eq))))))
      ((sleg-const-atom-p expr)
       (sleg-add-node eg (list 'const (list :const expr))))
      ((symbolp expr)
       (sleg-add-node eg (list 'var (list :slot (sleg-free-slot-for eg expr)))))
      ((consp expr)
       (let ((head (car expr))
             (args (cdr expr)))
         (cond
           ;; Explicit (:const v)
           ((eq head :const)
            (sleg-add-node eg (list 'const (list :const (first args)))))
           ;; Explicit (var x)
           ((sleg-sym-named-p head "VAR")
            (let* ((sym (first args))
                   (b (assoc sym bound-env :test #'eq)))
              (sleg-add-node eg (list 'var (list :slot (if b (cdr b) (sleg-free-slot-for eg sym)))))))
           ;; (lam x body)
           ((sleg-sym-named-p head "LAM")
            (let* ((var (first args))
                   (body (second args))
                   (slot (sleg-fresh-slot eg))
                   (body-app (sleg-add-expr eg body (cons (cons var slot) bound-env))))
              (sleg-add-node eg (list 'lam (list :bind slot) (sleg-app->arg body-app)))))
           ;; (let (x rhs) body)
           ((sleg-sym-named-p head "LET")
            (let* ((binding (first args))
                   (var (first binding))
                   (rhs (second binding))
                   (body (second args))
                   (rhs-app (sleg-add-expr eg rhs bound-env))
                   (slot (sleg-fresh-slot eg))
                   (body-app (sleg-add-expr eg body (cons (cons var slot) bound-env))))
              (sleg-add-node eg (list 'let (sleg-app->arg rhs-app) (list :bind slot) (sleg-app->arg body-app)))))
           ;; (theta (x init) body)
           ((sleg-sym-named-p head "THETA")
            (let* ((binding (first args))
                   (var (first binding))
                   (init (second binding))
                   (body (second args))
                   (init-app (sleg-add-expr eg init bound-env))
                   (slot (sleg-fresh-slot eg))
                   (body-app (sleg-add-expr eg body (cons (cons var slot) bound-env))))
              (sleg-add-node eg (list 'theta (sleg-app->arg init-app) (list :bind slot) (sleg-app->arg body-app)))))
           ;; Compound head ((lam ...) arg ...) -> curried (app ...)
           ((consp head)
            (let ((cur (sleg-add-expr eg head bound-env)))
              (dolist (a args cur)
                (let ((aa (sleg-add-expr eg a bound-env)))
                  (setq cur (sleg-add-node eg (list 'app (sleg-app->arg cur) (sleg-app->arg aa))))))))
           ;; Bound variable in call position: (f x ...) -> curried (app f x ...)
           ((and (symbolp head) (assoc head bound-env :test #'eq))
            (let ((cur (sleg-add-expr eg head bound-env)))
              (dolist (a args cur)
                (let ((aa (sleg-add-expr eg a bound-env)))
                  (setq cur (sleg-add-node eg (list 'app (sleg-app->arg cur) (sleg-app->arg aa))))))))
           ;; Explicit (app fn arg)
           ((sleg-sym-named-p head "APP")
            (let ((cur (sleg-add-expr eg (first args) bound-env)))
              (dolist (a (cdr args) cur)
                (let ((aa (sleg-add-expr eg a bound-env)))
                  (setq cur (sleg-add-node eg (list 'app (sleg-app->arg cur) (sleg-app->arg aa))))))))
           ;; General operator (op arg1 ... argn)
           ((symbolp head)
            (let ((arg-apps (mapcar (lambda (a) (sleg-app->arg (sleg-add-expr eg a bound-env))) args)))
              (sleg-add-node eg (cons head arg-apps))))
           (t (error "sleg-add-expr: unsupported expression ~S" expr)))))
      (t (error "sleg-add-expr: unsupported expression ~S" expr))))

  ;;; ==========================================================================
  ;;; 7. Pattern compilation, alpha-equivalent e-matching, and substitution
  ;;; ==========================================================================

  (defstruct (sleg-match (:constructor make-sleg-match))
    (root nil)         ; matched sleg-app
    (subst nil)        ; alist (?pvar . sleg-app)
    (slot-map nil)     ; alist ($pslot . eg-slot-int)
    (bound-slots nil)) ; list of eg-slot-ints bound by LHS binders

  (defstruct (sleg-rule (:constructor %make-sleg-rule))
    (name nil)
    (lhs nil)
    (rhs nil)
    (lhs-compiled nil)
    (rhs-compiled nil)
    (when nil))        ; optional (lambda (eg match) -> bool)

  (defun sleg-pvar-p (x)
    (and (symbolp x)
         (let ((s (symbol-name x)))
           (and (>= (length s) 2) (char= (char s 0) #\?)))))

  (defun sleg-pslot-p (x)
    (and (symbolp x)
         (let ((s (symbol-name x)))
           (and (>= (length s) 2) (char= (char s 0) #\$)))))

  (defun sleg-compile-pattern (pat)
    "Compile user pattern PAT into tagged internal pattern AST."
    (cond
      ((sleg-pvar-p pat) (list :pvar pat))
      ((sleg-pslot-p pat) (list :node 'var (list (list :pslot pat))))
      ((sleg-const-atom-p pat) (list :node 'const (list (list :pconst pat))))
      ((consp pat)
       (let ((head (car pat))
             (args (cdr pat)))
         (cond
           ((eq head :const) (list :node 'const (list (list :pconst (first args)))))
           ((eq head :subst)
            (list :subst (sleg-compile-pattern (first args))
                  (second args)
                  (sleg-compile-pattern (third args))))
           ((sleg-sym-named-p head "VAR")
            (list :node 'var (list (list :pslot (first args)))))
           ((sleg-sym-named-p head "LAM")
            (list :node 'lam (list (list :pbind (first args))
                                   (sleg-compile-pattern (second args)))))
           ((sleg-sym-named-p head "LET")
            (let ((b (first args)))
              (list :node 'let (list (sleg-compile-pattern (second b))
                                     (list :pbind (first b))
                                     (sleg-compile-pattern (second args))))))
           ((sleg-sym-named-p head "THETA")
            (let ((b (first args)))
              (list :node 'theta (list (sleg-compile-pattern (second b))
                                       (list :pbind (first b))
                                       (sleg-compile-pattern (second args))))))
           ((or (consp head) (sleg-pvar-p head) (sleg-pslot-p head))
            (let ((cur (sleg-compile-pattern head)))
              (dolist (a args cur)
                (setq cur (list :node 'app (list cur (sleg-compile-pattern a)))))))
           ((sleg-sym-named-p head "APP")
            (let ((cur (sleg-compile-pattern (first args))))
              (dolist (a (cdr args) cur)
                (setq cur (list :node 'app (list cur (sleg-compile-pattern a)))))))
           ((symbolp head)
            (list :node head (mapcar #'sleg-compile-pattern args)))
           (t (error "sleg-compile-pattern: invalid pattern ~S" pat)))))
      (t (error "sleg-compile-pattern: invalid pattern ~S" pat))))

  (defun make-sleg-rule (name lhs rhs &key when)
    "Create a rewrite rule NAME: LHS => RHS with optional WHEN predicate (eg match) -> bool."
    (%make-sleg-rule
     :name name
     :lhs lhs
     :rhs rhs
     :lhs-compiled (sleg-compile-pattern lhs)
     :rhs-compiled (sleg-compile-pattern rhs)
     :when when))

  (defun sleg-ops-match-p (op1 op2)
    "Compare two operator symbols, matching core structural ops by name."
    (or (eq op1 op2)
        (and (symbolp op1) (symbolp op2)
             (let ((n1 (symbol-name op1)))
               (and (member n1 '("LAM" "LET" "THETA" "VAR" "CONST" "APP") :test #'string=)
                    (string= n1 (symbol-name op2)))))))

  (defun sleg-extend-slot-bijection (slot-map pslot eg-slot)
    "Extend bijective pattern-slot map SLOT-MAP with (PSLOT . EG-SLOT).
     Returns (values new-slot-map ok-p)."
    (let ((by-p (assoc pslot slot-map :test #'eq)))
      (if by-p
          (if (= (cdr by-p) eg-slot)
              (values slot-map t)
              (values nil nil))
          (let ((by-e (rassoc eg-slot slot-map :test #'eql)))
            (if by-e
                (values nil nil)
                (values (cons (cons pslot eg-slot) slot-map) t))))))

  (defun sleg-unpack-node-for-match (eg shape ren-c cls caller-m)
    "Unpack e-node (SHAPE . REN-C) of class CLS under CALLER-M (dom = slots(cls)).
     Redundant and bound slots receive fresh slots."
    (let* ((cls-slots (sleg-class-slots cls))
           (eff-ren nil))
      (dolist (p ren-c)
        (let ((k (car p))
              (s (cdr p)))
          (if (member s cls-slots :test #'eql)
              (push (cons k (sleg-map-lookup caller-m s)) eff-ren)
              (push (cons k (sleg-fresh-slot eg)) eff-ren))))
      (sleg-apply-ren-to-node eg (nreverse eff-ren) shape)))

  (defun sleg-ematch-rec (eg pat app subst slot-map bound-slots)
    "Recursive slotted e-matcher returning list of (subst slot-map bound-slots)."
    (let ((norm (sleg-find eg app)))
      (case (car pat)
        (:pvar
         (let* ((v (second pat))
                (hit (assoc v subst :test #'eq)))
           (if hit
               (if (sleg-equiv-p eg (cdr hit) norm)
                   (list (list subst slot-map bound-slots))
                   nil)
               (list (list (cons (cons v norm) subst) slot-map bound-slots)))))
        (:node
         (let* ((pat-op (second pat))
                (pat-args (third pat))
                (pat-arity (length pat-args))
                (cid (sleg-app-id norm))
                (m (sleg-app-map norm))
                (cls (gethash cid (sleg-classes eg)))
                (grp (sleg-class-group cls))
                (max-ge (sleg-max-group-enum eg))
                (sym-elems nil)
                (sym-ready nil)
                (results nil))
           (maphash
            (lambda (shape ren-c)
              (when (and (sleg-ops-match-p (car shape) pat-op)
                         (= (length (cdr shape)) pat-arity))
                (unless sym-ready
                  (setq sym-ready t)
                  (when (and max-ge (> (sleg-group-order grp) max-ge))
                    (incf (sleg-ematch-truncations eg)))
                  (setq sym-elems (sleg-group-elements grp max-ge)))
                (dolist (g sym-elems)
                  (let* ((mg (sleg-map-compose m g))
                         (unpacked (sleg-unpack-node-for-match eg shape ren-c cls mg))
                         (cur-sm slot-map)
                         (cur-bs bound-slots)
                         (sub-pairs nil)
                         (ok t))
                    ;; First match all immediate slots, binders, and constants
                    (loop for pa in pat-args
                          for na in (cdr unpacked) do
                      (case (car pa)
                        (:pconst
                         (unless (and (eq (car na) :const)
                                      (equal (second pa) (second na)))
                           (setq ok nil) (return)))
                        (:pslot
                         (if (eq (car na) :slot)
                             (multiple-value-bind (nsm sok)
                                 (sleg-extend-slot-bijection cur-sm (second pa) (second na))
                               (if sok (setq cur-sm nsm) (progn (setq ok nil) (return))))
                             (progn (setq ok nil) (return))))
                        (:pbind
                         (if (eq (car na) :bind)
                             (multiple-value-bind (nsm sok)
                                 (sleg-extend-slot-bijection cur-sm (second pa) (second na))
                               (if sok
                                   (progn
                                     (setq cur-sm nsm)
                                     (push (second na) cur-bs))
                                   (progn (setq ok nil) (return))))
                             (progn (setq ok nil) (return))))
                        (t
                         (if (eq (car na) :app)
                             (push (cons pa (make-sleg-app (second na) (third na))) sub-pairs)
                             (progn (setq ok nil) (return))))))
                    (when ok
                      ;; Recursively match child subpatterns left-to-right
                      (let ((states (list (list subst cur-sm cur-bs))))
                        (dolist (sp (nreverse sub-pairs))
                          (let ((next-states nil))
                            (dolist (st states)
                              (let ((sub-res (sleg-ematch-rec eg (car sp) (cdr sp)
                                                              (first st) (second st) (third st))))
                                (dolist (r sub-res)
                                  (push r next-states))))
                            (setq states (nreverse next-states))
                            (when (null states) (return))))
                        (dolist (st states)
                          (push st results))))))))
            (sleg-class-nodes cls))
           (nreverse results)))
        (t (error "sleg-ematch-rec: unsupported pattern node ~S" pat)))))

  (defun sleg-ematch-at (eg pat app)
    "Match pattern PAT (raw or compiled) against applied e-class APP in EG.
     Returns a list of sleg-match structs."
    (let* ((cpat (if (and (consp pat) (member (car pat) '(:pvar :node :subst)))
                     pat
                     (sleg-compile-pattern pat)))
           (root (sleg-find eg app))
           (raw (sleg-ematch-rec eg cpat root nil nil nil)))
      (mapcar (lambda (st)
                (make-sleg-match
                 :root root
                 :subst (first st)
                 :slot-map (second st)
                 :bound-slots (third st)))
              raw)))

  (defun sleg-class-has-op-p (cls op)
    (maphash (lambda (shape ren)
               (declare (ignore ren))
               (when (sleg-ops-match-p (car shape) op)
                 (return-from sleg-class-has-op-p t)))
             (sleg-class-nodes cls))
    nil)

  (defun sleg-ematch (eg pat)
    "Match pattern PAT (raw or compiled) across all leader e-classes of EG.
     Returns a list of sleg-match structs."
    (let* ((cpat (if (and (consp pat) (member (car pat) '(:pvar :node :subst)))
                     pat
                     (sleg-compile-pattern pat)))
           (top-op (if (eq (car cpat) :node) (second cpat) nil))
           (leaders nil)
           (out nil))
      (maphash (lambda (cid cls)
                 (when (and (sleg-leader-p eg cid)
                            (or (null top-op) (sleg-class-has-op-p cls top-op)))
                   (push cid leaders)))
               (sleg-classes eg))
      (setq leaders (sort leaders #'<))
      (dolist (cid leaders out)
        (let ((ms (sleg-ematch-at eg cpat (sleg-id-app eg cid))))
          (when ms
            (setq out (nconc out ms)))))))

  (defun sleg-slot-free-in-p (eg match pslot pvar)
    "True iff pattern slot PSLOT ($x) occurs free in pattern variable PVAR (?e) under MATCH."
    (let ((s (cdr (assoc pslot (sleg-match-slot-map match) :test #'eq)))
          (a (cdr (assoc pvar (sleg-match-subst match) :test #'eq))))
      (and s a (not (null (member s (sleg-app-slots eg a) :test #'eql))))))

  ;;; ==========================================================================
  ;;; 8. Cost computation, capture-avoiding substitution, and extraction
  ;;; ==========================================================================

  (defun sleg-default-cost (op args child-costs)
    "Default AST-size cost function: 1 + sum of child costs."
    (declare (ignore op args))
    (let ((sum 1))
      (dolist (c child-costs sum)
        (incf sum c))))

  (defun sleg-compute-costs (eg &optional (cost-fn #'sleg-default-cost))
    "Fixed-point Bellman-Ford minimum cost computation over leader e-classes.
     Returns (values cost-table best-table) mapping leader cid -> min cost / (shape . ren)."
    (let ((costs (make-hash-table :test 'eql))
          (best (make-hash-table :test 'eql))
          (leaders nil))
      (maphash (lambda (cid cls)
                 (declare (ignore cls))
                 (when (sleg-leader-p eg cid)
                   (push cid leaders)))
               (sleg-classes eg))
      (setq leaders (sort leaders #'<))
      (loop
        (let ((improved nil))
          (dolist (cid leaders)
            (let ((cls (gethash cid (sleg-classes eg))))
              (maphash
               (lambda (shape ren)
                 (let ((child-costs nil)
                       (ready t))
                   (dolist (arg (cdr shape))
                     (when (eq (car arg) :app)
                       (let ((cc (gethash (sleg-find-id eg (second arg)) costs)))
                         (if cc
                             (push cc child-costs)
                             (progn (setq ready nil) (return))))))
                   (when ready
                     (let* ((c (funcall cost-fn (car shape) (cdr shape) (nreverse child-costs)))
                            (old (gethash cid costs))
                            (old-pair (gethash cid best)))
                       (when (or (null old)
                                 (< c old)
                                 (and (= c old)
                                      (< (sleg-node-cmp shape (car old-pair)) 0)))
                         (setf (gethash cid costs) c
                               (gethash cid best) (cons shape ren))
                         (setq improved t))))))
               (sleg-class-nodes cls))))
          (unless improved (return))))
      (values costs best)))

  (defun sleg-class-is-var-p (cls)
    "If CLS contains a (var (:slot k)) shape, return its (shape . ren), else NIL."
    (maphash (lambda (shape ren)
               (when (and (sleg-ops-match-p (car shape) 'var)
                          (= (length (cdr shape)) 1)
                          (eq (caadr shape) :slot))
                 (return-from sleg-class-is-var-p (cons shape ren))))
             (sleg-class-nodes cls))
    nil)

  (defun sleg-subst (eg body-app slot val-app)
    "Capture-avoiding substitution BODY-APP[SLOT := VAL-APP] in EG -> canonical sleg-app.
     Sub-e-classes where SLOT is not free are preserved in O(1) without recursion."
    (let ((b0 (sleg-find eg body-app))
          (v0 (sleg-find eg val-app)))
      ;; Fast path 1: slot not free in body
      (unless (member slot (sleg-app-slots eg b0) :test #'eql)
        (return-from sleg-subst b0))
      ;; Fast path 2: body is (var slot)
      (when (sleg-class-is-var-p (gethash (sleg-app-id b0) (sleg-classes eg)))
        (return-from sleg-subst v0))
      ;; General case: acyclic minimum-cost guided capture-avoiding substitution
      (multiple-value-bind (costs best) (sleg-compute-costs eg)
        (declare (ignore costs))
        (let* ((v0-cls (gethash (sleg-app-id v0) (sleg-classes eg)))
               (v0-slot (when (and v0-cls
                                   (sleg-class-is-var-p v0-cls)
                                   (= (length (sleg-app-map v0)) 1))
                          (cdar (sleg-app-map v0))))
               (memo (make-hash-table :test 'equal)))
          (labels ((rec (cur)
                     (let* ((c (sleg-find eg cur))
                            (cid (sleg-app-id c))
                            (cm (sleg-app-map c)))
                       (unless (member slot (sleg-map-image-set cm) :test #'eql)
                         (return-from rec c))
                       (let* ((key (cons cid cm))
                              (hit (gethash key memo)))
                         (when hit (return-from rec hit))
                         (let ((cls (gethash cid (sleg-classes eg))))
                           (when (sleg-class-is-var-p cls)
                             (setf (gethash key memo) v0)
                             (return-from rec v0))
                           (let ((pair (gethash cid best)))
                             (unless pair
                               (sleg-fail "sleg-subst: cannot substitute into purely cyclic e-class ~D" cid))
                             (let* ((shape (car pair))
                                    (ren (cdr pair))
                                    ;; Unpacking allocates fresh slots for all binders & redundant slots,
                                    ;; guaranteeing zero variable capture of slots(v0) or slot!
                                    (unpacked (sleg-unpack-node-for-match eg shape ren cls cm))
                                    (new-args
                                     (mapcar (lambda (arg)
                                               (case (car arg)
                                                 (:app (sleg-app->arg
                                                        (rec (make-sleg-app (second arg) (third arg)))))
                                                 (:slot (if (= (second arg) slot)
                                                            (if v0-slot
                                                                (list :slot v0-slot)
                                                                (sleg-fail "sleg-subst: cannot substitute non-variable ~S into direct slot arg of ~S"
                                                                           v0 unpacked))
                                                            arg))
                                                 (t arg)))
                                             (cdr unpacked)))
                                    (res (sleg-add-node eg (cons (car unpacked) new-args))))
                               (setf (gethash key memo) res)
                               res)))))))
            (rec b0))))))

  (defparameter *sleg-binder-names*
    '(x y z u v w a b c d e f g h i j k l m n p q r s t0))

  (defun sleg-name-used-p (name used-names)
    (let ((s (if (symbolp name) (symbol-name name) name)))
      (not (null (member s used-names :test #'string= :key #'symbol-name)))))

  (defun sleg-pick-fresh-name (used-names)
    "Pick a clean readable symbol in *PACKAGE* whose name is not in USED-NAMES."
    (dolist (sym *sleg-binder-names*)
      (let ((nm (symbol-name sym)))
        (unless (sleg-name-used-p nm used-names)
          (return-from sleg-pick-fresh-name (intern nm *package*)))))
    (loop for i from 0 do
      (let ((nm (format nil "V~D" i)))
        (unless (sleg-name-used-p nm used-names)
          (return-from sleg-pick-fresh-name (intern nm *package*))))))

  (defun sleg-extract (eg root-app &key (cost-fn #'sleg-default-cost))
    "Extract minimum-cost alpha-normal Lisp S-expression for ROOT-APP.
     Returns (values expr cost)."
    (let* ((root (sleg-find eg root-app))
           (root-id (sleg-app-id root))
           (root-m (sleg-app-map root)))
      (multiple-value-bind (costs best) (sleg-compute-costs eg cost-fn)
        (unless (gethash root-id best)
          (sleg-fail "sleg-extract: e-class ~D has no finite acyclic term" root-id))
        (let ((slot->name nil)
              (used-names nil))
          ;; Bind free slots of root-app to their recorded original names (or fresh names)
          (dolist (p root-m)
            (let* ((s (cdr p))
                   (orig (gethash s (sleg-slot-names eg)))
                   (nm (if (and orig (not (sleg-name-used-p orig used-names)))
                           orig
                           (sleg-pick-fresh-name used-names))))
              (push (cons s nm) slot->name)
              (push nm used-names)))
          (labels ((rec (app env used)
                     (let* ((a (sleg-find eg app))
                            (cid (sleg-app-id a))
                            (m (sleg-app-map a))
                            (cls (gethash cid (sleg-classes eg)))
                            (pair (gethash cid best)))
                       (unless pair
                         (sleg-fail "sleg-extract: e-class ~D has no finite acyclic term" cid))
                       (let* ((shape (car pair))
                              (ren (cdr pair))
                              (unpacked (sleg-unpack-node-for-match eg shape ren cls m))
                              (op (car unpacked))
                              (args (cdr unpacked))
                              (cur-env env)
                              (cur-used used))
                         ;; Ensure every binder and any redundant slot gets a fresh non-capturing name
                         (labels ((ensure-slot-name (s)
                                    (let ((hit (assoc s cur-env :test #'eql)))
                                      (if hit
                                          (cdr hit)
                                          (let ((nm (sleg-pick-fresh-name cur-used)))
                                            (push (cons s nm) cur-env)
                                            (push nm cur-used)
                                            nm)))))
                           (dolist (arg args)
                             (when (eq (car arg) :bind)
                               (ensure-slot-name (second arg))))
                           (cond
                             ((sleg-ops-match-p op 'var)
                              (ensure-slot-name (second (first args))))
                             ((sleg-ops-match-p op 'const)
                              (second (first args)))
                             ((sleg-ops-match-p op 'lam)
                              (let ((bname (ensure-slot-name (second (first args))))
                                    (body (rec (sleg-arg->app (second args)) cur-env cur-used)))
                                (list 'lam bname body)))
                             ((sleg-ops-match-p op 'let)
                              (let ((rhs (rec (sleg-arg->app (first args)) env used))
                                    (bname (ensure-slot-name (second (second args))))
                                    (body (rec (sleg-arg->app (third args)) cur-env cur-used)))
                                (list 'let (list bname rhs) body)))
                             ((sleg-ops-match-p op 'theta)
                              (let ((init (rec (sleg-arg->app (first args)) env used))
                                    (bname (ensure-slot-name (second (second args))))
                                    (body (rec (sleg-arg->app (third args)) cur-env cur-used)))
                                (list 'theta (list bname init) body)))
                             (t
                              (cons op (mapcar (lambda (arg)
                                                 (case (car arg)
                                                   (:app (rec (sleg-arg->app arg) cur-env cur-used))
                                                   (:slot (ensure-slot-name (second arg)))
                                                   (:const (second arg))
                                                   (t arg)))
                                               args)))))))))
            (values (rec root slot->name used-names)
                    (gethash root-id costs)))))))

  ;;; ==========================================================================
  ;;; 9. Rule application and bounded equality saturation
  ;;; ==========================================================================

  (defun sleg-collect-pat-slots (cpat &optional acc)
    "Collect all $slot symbols appearing anywhere in compiled pattern CPAT."
    (case (car cpat)
      (:pvar acc)
      (:pconst acc)
      ((:pslot :pbind)
       (if (member (second cpat) acc :test #'eq) acc (cons (second cpat) acc)))
      (:subst
       (let ((a1 (sleg-collect-pat-slots (second cpat) acc)))
         (let ((a2 (if (member (third cpat) a1 :test #'eq) a1 (cons (third cpat) a1))))
           (sleg-collect-pat-slots (fourth cpat) a2))))
      (:node
       (let ((cur acc))
         (dolist (a (third cpat) cur)
           (setq cur (sleg-collect-pat-slots a cur)))))
      (t acc)))

  (defun sleg-instantiate-rhs (eg cpat subst slot-map)
    "Instantiate compiled RHS pattern CPAT under SUBST and SLOT-MAP -> canonical sleg-app."
    ;; Allocate fresh e-graph slots for any $slot symbol appearing only in RHS
    (let ((rhs-sm slot-map))
      (dolist (ps (sleg-collect-pat-slots cpat))
        (unless (assoc ps rhs-sm :test #'eq)
          (push (cons ps (sleg-fresh-slot eg)) rhs-sm)))
      (labels ((inst (p)
                 (case (car p)
                   (:pvar
                    (let ((hit (assoc (second p) subst :test #'eq)))
                      (unless hit
                        (error "sleg-instantiate-rhs: unbound pattern variable ~S" (second p)))
                      (sleg-find eg (cdr hit))))
                   (:subst
                    (let* ((body-app (inst (second p)))
                           (s (cdr (assoc (third p) rhs-sm :test #'eq)))
                           (val-app (inst (fourth p))))
                      (unless s
                        (error "sleg-instantiate-rhs: unbound subst slot ~S" (third p)))
                      (sleg-subst eg body-app s val-app)))
                   (:node
                    (let ((op (second p))
                          (args (mapcar (lambda (a)
                                          (case (car a)
                                            (:pconst (list :const (second a)))
                                            (:pslot (list :slot (cdr (assoc (second a) rhs-sm :test #'eq))))
                                            (:pbind (list :bind (cdr (assoc (second a) rhs-sm :test #'eq))))
                                            (t (sleg-app->arg (inst a)))))
                                        (third p))))
                      (sleg-add-node eg (cons op args))))
                   (t (error "sleg-instantiate-rhs: unsupported pattern node ~S" p)))))
        (inst cpat))))

  (defun sleg-rhs-free-slots (eg cpat subst slot-map)
    "Compute sorted existing e-graph public slots occurring free in compiled RHS CPAT
     under SUBST and SLOT-MAP without mutating EG."
    (labels ((rec (p)
               (case (car p)
                 (:pvar
                  (let ((hit (assoc (second p) subst :test #'eq)))
                    (unless hit
                      (error "sleg-rhs-free-slots: unbound pattern variable ~S" (second p)))
                    (sleg-app-slots eg (cdr hit))))
                 (:pconst nil)
                 (:pslot
                  (let ((hit (assoc (second p) slot-map :test #'eq)))
                    (if hit (list (cdr hit)) nil)))
                 (:pbind nil)
                 (:subst
                  (let* ((body-free (rec (second p)))
                         (hit (assoc (third p) slot-map :test #'eq)))
                    (if (and hit (member (cdr hit) body-free :test #'eql))
                        (sleg-sort-slots
                         (append (sleg-slot-set-diff body-free (list (cdr hit)))
                                 (rec (fourth p))))
                        body-free)))
                 (:node
                  (let ((bound nil)
                        (used nil))
                    (dolist (a (third p))
                      (if (eq (car a) :pbind)
                          (let ((hit (assoc (second a) slot-map :test #'eq)))
                            (when hit (push (cdr hit) bound)))
                          (dolist (s (rec a))
                            (push s used))))
                    (sleg-slot-set-diff (sleg-sort-slots used)
                                        (sleg-sort-slots bound))))
                 (t (error "sleg-rhs-free-slots: unsupported pattern node ~S" p)))))
      (rec cpat)))

  (defun sleg-rhs-escapes-p (eg rhs-c match)
    "True iff any LHS-bound slot in MATCH would escape free in compiled RHS RHS-C."
    (let ((b-slots (sleg-match-bound-slots match)))
      (when b-slots
        (let ((rhs-slots (sleg-rhs-free-slots eg rhs-c
                                              (sleg-match-subst match)
                                              (sleg-match-slot-map match))))
          (some (lambda (bs) (member bs rhs-slots :test #'eql)) b-slots)))))

  (defun sleg-apply-rule (eg rule &key (rebuild t))
    "Apply RULE across EG. Returns number of changes (unions/shrinks/symmetry growths).
     Rejects any match where an LHS-bound slot would escape free in the RHS without
     instantiating or polluting EG."
    (let* ((matches (sleg-ematch eg (sleg-rule-lhs-compiled rule)))
           (when-fn (sleg-rule-when rule))
           (rhs-c (sleg-rule-rhs-compiled rule))
           (changes 0))
      (dolist (m matches)
        (when (and (or (null when-fn) (funcall when-fn eg m))
                   (not (sleg-rhs-escapes-p eg rhs-c m)))
          (let ((rhs-app (sleg-instantiate-rhs eg rhs-c
                                               (sleg-match-subst m)
                                               (sleg-match-slot-map m))))
            (when (sleg-union eg (sleg-match-root m) rhs-app)
              (incf changes)))))
      (when (and rebuild (> changes 0))
        (sleg-rebuild eg))
      changes))

  (defun sleg-saturate (eg rules &key (max-iters 30) (max-nodes 50000))
    "Run bounded equality saturation over RULES on EG.
     Returns (values saturated-p iters stats)."
    (sleg-rebuild eg)
    (let ((iters 0)
          (saturated nil))
      (loop while (< iters max-iters) do
        (incf iters)
        ;; Match all rules against the current graph state before applying unions
        (let ((pending nil)
              (changes 0))
          (dolist (rule rules)
            (let ((matches (sleg-ematch eg (sleg-rule-lhs-compiled rule)))
                  (when-fn (sleg-rule-when rule)))
              (dolist (m matches)
                (when (or (null when-fn) (funcall when-fn eg m))
                  (push (cons rule m) pending)))))
          (dolist (item (nreverse pending))
            (when (> (hash-table-count (sleg-hashcons eg)) max-nodes)
              (return))
            (let* ((rule (car item))
                   (m (cdr item))
                   (rhs-c (sleg-rule-rhs-compiled rule)))
              (unless (sleg-rhs-escapes-p eg rhs-c m)
                (let ((rhs-app (sleg-instantiate-rhs eg rhs-c
                                                     (sleg-match-subst m)
                                                     (sleg-match-slot-map m))))
                  (when (sleg-union eg (sleg-match-root m) rhs-app)
                    (incf changes))))))
          (sleg-rebuild eg)
          (when (= changes 0)
            (setq saturated t)
            (return))
          (when (> (hash-table-count (sleg-hashcons eg)) max-nodes)
            (return))))
      (values saturated iters (sleg-stats eg)))))
