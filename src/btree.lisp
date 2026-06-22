;;;; src/btree.lisp — Layer 2: copy-on-write B+tree over the pager.
;;;;
;;;; Copy-on-write discipline (the pager evicts CLEAN pages at will, never dirty
;;;; ones): we NEVER mutate a page fetched with pager-get in place.  To change
;;;; page N we pager-alloc a fresh page, decode N into an in-memory struct,
;;;; mutate the struct, encode it into the new page, pager-dirty it, and
;;;; pager-free the old N.  Every page on the touched root-to-leaf path is thus
;;;; re-allocated; the old root/path become unreferenced free space.
;;;;
;;;; Commit (atomic, no WAL):
;;;;   1. pager-flush + pager-sync   — all new tree pages are on stable storage
;;;;   2. write the new META into the INACTIVE of the two meta slots (0/1)
;;;;   3. pager-flush + pager-sync   — the meta write is the commit point
;;;; A crash before step 3 leaves the old meta live (last committed state); a
;;;; torn meta in step 3 fails its checksum and reopen falls back to the other.
;;;;
;;;; Values too large to fit inline in a leaf are spilled to an OVERFLOW chain.

(in-package #:pagetree.btree)

;;; META lives in pages 0 and 1.  The first real tree/data page is 2.
(defconstant +meta-slot-0+ 0)
(defconstant +meta-slot-1+ 1)
(defconstant +first-data-page+ 2)

(defstruct btree
  pager
  (root 0)                ; root page index (0 = empty tree)
  (txn-id 0)              ; txn-id of the LAST committed meta
  (entry-count 0)
  (high-water +first-data-page+) ; pages [0, high-water) are owned by the store
  (live-slot +meta-slot-0+)      ; which meta slot is currently live
  ;; The on-disk freelist chain referenced by the LAST COMMITTED meta.  Like
  ;; committed-tree pages, these pages are still live until the NEXT commit's meta
  ;; supersedes them, so they must be deferred (pending-frees), never reused, until
  ;; that commit is durable.
  (committed-freelist-head 0)
  (committed-free-count 0)
  ;; CoW + freelist hazard control.  Pages belonging to the LAST COMMITTED tree
  ;; must NOT be reused until AFTER this txn commits (the live meta still points
  ;; at them; reusing+overwriting them before commit would corrupt the recovery
  ;; tree if we crash mid-commit).  So during a txn we DEFER such frees here and
  ;; only return them to the pager freelist after a successful commit.  Pages
  ;; ALLOCATED within the current txn, by contrast, are referenced by no
  ;; committed meta and are safe to free (reuse) immediately.
  (txn-allocated (make-hash-table)) ; page-index -> t  (alloc'd this txn)
  (pending-frees '()))               ; committed-tree pages freed this txn

;;; Spill threshold: an inline value bigger than this goes to overflow so a leaf
;;; can always hold a handful of entries.  Generous — fits small coins inline.
(defun inline-value-limit () (floor +page-size+ 4))

;;; ====================================================================
;;;  Open / bootstrap
;;; ====================================================================

(defun bootstrap-btree (pager)
  "Fresh store: device has no meta.  Create an empty tree and write meta into
   slot 0.  (Caller has already grown the device to hold pages 0 & 1.)"
  (let ((bt (make-btree :pager pager
                        :root 0
                        :txn-id 0
                        :entry-count 0
                        :high-water +first-data-page+
                        :live-slot +meta-slot-1+))) ; so first commit lands in slot 0
    ;; Persist the empty tree as txn 1 in slot 0.
    (btree-commit bt)
    bt))

(defun read-meta-slot (pager slot)
  "Decode the meta in SLOT, or NIL if absent/torn."
  (decode-meta (pager:pager-get pager slot)))

(defun load-freelist-chain (pager head)
  "Walk the on-disk freelist chain starting at page HEAD (0 = empty) and return
   a list of all free page indices it records."
  (let ((out '())
        (p head))
    (loop while (/= p 0)
          do (multiple-value-bind (next indices)
                 (decode-freelist-chunk (pager:pager-get pager p))
               (setf out (nconc indices out))
               (setf p next)))
    out))

(defun restore-freelist (bt)
  "Load the persisted free set into the pager so freed pages are reused across
   sessions.  The freelist-chain pages THEMSELVES are NOT free (they hold the
   list) — they belong to the committed state and are reclaimed only on the next
   commit, so they must not appear in the restored free set."
  (let ((free (load-freelist-chain (btree-pager bt)
                                   (btree-committed-freelist-head bt))))
    (pager::pager-set-freelist (btree-pager bt) free)))

(defun btree-open (pager)
  "Open (or bootstrap) the tree over PAGER.  Picks the valid-checksum meta with
   the highest txn-id from the two slots; bootstraps an empty tree if neither is
   present (fresh device)."
  (let ((pc (dev:dev-page-count (pagetree.pager::pager-device pager))))
    (when (< pc 2)
      ;; Fresh device — make room for the two meta slots, then bootstrap.
      (dev:dev-grow (pagetree.pager::pager-device pager) (- 2 pc))
      (return-from btree-open (bootstrap-btree pager))))
  (let* ((m0 (read-meta-slot pager +meta-slot-0+))
         (m1 (read-meta-slot pager +meta-slot-1+)))
    (cond
      ((and (null m0) (null m1))
       ;; Device has pages but no valid meta — treat as fresh.
       (bootstrap-btree pager))
      (t
       (multiple-value-bind (m slot)
           (cond ((null m0) (values m1 +meta-slot-1+))
                 ((null m1) (values m0 +meta-slot-0+))
                 ((>= (meta-txn-id m0) (meta-txn-id m1))
                  (values m0 +meta-slot-0+))
                 (t (values m1 +meta-slot-1+)))
         (let ((bt (make-btree :pager pager
                               :root (meta-root m)
                               :txn-id (meta-txn-id m)
                               :entry-count (meta-entry-count m)
                               :high-water (max +first-data-page+ (meta-high-water m))
                               :live-slot slot
                               :committed-freelist-head (meta-freelist-head m)
                               :committed-free-count (meta-free-count m))))
           (restore-freelist bt)
           bt))))))

;; btree-root is the defstruct accessor, which is exactly what the API exports.

;;; ====================================================================
;;;  Page helpers — always copy-on-write
;;; ====================================================================

(defun note-allocated (bt n)
  (setf (gethash n (btree-txn-allocated bt)) t)
  (when (>= n (btree-high-water bt))
    (setf (btree-high-water bt) (1+ n))))

(defun btree-alloc (bt)
  "pager-alloc tracked as a current-txn allocation."
  (let ((n (pager:pager-alloc (btree-pager bt))))
    (note-allocated bt n)
    n))

(defun alloc-and-encode (bt encoder)
  "pager-alloc a fresh page, call (ENCODER buf) to fill it, dirty it, return n."
  (let* ((pager (btree-pager bt))
         (n (btree-alloc bt))
         (buf (pager:pager-get pager n)))
    (funcall encoder buf)
    (pager:pager-dirty pager n)
    n))

(defun free-page (bt n)
  "Free page N with CoW-safe semantics.  If N was allocated within THIS txn it
   is unreferenced by any committed meta — return it for immediate reuse.  If it
   belongs to the last committed tree, DEFER the free until after commit so it is
   never overwritten while the live meta still points at it."
  (cond
    ((gethash n (btree-txn-allocated bt))
     (remhash n (btree-txn-allocated bt))
     (pager:pager-free (btree-pager bt) n))
    (t (push n (btree-pending-frees bt)))))

;;; ---- overflow chains ----

(defun write-overflow (bt value)
  "Spill VALUE (a byte vector) into a fresh overflow chain; return the first
   page index."
  (let* ((cap (overflow-capacity))
         (len (length value))
         (chunks (max 1 (ceiling len cap)))
         (pages (loop repeat chunks collect (btree-alloc bt))))
    (loop for tail on pages
          for idx from 0
          for start = (* idx cap)
          for this-len = (min cap (- len start))
          for next = (if (cdr tail) (cadr tail) 0)
          for p = (car tail)
          do (let ((buf (pager:pager-get (btree-pager bt) p)))
               (encode-overflow buf next value start this-len)
               (pager:pager-dirty (btree-pager bt) p)))
    (first pages)))

(defun read-overflow (bt first-page)
  "Reassemble the full byte vector from an overflow chain starting at FIRST-PAGE."
  (let ((out (make-array 0 :element-type '(unsigned-byte 8)
                           :adjustable t :fill-pointer 0))
        (p first-page))
    (loop while (/= p 0)
          do (multiple-value-bind (next chunk)
                 (decode-overflow-chunk (pager:pager-get (btree-pager bt) p))
               (let ((base (fill-pointer out)))
                 (adjust-array out (+ base (length chunk)) :fill-pointer (+ base (length chunk)))
                 (replace out chunk :start1 base))
               (setf p next)))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun free-overflow (bt first-page)
  "Free every page in an overflow chain."
  (let ((p first-page))
    (loop while (/= p 0)
          do (multiple-value-bind (next chunk)
                 (decode-overflow-chunk (pager:pager-get (btree-pager bt) p))
               (declare (ignore chunk))
               (free-page bt p)
               (setf p next)))))

;;; ====================================================================
;;;  Sizing — decide when a node must split
;;; ====================================================================

(defun leaf-encoded-size (lf)
  "Bytes a leaf would occupy when encoded."
  (let ((sz +leaf-hdr+))
    (dotimes (i (length (leaf-keys lf)) sz)
      (let* ((key (aref (leaf-keys lf) i))
             (val (aref (leaf-vals lf) i))
             (overflowp (and (consp val) (eq (car val) :overflow)))
             (vlen (if overflowp (cdr val) (length val))))
        (incf sz (leaf-entry-bytes (length key) vlen overflowp))))))

(defun interior-encoded-size (it)
  (let ((sz (+ +int-hdr+ (* 8 (length (interior-children it))))))
    (dotimes (i (length (interior-keys it)) sz)
      (incf sz (interior-key-bytes (length (aref (interior-keys it) i)))))))

(defun leaf-overfull-p (lf)
  (and (> (length (leaf-keys lf)) 1)
       (> (leaf-encoded-size lf) +page-size+)))

(defun interior-overfull-p (it)
  (and (> (length (interior-keys it)) 1)
       (> (interior-encoded-size it) +page-size+)))

;;; ====================================================================
;;;  Lookup
;;; ====================================================================

(defun leaf-find (lf key)
  "Index of KEY in leaf LF, or NIL.  Linear (entries are few per page)."
  (dotimes (i (length (leaf-keys lf)) nil)
    (when (key= (aref (leaf-keys lf) i) key) (return i))))

(defun interior-child-index (it key)
  "Index of the child to descend into for KEY."
  (let ((nkeys (length (interior-keys it))))
    (dotimes (i nkeys nkeys)
      (when (key< key (aref (interior-keys it) i)) (return i)))))

(defun btree-lookup (bt key)
  "Return the value byte-vector for KEY, or NIL if absent."
  (let ((root (btree-root bt)))
    (when (zerop root) (return-from btree-lookup nil))
    (labels ((descend (n)
               (let ((buf (pager:pager-get (btree-pager bt) n)))
                 (ecase (page-type buf)
                   (#.+pt-interior+
                    (let ((it (decode-interior buf)))
                      (descend (aref (interior-children it)
                                     (interior-child-index it key)))))
                   (#.+pt-leaf+
                    (let* ((lf (decode-leaf buf))
                           (i (leaf-find lf key)))
                      (when i
                        (let ((val (aref (leaf-vals lf) i)))
                          (if (and (consp val) (eq (car val) :overflow))
                              (read-overflow bt (aref (leaf-ovpgs lf) i))
                              val)))))))))
      (descend root))))

;;; ====================================================================
;;;  Insert  (copy-on-write, bottom-up splits)
;;; ====================================================================
;;;
;;; insert-rec returns (values new-page split-key split-right) where:
;;;   new-page    — replacement page index for the subtree at N (CoW)
;;;   split-key   — NIL, or the separator key promoted to the parent on a split
;;;   split-right — the right sibling page index when split-key is non-NIL.

(defun sorted-insert-pos (lf key)
  "Position at which KEY should be inserted in sorted leaf LF."
  (dotimes (i (length (leaf-keys lf)) (length (leaf-keys lf)))
    (when (key< key (aref (leaf-keys lf) i)) (return i))))

(defun leaf-vector-insert (lf pos key val ovpg)
  (vector-push-extend nil (leaf-keys lf))
  (vector-push-extend nil (leaf-vals lf))
  (vector-push-extend nil (leaf-ovpgs lf))
  (loop for i from (1- (length (leaf-keys lf))) downto (1+ pos)
        do (setf (aref (leaf-keys lf) i) (aref (leaf-keys lf) (1- i))
                 (aref (leaf-vals lf) i) (aref (leaf-vals lf) (1- i))
                 (aref (leaf-ovpgs lf) i) (aref (leaf-ovpgs lf) (1- i))))
  (setf (aref (leaf-keys lf) pos) key
        (aref (leaf-vals lf) pos) val
        (aref (leaf-ovpgs lf) pos) ovpg))

(defun make-empty-leaf () (make-leaf))

(defun split-leaf (lf)
  "Split LF in half; return (values left right separator-key).  SEPARATOR is the
   first key of RIGHT (B+tree: separators are copies, leaf keys stay in leaves)."
  (let* ((n (length (leaf-keys lf)))
         (mid (floor n 2))
         (left (make-empty-leaf))
         (right (make-empty-leaf)))
    (dotimes (i mid)
      (vector-push-extend (aref (leaf-keys lf) i) (leaf-keys left))
      (vector-push-extend (aref (leaf-vals lf) i) (leaf-vals left))
      (vector-push-extend (aref (leaf-ovpgs lf) i) (leaf-ovpgs left)))
    (loop for i from mid below n
          do (vector-push-extend (aref (leaf-keys lf) i) (leaf-keys right))
             (vector-push-extend (aref (leaf-vals lf) i) (leaf-vals right))
             (vector-push-extend (aref (leaf-ovpgs lf) i) (leaf-ovpgs right)))
    (values left right (copy-seq (aref (leaf-keys right) 0)))))

(defun split-interior (it)
  "Split interior IT; return (values left right promoted-key).  The middle key
   is PROMOTED (removed from both children)."
  (let* ((nkeys (length (interior-keys it)))
         (mid (floor nkeys 2))
         (promoted (aref (interior-keys it) mid))
         (left (make-interior))
         (right (make-interior)))
    ;; left: children[0..mid], keys[0..mid-1]
    (dotimes (i (1+ mid))
      (vector-push-extend (aref (interior-children it) i) (interior-children left)))
    (dotimes (i mid)
      (vector-push-extend (aref (interior-keys it) i) (interior-keys left)))
    ;; right: children[mid+1..], keys[mid+1..]
    (loop for i from (1+ mid) below (length (interior-children it))
          do (vector-push-extend (aref (interior-children it) i) (interior-children right)))
    (loop for i from (1+ mid) below nkeys
          do (vector-push-extend (aref (interior-keys it) i) (interior-keys right)))
    (values left right (copy-seq promoted))))

(defun materialize-value (bt val)
  "Decide inline vs overflow for VAL (a byte vector).  Returns (values stored
   ovpg) where STORED is either the byte vector (inline) or a (:overflow . len)
   marker, and OVPG is the overflow first-page (0 if inline)."
  (if (> (length val) (inline-value-limit))
      (values (cons :overflow (length val)) (write-overflow bt val))
      (values val 0)))

(defun cow-leaf (bt lf)
  "Encode LF into a fresh page; return its index."
  (alloc-and-encode bt (lambda (buf) (encode-leaf lf buf))))

(defun cow-interior (bt it)
  (alloc-and-encode bt (lambda (buf) (encode-interior it buf))))

(defun insert-rec (bt n key val)
  "Insert KEY/VAL into the subtree rooted at page N (CoW).  Returns
   (values new-page sep right) — sep/right non-NIL on split."
  (let ((buf (pager:pager-get (btree-pager bt) n)))
    (ecase (page-type buf)
      (#.+pt-leaf+
       (let* ((lf (decode-leaf buf))
              (existing (leaf-find lf key)))
         (when existing
           ;; replace: free any old overflow chain for this slot.
           (let ((old (aref (leaf-vals lf) existing)))
             (when (and (consp old) (eq (car old) :overflow))
               (free-overflow bt (aref (leaf-ovpgs lf) existing)))))
         (multiple-value-bind (stored ovpg) (materialize-value bt val)
           (if existing
               (setf (aref (leaf-vals lf) existing) stored
                     (aref (leaf-ovpgs lf) existing) ovpg)
               (leaf-vector-insert lf (sorted-insert-pos lf key) key stored ovpg)))
         (free-page bt n)
         (cond
           ((leaf-overfull-p lf)
            (multiple-value-bind (left right sep) (split-leaf lf)
              (values (cow-leaf bt left) sep (cow-leaf bt right))))
           (t (values (cow-leaf bt lf) nil nil)))))
      (#.+pt-interior+
       (let* ((it (decode-interior buf))
              (ci (interior-child-index it key))
              (child (aref (interior-children it) ci)))
         (free-page bt n)
         (multiple-value-bind (new-child sep right) (insert-rec bt child key val)
           (setf (aref (interior-children it) ci) new-child)
           (cond
             (sep
              ;; insert separator at position ci, right child at ci+1
              (vector-push-extend nil (interior-keys it))
              (loop for i from (1- (length (interior-keys it))) downto (1+ ci)
                    do (setf (aref (interior-keys it) i) (aref (interior-keys it) (1- i))))
              (setf (aref (interior-keys it) ci) sep)
              (vector-push-extend nil (interior-children it))
              (loop for i from (1- (length (interior-children it))) downto (+ ci 2)
                    do (setf (aref (interior-children it) i) (aref (interior-children it) (1- i))))
              (setf (aref (interior-children it) (1+ ci)) right)
              (cond
                ((interior-overfull-p it)
                 (multiple-value-bind (left rt prom) (split-interior it)
                   (values (cow-interior bt left) prom (cow-interior bt rt))))
                (t (values (cow-interior bt it) nil nil))))
             (t (values (cow-interior bt it) nil nil)))))))))

(defun btree-insert (bt key val)
  "Insert/replace KEY -> VAL.  Keys/values are (unsigned-byte 8) vectors."
  (let ((root (btree-root bt)))
    (when (zerop root)
      ;; empty tree: create the first leaf
      (let ((lf (make-empty-leaf)))
        (multiple-value-bind (stored ovpg) (materialize-value bt val)
          (leaf-vector-insert lf 0 key stored ovpg))
        (setf (btree-root bt) (cow-leaf bt lf))
        (incf (btree-entry-count bt))
        (return-from btree-insert bt)))
    (let ((present (btree-lookup-present-p bt key)))
      (multiple-value-bind (new-root sep right) (insert-rec bt root key val)
        (cond
          (sep
           ;; root split: new interior with two children
           (let ((it (make-interior)))
             (vector-push-extend new-root (interior-children it))
             (vector-push-extend sep (interior-keys it))
             (vector-push-extend right (interior-children it))
             (setf (btree-root bt) (cow-interior bt it))))
          (t (setf (btree-root bt) new-root)))
        (unless present (incf (btree-entry-count bt)))))
    bt))

(defun btree-lookup-present-p (bt key)
  "T iff KEY exists (without reassembling overflow values)."
  (let ((root (btree-root bt)))
    (when (zerop root) (return-from btree-lookup-present-p nil))
    (labels ((descend (n)
               (let ((buf (pager:pager-get (btree-pager bt) n)))
                 (ecase (page-type buf)
                   (#.+pt-interior+
                    (let ((it (decode-interior buf)))
                      (descend (aref (interior-children it)
                                     (interior-child-index it key)))))
                   (#.+pt-leaf+
                    (and (leaf-find (decode-leaf buf) key) t))))))
      (descend root))))

;;; ====================================================================
;;;  Delete  (copy-on-write, with rebalance/merge)
;;; ====================================================================
;;;
;;; delete-rec returns (values new-page underflow-p deleted-p) where new-page is
;;; the CoW replacement for the subtree at N, underflow-p says the subtree is now
;;; below minimum occupancy (parent must rebalance/merge), deleted-p says a key
;;; was actually removed.

;;; Minimum occupancy: a node may shrink to 1 entry/child without forcing a merge
;;; only when it is the root.  For non-root nodes we treat "under half a page of
;;; payload" as underflow, but to keep merges always legal we use a simple count
;;; floor too: a leaf underflows at 0 entries; an interior underflows at 0 keys
;;; (1 child).  Merges are guarded by the combined-encoded-size <= page-size
;;; check, so this is correct though not maximally compact — adequate and simple.

(defun leaf-underflow-p (lf)
  (zerop (length (leaf-keys lf))))

(defun interior-underflow-p (it)
  (zerop (length (interior-keys it))))   ; only one child left

(defun delete-rec (bt n key)
  (let ((buf (pager:pager-get (btree-pager bt) n)))
    (ecase (page-type buf)
      (#.+pt-leaf+
       (let* ((lf (decode-leaf buf))
              (i (leaf-find lf key)))
         (cond
           ((null i) (values n nil nil))   ; not present, no CoW needed
           (t
            ;; free overflow chain if any
            (let ((old (aref (leaf-vals lf) i)))
              (when (and (consp old) (eq (car old) :overflow))
                (free-overflow bt (aref (leaf-ovpgs lf) i))))
            (leaf-vector-delete lf i)
            (free-page bt n)
            (values (cow-leaf bt lf) (leaf-underflow-p lf) t)))))
      (#.+pt-interior+
       (let* ((it (decode-interior buf))
              (ci (interior-child-index it key))
              (child (aref (interior-children it) ci)))
         (multiple-value-bind (new-child uf deleted) (delete-rec bt child key)
           (cond
             ((not deleted)
              ;; nothing changed below; no CoW of this interior needed.
              (values n nil nil))
             (t
              (free-page bt n)
              (setf (aref (interior-children it) ci) new-child)
              (when uf (rebalance-child bt it ci))
              (cond
                ((interior-underflow-p it)
                 (values (cow-interior bt it) t t))
                (t (values (cow-interior bt it) nil t)))))))))))

(defun leaf-vector-delete (lf i)
  (let ((n (length (leaf-keys lf))))
    (loop for j from i below (1- n)
          do (setf (aref (leaf-keys lf) j) (aref (leaf-keys lf) (1+ j))
                   (aref (leaf-vals lf) j) (aref (leaf-vals lf) (1+ j))
                   (aref (leaf-ovpgs lf) j) (aref (leaf-ovpgs lf) (1+ j))))
    (decf (fill-pointer (leaf-keys lf)))
    (decf (fill-pointer (leaf-vals lf)))
    (decf (fill-pointer (leaf-ovpgs lf)))))

;;; Rebalance child CI of interior IT which has underflowed.  We pull in a
;;; sibling: borrow if the sibling is comfortably full, else merge.  To keep the
;;; implementation simple and always-correct we MERGE the underflowed child with
;;; an adjacent sibling whenever the merged node fits in a page; otherwise we
;;; borrow one entry from the fuller sibling.  Children of IT are already CoW
;;; copies fetched fresh here (we re-CoW them).

(defun rebalance-child (bt it ci)
  (let* ((nch (length (interior-children it)))
         ;; pick a sibling (prefer left)
         (left-i (if (> ci 0) (1- ci) nil))
         (right-i (if (< ci (1- nch)) (1+ ci) nil)))
    (cond
      (left-i (merge-or-borrow bt it left-i ci))
      (right-i (merge-or-borrow bt it ci right-i))
      (t nil)))) ; only child; underflow propagates up

(defun page-is-leaf-p (bt n)
  (= (page-type (pager:pager-get (btree-pager bt) n)) +pt-leaf+))

(defun merge-or-borrow (bt it li ri)
  "LI, RI are adjacent child positions in IT (LI = RI-1).  The separator
   IT.keys[LI] sits between them.  Merge the two children into one if they fit,
   else borrow across them.  Updates IT in place (children/keys), CoW'ing the
   rewritten child page(s) and freeing the old ones."
  (let* ((lp (aref (interior-children it) li))
         (rp (aref (interior-children it) ri))
         (sep (aref (interior-keys it) li)))
    (if (page-is-leaf-p bt lp)
        (merge-or-borrow-leaves bt it li ri lp rp)
        (merge-or-borrow-interiors bt it li ri lp rp sep))))

(defun combined-leaf-size (a b)
  "Conservative OVERESTIMATE (full encodings minus one shared header)."
  (+ (leaf-encoded-size a)
     (- (leaf-encoded-size b) +leaf-hdr+)))

(defun merge-or-borrow-leaves (bt it li ri lp rp)
  (let ((la (decode-leaf (pager:pager-get (btree-pager bt) lp)))
        (lb (decode-leaf (pager:pager-get (btree-pager bt) rp))))
    (cond
      ((<= (combined-leaf-size la lb) +page-size+)
       ;; MERGE rp into lp
       (loop for i below (length (leaf-keys lb))
             do (vector-push-extend (aref (leaf-keys lb) i) (leaf-keys la))
                (vector-push-extend (aref (leaf-vals lb) i) (leaf-vals la))
                (vector-push-extend (aref (leaf-ovpgs lb) i) (leaf-ovpgs la)))
       (free-page bt lp) (free-page bt rp)
       (let ((new (cow-leaf bt la)))
         (setf (aref (interior-children it) li) new)
         (interior-remove-key-child it li ri)))
      (t
       ;; BORROW: move one entry from the fuller leaf to the emptier across sep.
       (let ((emptier (if (< (length (leaf-keys la)) (length (leaf-keys lb))) :left :right)))
         (free-page bt lp) (free-page bt rp)
         (cond
           ((eq emptier :left)
            ;; move first entry of lb to end of la
            (vector-push-extend (aref (leaf-keys lb) 0) (leaf-keys la))
            (vector-push-extend (aref (leaf-vals lb) 0) (leaf-vals la))
            (vector-push-extend (aref (leaf-ovpgs lb) 0) (leaf-ovpgs la))
            (leaf-vector-delete lb 0)
            (setf (aref (interior-keys it) li) (copy-seq (aref (leaf-keys lb) 0))))
           (t
            ;; move last entry of la to front of lb
            (let ((j (1- (length (leaf-keys la)))))
              (leaf-vector-insert lb 0 (aref (leaf-keys la) j)
                                  (aref (leaf-vals la) j) (aref (leaf-ovpgs la) j))
              (leaf-vector-delete la j))
            (setf (aref (interior-keys it) li) (copy-seq (aref (leaf-keys lb) 0)))))
         (setf (aref (interior-children it) li) (cow-leaf bt la)
               (aref (interior-children it) ri) (cow-leaf bt lb)))))))

(defun combined-interior-size (a sep b)
  "Conservative OVERESTIMATE of the merged interior's encoded size (sum of both
   full encodings + the separator).  Overestimating only makes us borrow instead
   of merge — always safe; merging only happens when it definitely fits."
  (+ (interior-encoded-size a)
     (interior-key-bytes (length sep))
     (interior-encoded-size b)))

(defun merge-or-borrow-interiors (bt it li ri lp rp sep)
  (let ((ia (decode-interior (pager:pager-get (btree-pager bt) lp)))
        (ib (decode-interior (pager:pager-get (btree-pager bt) rp))))
    (cond
      ((<= (combined-interior-size ia sep ib) +page-size+)
       ;; MERGE: ia + sep + ib
       (vector-push-extend (copy-seq sep) (interior-keys ia))
       (loop for k below (length (interior-keys ib))
             do (vector-push-extend (aref (interior-keys ib) k) (interior-keys ia)))
       (loop for c below (length (interior-children ib))
             do (vector-push-extend (aref (interior-children ib) c) (interior-children ia)))
       (free-page bt lp) (free-page bt rp)
       (let ((new (cow-interior bt ia)))
         (setf (aref (interior-children it) li) new)
         (interior-remove-key-child it li ri)))
      (t
       ;; BORROW across sep (rotate one child+key).
       (free-page bt lp) (free-page bt rp)
       (cond
         ((< (length (interior-keys ia)) (length (interior-keys ib)))
          ;; rotate left: sep down into ia, ib.keys[0] up to sep, ib.child[0] to ia
          (vector-push-extend (copy-seq sep) (interior-keys ia))
          (vector-push-extend (aref (interior-children ib) 0) (interior-children ia))
          (setf (aref (interior-keys it) li) (copy-seq (aref (interior-keys ib) 0)))
          (interior-remove-key-child ib 0 0))
         (t
          ;; rotate right: sep down into ib front, ia.keys[last] up to sep, ia.child[last] to ib front
          (let ((lastk (1- (length (interior-keys ia))))
                (lastc (1- (length (interior-children ia)))))
            (interior-prepend ib (copy-seq sep) (aref (interior-children ia) lastc))
            (setf (aref (interior-keys it) li) (copy-seq (aref (interior-keys ia) lastk)))
            (decf (fill-pointer (interior-keys ia)))
            (decf (fill-pointer (interior-children ia))))))
       (setf (aref (interior-children it) li) (cow-interior bt ia)
             (aref (interior-children it) ri) (cow-interior bt ib))))))

(defun interior-prepend (it key child0)
  "Insert CHILD0 at front of children and KEY at front of keys."
  (vector-push-extend nil (interior-keys it))
  (loop for i from (1- (length (interior-keys it))) downto 1
        do (setf (aref (interior-keys it) i) (aref (interior-keys it) (1- i))))
  (setf (aref (interior-keys it) 0) key)
  (vector-push-extend nil (interior-children it))
  (loop for i from (1- (length (interior-children it))) downto 1
        do (setf (aref (interior-children it) i) (aref (interior-children it) (1- i))))
  (setf (aref (interior-children it) 0) child0))

(defun interior-remove-key-child (it ki ci)
  "Remove key at KI and child at CI from interior IT."
  (loop for j from ki below (1- (length (interior-keys it)))
        do (setf (aref (interior-keys it) j) (aref (interior-keys it) (1+ j))))
  (decf (fill-pointer (interior-keys it)))
  (loop for j from ci below (1- (length (interior-children it)))
        do (setf (aref (interior-children it) j) (aref (interior-children it) (1+ j))))
  (decf (fill-pointer (interior-children it))))

(defun btree-delete (bt key)
  "Delete KEY if present."
  (let ((root (btree-root bt)))
    (when (zerop root) (return-from btree-delete bt))
    (multiple-value-bind (new-root uf deleted) (delete-rec bt root key)
      (declare (ignore uf))
      (when deleted
        (decf (btree-entry-count bt))
        ;; collapse a root interior that has shrunk to a single child
        (let ((nrbuf (pager:pager-get (btree-pager bt) new-root)))
          (when (= (page-type nrbuf) +pt-interior+)
            (let ((it (decode-interior nrbuf)))
              (when (= (length (interior-children it)) 1)
                (let ((only (aref (interior-children it) 0)))
                  (free-page bt new-root)
                  (setf new-root only))))))
        ;; if the root leaf is now empty, the tree is empty
        (let ((nrbuf (pager:pager-get (btree-pager bt) new-root)))
          (when (and (= (page-type nrbuf) +pt-leaf+)
                     (zerop (length (leaf-keys (decode-leaf nrbuf)))))
            (free-page bt new-root)
            (setf new-root 0)))
        (setf (btree-root bt) new-root)))
    bt))

;;; ====================================================================
;;;  Cursor — ordered forward iteration
;;; ====================================================================
;;;
;;; A simple stack-based in-order walk.  Each cursor element is (page . idx).
;;; cursor-first descends to the leftmost leaf; cursor-next advances.

(defstruct (cursor (:constructor %make-cursor))
  btree
  stack         ; list of (page-index . next-child-index) for interiors
  leaf          ; current decoded leaf or NIL
  leaf-idx)     ; index within current leaf

(defun btree-cursor (bt) (%make-cursor :btree bt))

(defun cursor-descend-left (cur page)
  "From PAGE, descend to the leftmost leaf, pushing interior frames."
  (let ((bt (cursor-btree cur)))
    (loop
      (let ((buf (pager:pager-get (btree-pager bt) page)))
        (ecase (page-type buf)
          (#.+pt-interior+
           (let ((it (decode-interior buf)))
             ;; push frame: we're consuming child 0, next is child 1
             (push (cons it 1) (cursor-stack cur))
             (setf page (aref (interior-children it) 0))))
          (#.+pt-leaf+
           (setf (cursor-leaf cur) (decode-leaf buf)
                 (cursor-leaf-idx cur) 0)
           (return)))))))

(defun cursor-first (cur)
  "Position CUR at the first (smallest) key.  Returns T if any, NIL if empty."
  (let* ((bt (cursor-btree cur))
         (root (btree-root bt)))
    (setf (cursor-stack cur) nil (cursor-leaf cur) nil (cursor-leaf-idx cur) nil)
    (when (zerop root) (return-from cursor-first nil))
    (cursor-descend-left cur root)
    (cursor-skip-empty-leaves cur)))

(defun cursor-skip-empty-leaves (cur)
  "Ensure CUR sits on a non-empty leaf entry, advancing across empty leaves.
   Returns T if positioned on an entry, NIL if exhausted."
  (loop
    (let ((lf (cursor-leaf cur)))
      (when (and lf (< (cursor-leaf-idx cur) (length (leaf-keys lf))))
        (return t))
      ;; current leaf exhausted; pop interior frames to find next subtree
      (unless (cursor-advance-subtree cur)
        (return nil)))))

(defun cursor-advance-subtree (cur)
  "Pop frames until one has an unconsumed child, descend its left spine.
   Returns T if a new leaf was loaded, NIL if the tree is exhausted."
  (let ((bt (cursor-btree cur)))
    (loop
      (when (null (cursor-stack cur))
        (setf (cursor-leaf cur) nil)
        (return nil))
      (destructuring-bind (it . next) (first (cursor-stack cur))
        (cond
          ((< next (length (interior-children it)))
           (setf (cdr (first (cursor-stack cur))) (1+ next))
           (cursor-descend-left cur (aref (interior-children it) next))
           (return t))
          (t (pop (cursor-stack cur))))))))

(defun cursor-next (cur)
  "Advance to the next entry.  Returns T if positioned on an entry, else NIL."
  (let ((lf (cursor-leaf cur)))
    (when (null lf) (return-from cursor-next nil))
    (incf (cursor-leaf-idx cur))
    (cursor-skip-empty-leaves cur)))

(defun cursor-key (cur)
  (let ((lf (cursor-leaf cur)))
    (when (and lf (< (cursor-leaf-idx cur) (length (leaf-keys lf))))
      (aref (leaf-keys lf) (cursor-leaf-idx cur)))))

(defun cursor-value (cur)
  (let ((lf (cursor-leaf cur)))
    (when (and lf (< (cursor-leaf-idx cur) (length (leaf-keys lf))))
      (let ((val (aref (leaf-vals lf) (cursor-leaf-idx cur))))
        (if (and (consp val) (eq (car val) :overflow))
            (read-overflow (cursor-btree cur)
                           (aref (leaf-ovpgs lf) (cursor-leaf-idx cur)))
            val)))))

;;; ====================================================================
;;;  Persistent freelist — serialize the free set, commit-atomic
;;; ====================================================================
;;;
;;; THE FREE SET AS OF THIS COMMIT.  Three disjoint groups of pages become free
;;; (or stay free) when this txn commits:
;;;   R = the pager freelist now      — pages already free in the committed state
;;;                                     (reusable RIGHT NOW; not in the old tree).
;;;   P = pending-frees this txn      — committed-tree pages we freed; still live
;;;                                     under the OLD meta, so NOT reusable yet.
;;;   O = old freelist-chain pages    — they hold the OLD meta's freelist; also
;;;                                     still live under the OLD meta, NOT reusable.
;;; After this commit's meta is durable, all of R∪P∪O are free and reusable.
;;;
;;; SELF-ALLOCATION SAFETY.  Storing the set itself consumes pages (the freelist
;;; pages), and we must write them BEFORE the meta (same sync as the tree data).
;;; A page we write pre-meta MUST NOT be one the OLD live meta still references —
;;; else a crash before the meta swap would corrupt OLD-meta recovery.  So the
;;; freelist-page storage may come ONLY from R (free in the committed state) or
;;; from a fresh dev-grow — exactly what btree-alloc/pager-alloc draw from; never
;;; from P or O.  Those allocations are txn-allocated (unreferenced by any meta),
;;; so they are safe pre-meta writes.
;;;
;;; CONVERGENCE.  Let S = R∪P∪O (the candidate free set).  We must pick K
;;; freelist pages and persist F = S minus whichever of those K came out of S
;;; (alloc from R removes from S; a grown page does not).  K must satisfy
;;; ceil(|F| / cap) <= K.  Since drawing a freelist page from S shrinks |F| by 1
;;; while adding 1 to K, both sides move the right way; iterating K upward from
;;; ceil(|S|/cap) converges immediately.  We compute K against the worst case
;;; (none drawn from S, |F| = |S|), so K is always sufficient regardless of how
;;; many allocations actually grew the device; any slack just leaves the last
;;; freelist page partly empty (or one spare page on the chain), reclaimed next
;;; commit.

(defun compute-free-set (bt)
  "The set S = R∪P∪O of pages free as of this commit, as a list (no dups; the
   three groups are disjoint by construction)."
  (let ((s (pager::pager-freelist-indices (btree-pager bt))))   ; R
    (dolist (n (btree-pending-frees bt)) (push n s))            ; P
    ;; O — the old committed freelist chain pages (the pages themselves, which
    ;; held the previous free set; they are now reclaimable).
    (let ((p (btree-committed-freelist-head bt)))
      (loop while (/= p 0)
            do (multiple-value-bind (next idx)
                   (decode-freelist-chunk (pager:pager-get (btree-pager bt) p))
                 (declare (ignore idx))
                 (push p s)
                 (setf p next))))
    s))

(defun freelist-pages-needed (n cap)
  "How many freelist pages K to persist N free indices, accounting for the fact
   that each freelist page we draw from the free set would itself shrink N.  We
   size for the WORST case (no page drawn from the set), so K is always enough."
  (if (zerop n) 0 (ceiling n cap)))

(defun write-freelist (bt)
  "Serialize the free set as of this commit into a fresh on-disk freelist chain.
   Returns (values head count) for the new META.  Pages for the chain are
   allocated via BTREE-ALLOC (drawn from R or a fresh grow — never from P/O), so
   writing them pre-meta cannot corrupt OLD-meta recovery.  Self-allocation-safe
   per the convergence note above."
  (let* ((cap (freelist-capacity))
         (s (compute-free-set bt))
         (k (freelist-pages-needed (length s) cap)))
    (when (zerop k)
      (return-from write-freelist (values 0 0)))
    ;; Allocate the K chain pages first.  Each alloc may consume a page from S
    ;; (if it came from R, it's an EQ member of S) — remove those from the set we
    ;; persist so we never record a page that now holds the freelist itself.
    (let ((chain (loop repeat k collect (btree-alloc bt)))
          (taken (make-hash-table)))
      (dolist (n chain) (setf (gethash n taken) t))
      (let* ((free (remove-if (lambda (n) (gethash n taken)) s))
             (free-vec (coerce free 'vector))
             (count (length free-vec)))
        ;; Distribute COUNT entries across the K pages (<= cap each).  K was sized
        ;; for the worst case so it always fits; the tail page may be short/empty.
        (loop with off = 0
              for tail on chain
              for page = (car tail)
              for next = (if (cdr tail) (cadr tail) 0)
              for this = (min cap (max 0 (- count off)))
              do (let ((buf (pager:pager-get (btree-pager bt) page)))
                   (encode-freelist buf next free-vec off this)
                   (pager:pager-dirty (btree-pager bt) page))
                 (incf off this))
        (values (first chain) count)))))

;;; ====================================================================
;;;  Commit — flush, sync, swap meta, sync
;;; ====================================================================

(defun btree-commit (bt)
  "Atomically commit the current tree state.  Serialize the free set into a fresh
   on-disk freelist chain, flush+sync all data + freelist pages, then write the
   new META (referencing that chain) into the inactive slot and flush+sync — the
   commit point.  The freelist becomes live atomically with the meta."
  (let* ((pager (btree-pager bt))
         (new-txn (1+ (btree-txn-id bt)))
         (target (if (= (btree-live-slot bt) +meta-slot-0+) +meta-slot-1+ +meta-slot-0+)))
    ;; 1a. serialize the free set into a fresh freelist chain (allocates only from
    ;;     R / fresh grow — never from the still-live P/O pages).
    (multiple-value-bind (fl-head fl-count) (write-freelist bt)
      (let ((m (make-meta :txn-id new-txn
                          :root (btree-root bt)
                          :freelist-head fl-head
                          :free-count fl-count
                          :entry-count (btree-entry-count bt)
                          :high-water (btree-high-water bt))))
        ;; 1b. all tree/data/freelist pages durable BEFORE the meta references them
        (pager:pager-flush pager)
        (pager:pager-sync pager)
        ;; 2. write the new meta into the inactive slot.  The two meta slots are
        ;;    FIXED page locations (0/1) — not CoW-relocatable — so we encode into
        ;;    the slot's buffer and dirty it in the same synchronous step (nothing
        ;;    reads or evicts between, and a torn write fails the checksum on
        ;;    reopen, falling back to the other slot).
        (let ((buf (pager:pager-get pager target)))
          (encode-meta m buf)
          (pager:pager-dirty pager target))
        ;; 3. the commit point
        (pager:pager-flush pager)
        (pager:pager-sync pager)
        (setf (btree-txn-id bt) new-txn
              (btree-live-slot bt) target)
        ;; The just-committed meta no longer references the OLD tree's pages, the
        ;; OLD freelist chain, or the now-superseded deferred frees — and the meta
        ;; swap is durable — so all deferred pages (P) AND the old freelist chain
        ;; (O) are now safe to reuse.  Return them to the pager freelist; that
        ;; in-memory set now matches exactly the free set we just persisted.
        (dolist (n (btree-pending-frees bt)) (pager:pager-free pager n))
        (let ((p (btree-committed-freelist-head bt)))
          (loop while (/= p 0)
                do (multiple-value-bind (next idx)
                       (decode-freelist-chunk (pager:pager-get pager p))
                     (declare (ignore idx))
                     (pager:pager-free pager p)
                     (setf p next))))
        (setf (btree-pending-frees bt) '()
              (btree-committed-freelist-head bt) fl-head
              (btree-committed-free-count bt) fl-count)
        (clrhash (btree-txn-allocated bt))
        bt))))
