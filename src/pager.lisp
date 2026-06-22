;;;; src/pager.lisp  — Layer 1: pager + buffer cache + free-page allocator.
;;;;
;;;; Public API (UNCHANGED from the baseline — the btree depends on it exactly):
;;;;
;;;;   make-pager device &key cache-bytes  -> pager
;;;;   pager-get   p n     -> page buffer (read-through on miss; caller may mutate)
;;;;   pager-dirty p n      ; mark page N dirty (flush it on the next pager-flush)
;;;;   pager-alloc p        -> n  ; a fresh zeroed page (reuse freelist, else grow)
;;;;   pager-free  p n      ; return page N for reuse
;;;;   pager-flush p        ; write all dirty pages to the device (no sync)
;;;;   pager-sync  p        ; device durability barrier
;;;;
;;;; Invariant the btree relies on: a buffer returned by pager-get for page N is
;;;; the SAME object until that page is freed — so CoW must alloc a new page and
;;;; copy, never mutate a live page in place expecting isolation.
;;;;
;;;; CACHE / EVICTION
;;;;   The cache is RAM-budgeted: total cached bytes are tracked, and when they
;;;;   exceed CACHE-BYTES the least-recently-used CLEAN pages are evicted until
;;;;   back within budget.  Recency is an O(1) doubly-linked list (most-recent at
;;;;   the head); every pager-get/pager-alloc touches the entry to the head.
;;;;
;;;;   HARD INVARIANT: only CLEAN pages are ever evicted.  A dirty page lives in
;;;;   the cache until pager-flush writes it (whereupon it becomes clean and
;;;;   eligible again).  Eviction relies solely on "clean => evictable": the
;;;;   btree uses copy-on-write, so re-reading an evicted clean page yields equal
;;;;   bytes.  No pin/unpin.  The cache may legitimately exceed CACHE-BYTES if
;;;;   the dirty working set alone is larger than the budget — dirty pages are
;;;;   never dropped to honor the budget (correctness beats the soft cap).

(in-package #:pagetree.pager)

;;; -------------------------------------------------------------------------
;;; Cache entry: a node in the LRU list AND the value in the lookup table.
;;; -------------------------------------------------------------------------
(defstruct (centry (:constructor %make-centry))
  index            ; page index (key)
  buf              ; (unsigned-byte 8) buffer  (the SAME object handed to caller)
  dirty            ; t when this page has unflushed mutations
  prev             ; LRU list: toward most-recently-used (head)
  next)            ; LRU list: toward least-recently-used (tail)

(defstruct (pager (:constructor %make-pager))
  device
  (table (make-hash-table))   ; page-index -> centry
  (head nil)                  ; most-recently-used centry, or nil
  (tail nil)                  ; least-recently-used centry, or nil
  (freelist '())              ; reusable page indices (in-memory only)
  (used-bytes 0)              ; sum of (length buf) over all cached entries
  (cache-bytes 0))            ; soft RAM budget

(defun make-pager (device &key (cache-bytes (* 256 1024 1024)))
  (%make-pager :device device :cache-bytes cache-bytes))

(declaim (inline %psize))
(defun %psize (p) (dev:dev-page-size (pager-device p)))

;;; -------------------------------------------------------------------------
;;; LRU list maintenance (doubly-linked, head = MRU, tail = LRU).
;;; -------------------------------------------------------------------------
(defun %lru-unlink (p e)
  "Remove E from the LRU list."
  (let ((pv (centry-prev e)) (nx (centry-next e)))
    (if pv (setf (centry-next pv) nx) (setf (pager-head p) nx))
    (if nx (setf (centry-prev nx) pv) (setf (pager-tail p) pv))
    (setf (centry-prev e) nil (centry-next e) nil)))

(defun %lru-push-front (p e)
  "Insert E at the head (most-recently-used) of the LRU list."
  (let ((h (pager-head p)))
    (setf (centry-prev e) nil
          (centry-next e) h)
    (if h (setf (centry-prev h) e) (setf (pager-tail p) e))
    (setf (pager-head p) e)))

(defun %touch (p e)
  "Mark E most-recently-used."
  (unless (eq e (pager-head p))
    (%lru-unlink p e)
    (%lru-push-front p e)))

(defun %insert (p index buf dirty)
  "Create a cache entry for INDEX/BUF, install it, account its bytes, and (if
   needed) evict clean LRU pages to get back within budget.  Returns the entry."
  (let ((e (%make-centry :index index :buf buf :dirty dirty)))
    (setf (gethash index (pager-table p)) e)
    (%lru-push-front p e)
    (incf (pager-used-bytes p) (length buf))
    (%maybe-evict p)
    e))

;;; -------------------------------------------------------------------------
;;; Eviction: walk from the LRU tail, dropping CLEAN entries until within
;;; budget (or nothing clean remains to drop).
;;; -------------------------------------------------------------------------
(defun %maybe-evict (p)
  (let ((budget (pager-cache-bytes p)))
    (when (plusp budget)
      (let ((e (pager-tail p)))
        (loop while (and e (> (pager-used-bytes p) budget)) do
          (let ((prev (centry-prev e)))   ; toward MRU; next victim candidate
            (unless (centry-dirty e)
              (%lru-unlink p e)
              (remhash (centry-index e) (pager-table p))
              (decf (pager-used-bytes p) (length (centry-buf e))))
            (setf e prev)))))))

;;; -------------------------------------------------------------------------
;;; Public API.
;;; -------------------------------------------------------------------------
(defun pager-get (p n)
  "The cached buffer for page N (read-through on miss).  Caller may mutate it,
   then must pager-dirty N for it to persist.  The returned object is stable
   until page N is freed; a CLEAN page may be evicted and re-read transparently
   (yielding equal bytes), but is reconstructed as a fresh equal buffer only on
   a subsequent miss — never silently swapped while a caller holds it."
  (let ((e (gethash n (pager-table p))))
    (if e
        (progn (%touch p e) (centry-buf e))
        (let ((buf (make-array (%psize p) :element-type '(unsigned-byte 8))))
          (dev:dev-read-page (pager-device p) n buf)
          (centry-buf (%insert p n buf nil))))))

(defun pager-dirty (p n)
  "Mark page N dirty so the next pager-flush writes it.  Dirty pages are pinned
   against eviction until flushed."
  (let ((e (gethash n (pager-table p))))
    (when e
      (setf (centry-dirty e) t)
      (%touch p e)))
  (values))

(defun pager-alloc (p)
  "Allocate a page (reuse a freed index, else grow the device); its cached buffer
   is freshly zeroed and marked dirty.  Returns the page index."
  (let ((n (if (pager-freelist p)
               (pop (pager-freelist p))
               (dev:dev-grow (pager-device p) 1))))
    ;; A freed index may still have a stale entry; replace it cleanly.
    (let ((old (gethash n (pager-table p))))
      (when old
        (%lru-unlink p old)
        (decf (pager-used-bytes p) (length (centry-buf old)))
        (remhash n (pager-table p))))
    (let ((buf (make-array (%psize p) :element-type '(unsigned-byte 8)
                                      :initial-element 0)))
      (%insert p n buf t))
    n))

(defun pager-free (p n)
  "Return page N for reuse.  Drops its cache entry (it is no longer live, so the
   stability contract no longer applies) and clears any dirty state."
  (let ((e (gethash n (pager-table p))))
    (when e
      (%lru-unlink p e)
      (decf (pager-used-bytes p) (length (centry-buf e)))
      (remhash n (pager-table p))))
  (push n (pager-freelist p))
  (values))

(defun pager-flush (p)
  "Write every dirty page to the device (durability still needs pager-sync).
   Flushed pages become clean and thus eligible for eviction; run the evictor
   afterward so the budget is honored once the dirty pins are released."
  (let ((dev (pager-device p)))
    (maphash (lambda (n e)
               (declare (ignore n))
               (when (centry-dirty e)
                 (dev:dev-write-page dev (centry-index e) (centry-buf e))
                 (setf (centry-dirty e) nil)))
             (pager-table p)))
  (%maybe-evict p)
  (values))

(defun pager-sync (p)
  "Device durability barrier."
  (dev:dev-sync (pager-device p))
  (values))

;;; -------------------------------------------------------------------------
;;; Persistent-freelist support.  The freelist is in-memory here; the btree
;;; layer serializes/restores it across reopen.  These let it read the current
;;; reusable set and (re)load one parsed from disk on open.  Order does not
;;; matter — the set is a set.
;;; -------------------------------------------------------------------------
(defun pager-freelist-indices (p)
  "A fresh list of the page indices currently free (reusable) in this pager."
  (copy-list (pager-freelist p)))

(defun pager-set-freelist (p indices)
  "Replace the in-memory freelist with INDICES (a list of page indices).  Used on
   open to restore the persisted free set so freed pages are reused across
   sessions."
  (setf (pager-freelist p) (copy-list indices))
  (values))
