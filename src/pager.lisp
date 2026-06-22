;;;; src/pager.lisp  — Layer 1: pager + buffer cache + free-page allocator.
;;;;
;;;; BASELINE (correct, minimal) so the btree/oracle can build and run today.
;;;; The cache is currently unbounded (a hash table) — Agent 1 productionizes
;;;; this into a RAM-budgeted LRU/clock cache with clean-page eviction and
;;;; persistent free-page reclamation, KEEPING THIS EXACT API:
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

(in-package #:pagetree.pager)

(defstruct (pager (:constructor %make-pager))
  device
  (cache (make-hash-table))     ; page-index -> (unsigned-byte 8) buffer
  (dirtyset (make-hash-table))  ; page-index -> t
  (freelist '())                ; reusable page indices
  (cache-bytes 0))

(defun make-pager (device &key (cache-bytes (* 256 1024 1024)))
  (%make-pager :device device :cache-bytes cache-bytes))

(declaim (inline %psize))
(defun %psize (p) (dev:dev-page-size (pager-device p)))

(defun pager-get (p n)
  "The cached buffer for page N (read-through on miss).  Caller may mutate it,
   then must pager-dirty N for it to persist."
  (or (gethash n (pager-cache p))
      (let ((buf (make-array (%psize p) :element-type '(unsigned-byte 8))))
        (dev:dev-read-page (pager-device p) n buf)
        (setf (gethash n (pager-cache p)) buf))))

(defun pager-dirty (p n) (setf (gethash n (pager-dirtyset p)) t) (values))

(defun pager-alloc (p)
  "Allocate a page (reuse a freed index, else grow the device); its cached buffer
   is freshly zeroed and marked dirty.  Returns the page index."
  (let ((n (if (pager-freelist p)
               (pop (pager-freelist p))
               (dev:dev-grow (pager-device p) 1))))
    (setf (gethash n (pager-cache p))
          (make-array (%psize p) :element-type '(unsigned-byte 8) :initial-element 0))
    (setf (gethash n (pager-dirtyset p)) t)
    n))

(defun pager-free (p n)
  (push n (pager-freelist p))
  (remhash n (pager-dirtyset p))
  (values))

(defun pager-flush (p)
  "Write every dirty page to the device (durability still needs pager-sync)."
  (maphash (lambda (n _)
             (declare (ignore _))
             (dev:dev-write-page (pager-device p) n (gethash n (pager-cache p))))
           (pager-dirtyset p))
  (clrhash (pager-dirtyset p))
  (values))

(defun pager-sync (p) (dev:dev-sync (pager-device p)) (values))
