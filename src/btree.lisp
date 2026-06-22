;;;; src/btree.lisp — Layer 2: copy-on-write B+tree.
;;;;
;;;; STUB — owned by the "tree" agent.  Implement CoW insert/lookup/delete over
;;;; the pager (pagetree.pager): every modified page on the root-to-leaf path is
;;;; copied to a freshly pager-alloc'd page; old pages are pager-free'd; commit
;;;; flushes dirty pages, syncs, then writes the new META into the inactive of
;;;; the two meta slots (pages 0/1) and syncs again — the atomic commit point
;;;; (no WAL).  Plus an ordered cursor for set-digest scans.

(in-package #:pagetree.btree)

(defun btree-open (pager) (declare (ignore pager)) (error "btree-open: stub"))
(defun btree-lookup (bt key) (declare (ignore bt key)) (error "btree-lookup: stub"))
(defun btree-insert (bt key val) (declare (ignore bt key val)) (error "btree-insert: stub"))
(defun btree-delete (bt key) (declare (ignore bt key)) (error "btree-delete: stub"))
(defun btree-commit (bt) (declare (ignore bt)) (error "btree-commit: stub"))
(defun btree-root (bt) (declare (ignore bt)) (error "btree-root: stub"))
(defun btree-cursor (bt) (declare (ignore bt)) (error "btree-cursor: stub"))
