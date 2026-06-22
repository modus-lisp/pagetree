;;;; src/store.lisp — public KV API: store lifecycle, transactions, cursors.
;;;;
;;;; STUB — owned by the "tree" agent.  Tie device + pager + btree together:
;;;; open-store/close-store; with-write-txn (commit on normal exit, abort on
;;;; unwind) and with-read-txn; tput/tget/tdel; ordered cursor.  Keys/values are
;;;; (unsigned-byte 8) vectors.

(in-package #:pagetree)

(define-condition pagetree-error (error) ())
(define-condition corrupt-store (pagetree-error) ())

(defun open-store (path &key page-size cache-bytes create)
  (declare (ignore path page-size cache-bytes create))
  (error "open-store: stub"))
(defun close-store (store) (declare (ignore store)) (error "close-store: stub"))
(defmacro with-write-txn ((txn store) &body body) (declare (ignore txn store body)) `(error "with-write-txn: stub"))
(defmacro with-read-txn ((txn store) &body body) (declare (ignore txn store body)) `(error "with-read-txn: stub"))
(defun commit-txn (txn) (declare (ignore txn)) (error "commit-txn: stub"))
(defun abort-txn (txn) (declare (ignore txn)) (error "abort-txn: stub"))
(defun tput (txn key val) (declare (ignore txn key val)) (error "tput: stub"))
(defun tget (txn key) (declare (ignore txn key)) (error "tget: stub"))
(defun tdel (txn key) (declare (ignore txn key)) (error "tdel: stub"))
(defun tcursor (txn) (declare (ignore txn)) (error "tcursor: stub"))
(defun cursor-first (cur) (declare (ignore cur)) (error "cursor-first: stub"))
(defun cursor-next (cur) (declare (ignore cur)) (error "cursor-next: stub"))
(defun cursor-key (cur) (declare (ignore cur)) (error "cursor-key: stub"))
(defun cursor-value (cur) (declare (ignore cur)) (error "cursor-value: stub"))
