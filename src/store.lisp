;;;; src/store.lisp — public KV API: store lifecycle, transactions, cursors.
;;;;
;;;; Ties device + pager + btree together.  Single-writer: at most one write
;;;; txn at a time; reads see the last committed root.  with-write-txn commits
;;;; on normal exit and aborts on a non-local exit (unwind).

(in-package #:pagetree)

(define-condition pagetree-error (error)
  ((message :initarg :message :initform nil :reader pagetree-error-message))
  (:report (lambda (c s)
             (format s "pagetree error~@[: ~a~]" (pagetree-error-message c)))))

(define-condition corrupt-store (pagetree-error) ())

;;; ---------------------------------------------------------------------
;;;  Store / transaction objects
;;; ---------------------------------------------------------------------

(defstruct store
  device
  pager
  btree            ; the open btree (its root tracks the last committed state)
  path
  (write-active nil)) ; a write txn is in flight

(defstruct txn
  store
  (mode :read)     ; :read or :write
  (open t))        ; nil once committed/aborted

;;; ---------------------------------------------------------------------
;;;  open / close
;;; ---------------------------------------------------------------------

(defun open-store (path &key page-size cache-bytes create)
  "Open (or create) a store.  PATH NIL => in-RAM (mem device); otherwise a file
   device.  Returns a STORE."
  (declare (ignore create))
  (let* ((ps (or page-size pagetree.device:+default-page-size+))
         (device (if (null path)
                     (pagetree.device:make-mem-device :page-size ps)
                     (pagetree.device:make-file-device path :page-size ps :create t)))
         (pager (if cache-bytes
                    (pagetree.pager:make-pager device :cache-bytes cache-bytes)
                    (pagetree.pager:make-pager device)))
         (btree (pagetree.btree:btree-open pager)))
    (make-store :device device :pager pager :btree btree :path path)))

(defun close-store (store)
  "Flush and close the store.  (Mem devices simply drop; nothing to do.)"
  (when (store-pager store)
    (pagetree.pager:pager-flush (store-pager store))
    (pagetree.pager:pager-sync (store-pager store)))
  (setf (store-pager store) nil
        (store-btree store) nil)
  t)

;;; ---------------------------------------------------------------------
;;;  Transactions
;;; ---------------------------------------------------------------------

(defun begin-txn (store mode)
  (when (and (eq mode :write) (store-write-active store))
    (error 'pagetree-error :message "a write transaction is already active"))
  (when (eq mode :write) (setf (store-write-active store) t))
  (make-txn :store store :mode mode))

(defun commit-txn (txn)
  "Commit a write txn (no-op for a read txn).  After commit the txn is closed."
  (unless (txn-open txn)
    (error 'pagetree-error :message "transaction is already closed"))
  (let ((store (txn-store txn)))
    (when (eq (txn-mode txn) :write)
      (pagetree.btree:btree-commit (store-btree store))
      (setf (store-write-active store) nil)))
  (setf (txn-open txn) nil)
  t)

(defun abort-txn (txn)
  "Abort a txn.  For a write txn, re-open the btree from the last committed meta
   so any uncommitted CoW pages are discarded (they're just unreferenced free
   space; the live meta still points at the old root)."
  (unless (txn-open txn)
    (return-from abort-txn t))
  (let ((store (txn-store txn)))
    (when (eq (txn-mode txn) :write)
      ;; Discard in-memory dirty state and re-derive the tree from the live meta.
      (let* ((device (store-device store))
             (pager (pagetree.pager:make-pager device)))
        (setf (store-pager store) pager
              (store-btree store) (pagetree.btree:btree-open pager)))
      (setf (store-write-active store) nil)))
  (setf (txn-open txn) nil)
  t)

(defmacro with-write-txn ((txn store) &body body)
  "Run BODY with a write txn bound to TXN; commit on normal exit, abort on a
   non-local exit (unwind)."
  (let ((ok (gensym "OK")) (s (gensym "STORE")))
    `(let* ((,s ,store)
            (,txn (begin-txn ,s :write))
            (,ok nil))
       (unwind-protect
            (multiple-value-prog1 (progn ,@body)
              (commit-txn ,txn)
              (setf ,ok t))
         (unless ,ok
           (when (txn-open ,txn) (abort-txn ,txn)))))))

(defmacro with-read-txn ((txn store) &body body)
  "Run BODY with a read txn bound to TXN (snapshot = last committed root)."
  (let ((s (gensym "STORE")))
    `(let* ((,s ,store)
            (,txn (begin-txn ,s :read)))
       (unwind-protect (progn ,@body)
         (when (txn-open ,txn) (setf (txn-open ,txn) nil))))))

;;; ---------------------------------------------------------------------
;;;  KV operations
;;; ---------------------------------------------------------------------

(defun %bt (txn) (store-btree (txn-store txn)))

(defun %as-bytes (v)
  (if (typep v '(simple-array (unsigned-byte 8) (*)))
      v
      (coerce v '(simple-array (unsigned-byte 8) (*)))))

(defun tput (txn key val)
  "Insert/replace KEY -> VAL (byte vectors).  Requires a write txn."
  (unless (eq (txn-mode txn) :write)
    (error 'pagetree-error :message "tput requires a write transaction"))
  (pagetree.btree:btree-insert (%bt txn) (%as-bytes key) (%as-bytes val))
  t)

(defun tget (txn key)
  "Return the value for KEY, or NIL."
  (pagetree.btree:btree-lookup (%bt txn) (%as-bytes key)))

(defun tdel (txn key)
  "Delete KEY if present.  Requires a write txn."
  (unless (eq (txn-mode txn) :write)
    (error 'pagetree-error :message "tdel requires a write transaction"))
  (pagetree.btree:btree-delete (%bt txn) (%as-bytes key))
  t)

;;; ---------------------------------------------------------------------
;;;  Cursor (ordered forward scan)
;;; ---------------------------------------------------------------------

(defstruct cursor inner)

(defun tcursor (txn)
  (make-cursor :inner (pagetree.btree:btree-cursor (%bt txn))))

(defun cursor-first (cur)
  (pagetree.btree::cursor-first (cursor-inner cur)))

(defun cursor-next (cur)
  (pagetree.btree::cursor-next (cursor-inner cur)))

(defun cursor-key (cur)
  (pagetree.btree::cursor-key (cursor-inner cur)))

(defun cursor-value (cur)
  (pagetree.btree::cursor-value (cursor-inner cur)))
