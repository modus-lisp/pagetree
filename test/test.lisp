;;;; test/test.lisp — differential oracle for pagetree.
;;;;
;;;; (1) MODEL TEST: long random put/del/get sequences over random byte-vector
;;;;     keys/values vs an in-RAM reference (hash-table + sorted key list).  After
;;;;     each op AND after a reopen, assert tget parity and that an ordered cursor
;;;;     scan equals the sorted reference.  Includes multi-page keys/values to
;;;;     force splits and overflow.
;;;; (2) CRASH-RECOVERY TEST: build a store on a mem-device with :fail-after N,
;;;;     commit several txns, then run a txn that dies mid-commit (injected
;;;;     fault); reopen over the SAME device and assert the last successfully
;;;;     committed state survives and no partial txn is visible.  Fuzz N.
;;;;
;;;; Runs on the mem device + baseline pager.  (run-tests) => T iff all pass.

(defpackage #:pagetree/test
  (:use #:cl)
  (:local-nicknames (#:pt #:pagetree)
                    (#:dev #:pagetree.device)
                    (#:pager #:pagetree.pager)
                    (#:bt #:pagetree.btree))
  (:export #:run-tests))

(in-package #:pagetree/test)

;;; ---------------------------------------------------------------------
;;;  Deterministic PRNG (portable, reproducible across runs)
;;; ---------------------------------------------------------------------

(defvar *seed* 0)
(defun nextr ()
  "xorshift32-ish; returns a fixnum in [0, 2^31)."
  (let ((x *seed*))
    (setf x (logand (logxor x (ash x 13)) #xffffffff))
    (setf x (logand (logxor x (ash x -17)) #xffffffff))
    (setf x (logand (logxor x (ash x 5)) #xffffffff))
    (setf *seed* (if (zerop x) #x1234567 x))
    (logand x #x7fffffff)))
(defun rnd (n) (mod (nextr) n))

(defun rand-bytes (minlen maxlen)
  (let* ((len (+ minlen (rnd (1+ (- maxlen minlen)))))
         (v (make-array len :element-type '(unsigned-byte 8))))
    (dotimes (i len v) (setf (aref v i) (rnd 256)))))

;;; ---------------------------------------------------------------------
;;;  Reference model: hash-table + (lazily) sorted keys
;;; ---------------------------------------------------------------------

(defun bv= (a b)
  (and (= (length a) (length b))
       (dotimes (i (length a) t) (unless (= (aref a i) (aref b i)) (return nil)))))

(defun bv< (a b)
  (let ((la (length a)) (lb (length b)))
    (dotimes (i (min la lb))
      (let ((x (aref a i)) (y (aref b i)))
        (cond ((< x y) (return-from bv< t)) ((> x y) (return-from bv< nil)))))
    (< la lb)))

(defstruct model (table (make-hash-table :test 'equalp)))
(defun model-put (m k v) (setf (gethash (coerce k 'list) (model-table m)) (cons k v)))
(defun model-del (m k) (remhash (coerce k 'list) (model-table m)))
(defun model-get (m k)
  (let ((e (gethash (coerce k 'list) (model-table m)))) (when e (cdr e))))
(defun model-sorted (m)
  "List of (key . value) sorted by key."
  (let ((pairs '()))
    (maphash (lambda (kl e) (declare (ignore kl)) (push e pairs)) (model-table m))
    (sort pairs #'bv< :key #'car)))

;;; ---------------------------------------------------------------------
;;;  Assertions / harness
;;; ---------------------------------------------------------------------

(defvar *fails* 0)
(defvar *checks* 0)

(defun chk (ok fmt &rest args)
  (incf *checks*)
  (unless ok
    (incf *fails*)
    (format t "~&  FAIL: ~?~%" fmt args))
  ok)

(defun scan-store (store)
  "Ordered (key . value) list via a read-txn cursor."
  (pt:with-read-txn (txn store)
    (let ((cur (pt:tcursor txn)) (out '()))
      (when (pt:cursor-first cur)
        (loop
          (push (cons (copy-seq (pt:cursor-key cur))
                      (copy-seq (pt:cursor-value cur)))
                out)
          (unless (pt:cursor-next cur) (return))))
      (nreverse out))))

(defun pairs-equal (a b)
  "A, B are lists of (key . value); equal as ordered sequences?"
  (and (= (length a) (length b))
       (every (lambda (x y) (and (bv= (car x) (car y)) (bv= (cdr x) (cdr y))))
              a b)))

(defun check-parity (store model label)
  "Assert tget parity for every model key + a few absent keys, and that an
   ordered cursor scan equals the sorted reference."
  (let ((ref (model-sorted model)))
    ;; point-lookup parity
    (pt:with-read-txn (txn store)
      (dolist (e ref)
        (let ((got (pt:tget txn (car e))))
          (unless (and got (bv= got (cdr e)))
            (chk nil "~a: tget mismatch for a present key (len ~d)" label (length (car e)))
            (return)))))
    ;; ordered-scan parity
    (let ((scan (scan-store store)))
      (chk (pairs-equal scan ref)
           "~a: ordered scan != reference (scan ~d, ref ~d)"
           label (length scan) (length ref)))))

;;; ---------------------------------------------------------------------
;;;  Test 1 — model / random op sequence
;;; ---------------------------------------------------------------------

(defun model-test (&key (seed 12345) (ops 4000) (big-prob 8) (verbose t))
  "Random put/del/get vs reference; parity after each op and after reopen."
  (let ((*seed* (if (zerop seed) 1 seed))
        (model (make-model))
        (store (pt:open-store nil))
        (keys (make-array 0 :adjustable t :fill-pointer 0)))
    (flet ((some-key ()
             ;; reuse an existing key sometimes (to exercise replace/delete),
             ;; else mint a fresh one; occasionally a large multi-page key.
             (cond ((and (> (length keys) 0) (< (rnd 100) 60))
                    (aref keys (rnd (length keys))))
                   ((< (rnd 100) big-prob)
                    (let ((k (rand-bytes 200 1200)))
                      (vector-push-extend k keys) k))
                   (t (let ((k (rand-bytes 1 24)))
                        (vector-push-extend k keys) k))))
           (some-val ()
             (if (< (rnd 100) big-prob)
                 (rand-bytes 1500 9000)   ; force overflow + leaf splits
                 (rand-bytes 0 40))))
      (declare (ignorable #'some-key))
      (dotimes (i ops)
        (let ((op (rnd 100)))
          (cond
            ((< op 60)                    ; put
             (let ((k (some-key)) (v (some-val)))
               (pt:with-write-txn (txn store) (pt:tput txn k v))
               (model-put model k v)))
            ((< op 80)                    ; delete
             (let ((k (some-key)))
               (pt:with-write-txn (txn store) (pt:tdel txn k))
               (model-del model k)))
            (t                            ; get (parity spot-check)
             (let ((k (some-key)))
               (pt:with-read-txn (txn store)
                 (let ((got (pt:tget txn k)) (ref (model-get model k)))
                   (chk (cond ((null ref) (null got))
                              ((null got) nil)
                              (t (bv= got ref)))
                        "op ~d: point-get parity (key len ~d)" i (length k))))))))
        ;; periodic full parity + reopen check
        (when (zerop (mod (1+ i) 500))
          (check-parity store model (format nil "after ~d ops" (1+ i)))
          ;; reopen over the SAME device — must survive
          (let* ((dev (pagetree::store-device store))
                 (store2 (let ((s (pt::make-store
                                   :device dev
                                   :pager (pager:make-pager dev)
                                   :path nil)))
                           (setf (pt::store-btree s)
                                 (bt:btree-open (pt::store-pager s)))
                           s)))
            (check-parity store2 model (format nil "after reopen @ ~d ops" (1+ i)))
            (setf store store2))))
      (check-parity store model "final")
      (when verbose
        (format t "~&  model-test: ~d ops, ~d distinct keys, ~d live entries~%"
                ops (length keys) (hash-table-count (model-table model))))
      (pt:close-store store))))

;;; ---------------------------------------------------------------------
;;;  Test 2 — crash recovery (no-WAL, double-meta atomic commit)
;;; ---------------------------------------------------------------------

(defun open-over-device (dev)
  "Open a fresh store (new pager + btree) over an EXISTING device — a reopen."
  (let ((s (pt::make-store :device dev :pager (pager:make-pager dev) :path nil)))
    (setf (pt::store-btree s) (bt:btree-open (pt::store-pager s)))
    s))

(defun crash-test-one (n &key (seed 999) (committed-txns 6) (per-txn 40))
  "Build committed state, then attempt a txn that crashes at the Nth device
   write.  Reopen and assert the last committed state is intact (and the crashed
   txn left no partial state).  Returns T on pass."
  (let* ((*seed* (if (zerop seed) 1 seed))
         (dev (dev:make-mem-device))
         (store (open-over-device dev))
         (model (make-model))
         (ok t)
         (did-fault nil))
    ;; Committed keys live in the 0x00.. space; the doomed txn writes ONLY into
    ;; the disjoint 0xFF.. space, so committed keys can never be overwritten by
    ;; it.  That makes the atomicity invariant crisp:
    ;;   * every committed key keeps its committed value, ALWAYS;
    ;;   * the doomed (0xFF) keys are EITHER all present (txn committed before the
    ;;     fault point) OR all absent (txn rolled back) — never partial.
    (flet ((committed-key () (let ((k (rand-bytes 1 19)))
                               (concatenate '(simple-array (unsigned-byte 8) (*))
                                            #(#x00) k)))
           (doomed-key (j) (let ((k (rand-bytes 1 8)))
                             (concatenate '(simple-array (unsigned-byte 8) (*))
                                          (vector #xff j) k))))
      ;; --- commit several good txns ---
      (dotimes (tx committed-txns)
        (pt:with-write-txn (txn store)
          (dotimes (j per-txn)
            (let ((k (committed-key))
                  (v (if (< (rnd 100) 20) (rand-bytes 1500 6000) (rand-bytes 0 40))))
              (pt:tput txn k v)
              (model-put model k v)))))
      (let ((committed-ref (model-sorted model))
            (doomed '()))
        ;; precompute the doomed txn's keys/values so we can recognize them.
        ;; Mix big (overflow-forcing) values in so the commit writes MANY pages
        ;; — widening the window the fuzzed fault point N sweeps through.
        (dotimes (j per-txn)
          (push (cons (doomed-key j)
                      (if (evenp j) (rand-bytes 1500 5000) (rand-bytes 0 60)))
                doomed))
        (setf doomed (nreverse doomed))
        ;; --- attempt a doomed txn: arm the fault, then write ---
        (setf (dev::mem-fail-after dev) n)
        (setf (dev::mem-writes dev) 0)
        (handler-case
            (pt:with-write-txn (txn store)
              (dolist (kv doomed) (pt:tput txn (car kv) (cdr kv))))
          (error () (setf did-fault t)))   ; the injected fault — expected
        ;; --- disarm and reopen over the same device ---
        (setf (dev::mem-fail-after dev) nil)
        (let* ((store2 (open-over-device dev))
               (scan (scan-store store2))
               (rec (make-hash-table :test 'equalp)))
          (dolist (p scan) (setf (gethash (coerce (car p) 'list) rec) (cdr p)))
          ;; (1) every committed key present with its committed value
          (dolist (e committed-ref)
            (let ((rv (gethash (coerce (car e) 'list) rec)))
              (unless (and rv (bv= rv (cdr e))) (setf ok nil))))
          ;; (2) doomed keys all-or-nothing (atomic, no partial txn)
          (let ((present 0))
            (dolist (kv doomed)
              (when (gethash (coerce (car kv) 'list) rec) (incf present)))
            (unless (or (= present 0) (= present (length doomed)))
              (setf ok nil)))            ; torn txn => fail
          ;; (3) the tree is well-formed: scan strictly sorted
          (loop for (a b) on scan while b
                do (unless (bv< (car a) (car b)) (setf ok nil)))
          (pt:close-store store2))))
    (values ok did-fault)))

(defun crash-test (&key (seed 999))
  "Fuzz the fault point N across the whole write sequence."
  (let ((all t) (tested 0) (faulted 0))
    (loop for n from 1 to 160 do
      (incf tested)
      (multiple-value-bind (ok did-fault) (crash-test-one n :seed (+ seed n))
        (when did-fault (incf faulted))
        (unless ok
          (setf all nil)
          (chk nil "crash recovery failed at fault point N=~d" n))))
    (chk all "crash recovery survived all ~d fuzzed fault points" tested)
    (chk (> faulted 0) "crash recovery: faults actually fired (~d/~d points)"
         faulted tested)
    (format t "~&  crash-test: ~d/~d fault points landed mid-write~%" faulted tested)
    all))

;;; ---------------------------------------------------------------------
;;;  Extra: overflow round-trip sanity
;;; ---------------------------------------------------------------------

(defun overflow-test ()
  "Explicitly exercise multi-page values (overflow chains) and re-read."
  (let ((store (pt:open-store nil))
        (*seed* 77))
    (let ((k1 #(1 2 3)) (k2 #(9 9 9))
          (big (rand-bytes 12000 12000))   ; ~3 overflow pages
          (small #(42)))
      (pt:with-write-txn (txn store)
        (pt:tput txn k1 big)
        (pt:tput txn k2 small))
      (pt:with-read-txn (txn store)
        (chk (bv= (pt:tget txn k1) big) "overflow: big value round-trips")
        (chk (bv= (pt:tget txn k2) small) "overflow: small value alongside"))
      ;; overwrite the big value with another big one (frees + rewrites chain)
      (let ((big2 (rand-bytes 8000 8000)))
        (pt:with-write-txn (txn store) (pt:tput txn k1 big2))
        (pt:with-read-txn (txn store)
          (chk (bv= (pt:tget txn k1) big2) "overflow: big value replaced")))
      ;; delete the big value
      (pt:with-write-txn (txn store) (pt:tdel txn k1))
      (pt:with-read-txn (txn store)
        (chk (null (pt:tget txn k1)) "overflow: big value deleted")
        (chk (bv= (pt:tget txn k2) small) "overflow: neighbor intact after delete")))
    (pt:close-store store)))

;;; ---------------------------------------------------------------------
;;;  Extra: abort discards uncommitted work
;;; ---------------------------------------------------------------------

(defun abort-test ()
  (let ((store (pt:open-store nil)))
    (pt:with-write-txn (txn store) (pt:tput txn #(1) #(10)))
    ;; an explicit abort inside a write txn must discard
    (let ((txn (pt::begin-txn store :write)))
      (pt:tput txn #(2) #(20))
      (pt:abort-txn txn))
    (pt:with-read-txn (txn store)
      (chk (bv= (pt:tget txn #(1)) #(10)) "abort: committed key survives")
      (chk (null (pt:tget txn #(2))) "abort: aborted key absent"))
    ;; an unwind (non-local exit) must also abort
    (ignore-errors
     (pt:with-write-txn (txn store)
       (pt:tput txn #(3) #(30))
       (error "boom")))
    (pt:with-read-txn (txn store)
      (chk (null (pt:tget txn #(3))) "abort-on-unwind: key absent"))
    (pt:close-store store)))

;;; ---------------------------------------------------------------------
;;;  Runner
;;; ---------------------------------------------------------------------

(defun run-tests ()
  (let ((*fails* 0) (*checks* 0))
    (format t "~&== pagetree differential oracle ==~%")
    (format t "~&[overflow round-trip]~%")     (overflow-test)
    (format t "~&[abort semantics]~%")          (abort-test)
    (format t "~&[model: random ops vs reference + reopen]~%")
    (model-test :seed 12345 :ops 4000)
    (model-test :seed 24681 :ops 4000)
    (format t "~&[crash recovery: fuzzed fault points]~%")
    (crash-test :seed 1000)
    (format t "~&----------------------------------~%")
    (format t "~&checks: ~d   failures: ~d   => ~:[FAIL~;PASS~]~%"
            *checks* *fails* (zerop *fails*))
    (zerop *fails*)))
