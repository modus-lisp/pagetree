;;;; test/test.lisp — differential oracle (owned by the "tree" agent).
;;;;
;;;; STUB.  Implement: (1) random op sequences (put/del/get/scan) vs an in-RAM
;;;; hash-table + sorted-list reference model, asserting identical results incl.
;;;; ordered scans; (2) fault-injection crash recovery — use
;;;; (pagetree.device:make-mem-device :fail-after N) to die mid-commit, reopen,
;;;; assert the last COMMITTED txn survives and no partial state is visible; fuzz
;;;; N; (3) a file-backend round-trip.  Expose (run-tests) returning T/NIL.

(defpackage #:pagetree/test
  (:use #:cl)
  (:local-nicknames (#:pt #:pagetree) (#:dev #:pagetree.device))
  (:export #:run-tests))

(in-package #:pagetree/test)

(defun run-tests () (format t "~&pagetree tests: stub~%") t)
