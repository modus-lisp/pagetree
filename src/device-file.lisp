;;;; src/device-file.lisp — Layer 0: file-backed block device (standard CL streams).
;;;;
;;;; STUB — owned by the "substrate" agent.  Implement file-device + its dev-*
;;;; methods using ONLY standard CL stream I/O (file-position, read-sequence,
;;;; write-sequence) — no sb-posix, no SAPs.  dev-sync = finish-output (+ an
;;;; optional fsync hook).  Keep make-file-device's signature.

(in-package #:pagetree.device)

(defun make-file-device (path &key (page-size +default-page-size+) create)
  (declare (ignore path page-size create))
  (error "file-device not yet implemented"))
