;;;; src/node.lisp — Layer 2: page codec (meta / interior / leaf / overflow).
;;;;
;;;; STUB — owned by the "tree" agent.  Define the on-page byte layouts and their
;;;; (de)serialization to/from a page buffer: double-buffered + checksummed META
;;;; pages, INTERIOR nodes (sorted keys + child page pointers), LEAF nodes
;;;; (sorted key/value entries), and OVERFLOW pages (values larger than a page).
;;;; Keep it pure ANSI CL.

(in-package #:pagetree.btree)

(defconstant +page-size+ pagetree.device:+default-page-size+)
