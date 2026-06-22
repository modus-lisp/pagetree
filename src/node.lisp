;;;; src/node.lisp — Layer 2: page codec (meta / interior / leaf / overflow).
;;;;
;;;; On-page byte layouts and (de)serialization to/from a (page-size) buffer.
;;;; Pure ANSI CL.  All multi-byte integers are little-endian.
;;;;
;;;; Page kinds (byte 0 = type tag):
;;;;   +pt-meta+      double-buffered, checksummed superblock (pages 0 & 1)
;;;;   +pt-interior+  sorted separator keys + child page indices
;;;;   +pt-leaf+      sorted key/value entries (values inline or via overflow)
;;;;   +pt-overflow+  a chunk of a value too large to fit inline in a leaf
;;;;
;;;; A "node" in memory is a plain struct decoded from a page; encoding writes it
;;;; back into a fresh page buffer.  The btree owns page allocation; this file is
;;;; only the codec + a couple of size estimators used by the split logic.

(in-package #:pagetree.btree)

(defconstant +page-size+ pagetree.device:+default-page-size+)

;;; ---- little-endian integer accessors -----------------------------------

(declaim (inline u8ref (setf u8ref)))
(defun u8ref (buf i) (aref buf i))
(defun (setf u8ref) (v buf i) (setf (aref buf i) v))

(defun rd-uint (buf off n)
  "Read an N-byte little-endian unsigned integer from BUF at OFF."
  (let ((v 0))
    (dotimes (i n v)
      (setf v (logior v (ash (aref buf (+ off i)) (* 8 i)))))))

(defun wr-uint (buf off n v)
  "Write V as an N-byte little-endian unsigned integer into BUF at OFF."
  (dotimes (i n)
    (setf (aref buf (+ off i)) (logand (ash v (* -8 i)) #xff)))
  (+ off n))

(declaim (inline rd-u16 wr-u16 rd-u32 wr-u32 rd-u64 wr-u64))
(defun rd-u16 (buf off) (rd-uint buf off 2))
(defun wr-u16 (buf off v) (wr-uint buf off 2 v))
(defun rd-u32 (buf off) (rd-uint buf off 4))
(defun wr-u32 (buf off v) (wr-uint buf off 4 v))
(defun rd-u64 (buf off) (rd-uint buf off 8))
(defun wr-u64 (buf off v) (wr-uint buf off 8 v))

;;; ---- page type tags ----------------------------------------------------

(defconstant +pt-meta+     1)
(defconstant +pt-interior+ 2)
(defconstant +pt-leaf+     3)
(defconstant +pt-overflow+ 4)
(defconstant +pt-freelist+ 5)

(declaim (inline page-type))
(defun page-type (buf) (aref buf 0))

;;; ---- META page ---------------------------------------------------------
;;;
;;;   off 0   u8   type   (+pt-meta+)
;;;       1   u8[8] magic
;;;       9   u32  format-version
;;;      13   u32  page-size
;;;      17   u64  txn-id              (monotonic)
;;;      25   u64  root-page           (index of tree root; 0 = no root yet)
;;;      33   u64  freelist-head       (reserved; 0)
;;;      41   u64  free-count          (reserved; 0)
;;;      49   u64  entry-count
;;;      57   u64  page-high-water     (next page index device should hold)
;;;     ...   zero ...
;;;   last 4  u32  checksum over bytes [0 .. page-size-5]

;; A constant byte vector: guard against DEFCONSTANT-UNEQL on reload (vectors
;; aren't EQL across re-evaluation).
(defmacro define-byte-constant (name bytes)
  `(defparameter ,name
     (load-time-value
      (coerce ',bytes '(simple-array (unsigned-byte 8) (*))))))

(define-byte-constant +meta-magic+
    (#x70 #x67 #x74 #x72 #x65 #x65 #x00 #x01)) ; "pgtree\0\1"
(defconstant +format-version+ 1)

(defstruct meta
  (magic-ok t)
  (format-version +format-version+)
  (page-size +page-size+)
  (txn-id 0)
  (root 0)
  (freelist-head 0)
  (free-count 0)
  (entry-count 0)
  (high-water 0))

(defun fnv1a-32 (buf end)
  "FNV-1a 32-bit hash over BUF[0..end) — a cheap torn-write detector."
  (let ((h #x811c9dc5))
    (dotimes (i end h)
      (setf h (logand (* (logxor h (aref buf i)) #x01000193) #xffffffff)))))

(defun meta-checksum (buf)
  "Checksum over all bytes except the trailing 4-byte checksum field."
  (fnv1a-32 buf (- (length buf) 4)))

(defun encode-meta (m buf)
  "Serialize META M into page buffer BUF (already zeroed)."
  (fill buf 0)
  (setf (aref buf 0) +pt-meta+)
  (replace buf +meta-magic+ :start1 1)
  (wr-u32 buf 9  (meta-format-version m))
  (wr-u32 buf 13 (meta-page-size m))
  (wr-u64 buf 17 (meta-txn-id m))
  (wr-u64 buf 25 (meta-root m))
  (wr-u64 buf 33 (meta-freelist-head m))
  (wr-u64 buf 41 (meta-free-count m))
  (wr-u64 buf 49 (meta-entry-count m))
  (wr-u64 buf 57 (meta-high-water m))
  (wr-u32 buf (- (length buf) 4) (meta-checksum buf))
  buf)

(defun valid-meta-p (buf)
  "T iff BUF is a meta page with correct magic and checksum."
  (and (= (aref buf 0) +pt-meta+)
       (loop for i below 8 always (= (aref buf (+ 1 i)) (aref +meta-magic+ i)))
       (= (rd-u32 buf (- (length buf) 4)) (meta-checksum buf))))

(defun decode-meta (buf)
  "Decode a meta page; NIL if magic/checksum bad (torn or absent)."
  (when (valid-meta-p buf)
    (make-meta :magic-ok t
               :format-version (rd-u32 buf 9)
               :page-size (rd-u32 buf 13)
               :txn-id (rd-u64 buf 17)
               :root (rd-u64 buf 25)
               :freelist-head (rd-u64 buf 33)
               :free-count (rd-u64 buf 41)
               :entry-count (rd-u64 buf 49)
               :high-water (rd-u64 buf 57))))

;;; ---- LEAF page ---------------------------------------------------------
;;;
;;; Slotted layout, entries stored contiguously and in sorted key order.
;;;   off 0  u8   type (+pt-leaf+)
;;;       1  u16  count
;;;       3  ...  entries
;;; each entry:
;;;   u16  klen
;;;   u8   flags   (bit0 = value-is-overflow)
;;;   u32  vlen    (logical value length, even when overflowed)
;;;   u64  ovpage  (first overflow page, 0 if inline)
;;;   key bytes  (klen)
;;;   val bytes  (vlen)            -- only when NOT overflow
;;;
;;; An in-memory leaf is a struct holding parallel vectors of keys/values and a
;;; vector of overflow-first-page indices (0 = inline).  The btree works on the
;;; decoded form, then re-encodes to a fresh page.

(defconstant +leaf-hdr+ 3)
(defconstant +leaf-ent-hdr+ (+ 2 1 4 8)) ; klen,flags,vlen,ovpage = 15
(defconstant +ov-flag+ 1)

(defstruct leaf
  (keys   (make-array 0 :adjustable t :fill-pointer 0)) ; vector of byte-vectors
  (vals   (make-array 0 :adjustable t :fill-pointer 0)) ; vector of byte-vectors (logical value)
  (ovpgs  (make-array 0 :adjustable t :fill-pointer 0))); vector of fixnums (0=inline)

(defun decode-leaf (buf)
  "Decode a leaf page into a LEAF struct.  Inline values are copied out; for
   overflow entries VAL holds NIL (length is recoverable from VLEN if needed —
   but we record the overflow page and re-read on demand) and OVPG is set."
  (let* ((count (rd-u16 buf 1))
         (lf (make-leaf))
         (off +leaf-hdr+))
    (dotimes (i count lf)
      (let* ((klen (rd-u16 buf off))
             (flags (aref buf (+ off 2)))
             (vlen (rd-u32 buf (+ off 3)))
             (ovpage (rd-u64 buf (+ off 7)))
             (kstart (+ off +leaf-ent-hdr+))
             (key (subseq buf kstart (+ kstart klen)))
             (overflowp (logtest flags +ov-flag+)))
        (vector-push-extend key (leaf-keys lf))
        (cond (overflowp
               (vector-push-extend (cons :overflow vlen) (leaf-vals lf))
               (vector-push-extend ovpage (leaf-ovpgs lf))
               (setf off (+ kstart klen)))
              (t
               (let ((vstart (+ kstart klen)))
                 (vector-push-extend (subseq buf vstart (+ vstart vlen))
                                     (leaf-vals lf))
                 (vector-push-extend 0 (leaf-ovpgs lf))
                 (setf off (+ vstart vlen)))))))))

(defun leaf-entry-bytes (klen vlen overflowp)
  "On-page byte cost of a leaf entry."
  (+ +leaf-ent-hdr+ klen (if overflowp 0 vlen)))

(defun encode-leaf (lf buf)
  "Serialize LEAF LF into a zeroed page buffer BUF.  VALS entries that are a
   (:overflow . vlen) cons are written as overflow (with the OVPG); byte-vector
   vals are written inline.  Returns BUF."
  (fill buf 0)
  (setf (aref buf 0) +pt-leaf+)
  (let ((count (length (leaf-keys lf)))
        (off +leaf-hdr+))
    (wr-u16 buf 1 count)
    (dotimes (i count buf)
      (let* ((key (aref (leaf-keys lf) i))
             (val (aref (leaf-vals lf) i))
             (ovpage (aref (leaf-ovpgs lf) i))
             (overflowp (and (consp val) (eq (car val) :overflow)))
             (klen (length key))
             (vlen (if overflowp (cdr val) (length val))))
        (wr-u16 buf off klen)
        (setf (aref buf (+ off 2)) (if overflowp +ov-flag+ 0))
        (wr-u32 buf (+ off 3) vlen)
        (wr-u64 buf (+ off 7) (if overflowp ovpage 0))
        (let ((kstart (+ off +leaf-ent-hdr+)))
          (replace buf key :start1 kstart)
          (cond (overflowp (setf off (+ kstart klen)))
                (t (replace buf val :start1 (+ kstart klen))
                   (setf off (+ kstart klen vlen)))))))))

;;; ---- INTERIOR page -----------------------------------------------------
;;;
;;;   off 0  u8   type (+pt-interior+)
;;;       1  u16  nkeys                (children = nkeys+1)
;;;       3  u64  child[0]
;;;       3+8*(nkeys+1) ...  keys
;;; each key (separator): u16 klen, key bytes.
;;; Routing: child[i] holds keys < keys[i]; child[nkeys] holds keys >= keys[nkeys-1].

(defconstant +int-hdr+ 3)

(defstruct interior
  (keys     (make-array 0 :adjustable t :fill-pointer 0))  ; nkeys byte-vectors
  (children (make-array 0 :adjustable t :fill-pointer 0))) ; nkeys+1 fixnums

(defun decode-interior (buf)
  (let* ((nkeys (rd-u16 buf 1))
         (nch (1+ nkeys))
         (it (make-interior))
         (off +int-hdr+))
    (dotimes (i nch)
      (vector-push-extend (rd-u64 buf off) (interior-children it))
      (incf off 8))
    (dotimes (i nkeys it)
      (let* ((klen (rd-u16 buf off))
             (kstart (+ off 2))
             (key (subseq buf kstart (+ kstart klen))))
        (vector-push-extend key (interior-keys it))
        (setf off (+ kstart klen))))))

(defun interior-key-bytes (klen) (+ 2 klen))

(defun encode-interior (it buf)
  (fill buf 0)
  (setf (aref buf 0) +pt-interior+)
  (let* ((nkeys (length (interior-keys it)))
         (nch (length (interior-children it)))
         (off +int-hdr+))
    (assert (= nch (1+ nkeys)))
    (wr-u16 buf 1 nkeys)
    (dotimes (i nch)
      (wr-u64 buf off (aref (interior-children it) i))
      (incf off 8))
    (dotimes (i nkeys buf)
      (let* ((key (aref (interior-keys it) i))
             (klen (length key)))
        (wr-u16 buf off klen)
        (replace buf key :start1 (+ off 2))
        (setf off (+ off 2 klen))))))

;;; ---- OVERFLOW page -----------------------------------------------------
;;;
;;;   off 0  u8   type (+pt-overflow+)
;;;       1  u64  next-page  (0 = last chunk)
;;;       9  u32  chunk-len
;;;      13  ...  data

(defconstant +ov-hdr+ 13)
(defun overflow-capacity () (- +page-size+ +ov-hdr+))

(defun encode-overflow (buf next chunk start len)
  "Write one overflow chunk: NEXT page, LEN bytes of CHUNK starting at START."
  (fill buf 0)
  (setf (aref buf 0) +pt-overflow+)
  (wr-u64 buf 1 next)
  (wr-u32 buf 9 len)
  (replace buf chunk :start1 +ov-hdr+ :start2 start :end2 (+ start len))
  buf)

(defun decode-overflow-chunk (buf)
  "Return (values next-page chunk-bytes)."
  (let ((next (rd-u64 buf 1))
        (len (rd-u32 buf 9)))
    (values next (subseq buf +ov-hdr+ (+ +ov-hdr+ len)))))

;;; ---- FREELIST page -----------------------------------------------------
;;;
;;; A persisted chunk of the free-page set, chained when it exceeds one page.
;;; The META's FREELIST-HEAD points at the first page; FREE-COUNT is the total
;;; number of free indices across the whole chain (a redundancy check).
;;;
;;;   off 0  u8   type (+pt-freelist+)
;;;       1  u64  next-page   (0 = last chunk in the chain)
;;;       9  u32  count       (number of u64 entries ON THIS page)
;;;      13  ...  count * u64 free page indices (little-endian)
;;;
;;; Freelist pages are NOT checksummed individually: they are made durable in the
;;; same pager-sync as the tree data (BEFORE the meta), and only become live when
;;; the meta that references them becomes live (the atomic commit point).  A crash
;;; before the meta swap leaves the old meta + its old freelist chain live and
;;; intact; the newly written freelist pages are simply unreferenced free space.

(defconstant +fl-hdr+ 13)
(defun freelist-capacity ()
  "Number of u64 page-index entries one freelist page can hold."
  (floor (- +page-size+ +fl-hdr+) 8))

(defun encode-freelist (buf next indices start count)
  "Write one freelist chunk into zeroed BUF: NEXT chain pointer, then COUNT
   entries taken from sequence INDICES beginning at START.  Returns BUF."
  (fill buf 0)
  (setf (aref buf 0) +pt-freelist+)
  (wr-u64 buf 1 next)
  (wr-u32 buf 9 count)
  (let ((off +fl-hdr+))
    (dotimes (i count buf)
      (wr-u64 buf off (aref indices (+ start i)))
      (incf off 8))))

(defun decode-freelist-chunk (buf)
  "Return (values next-page list-of-indices) for one freelist chunk."
  (let ((next (rd-u64 buf 1))
        (count (rd-u32 buf 9))
        (out '())
        (off +fl-hdr+))
    (dotimes (i count)
      (push (rd-u64 buf off) out)
      (incf off 8))
    (values next (nreverse out))))

;;; ---- key comparison ----------------------------------------------------

(defun key< (a b)
  "Lexicographic compare of two (unsigned-byte 8) vectors: T iff A < B."
  (let ((la (length a)) (lb (length b)))
    (dotimes (i (min la lb))
      (let ((x (aref a i)) (y (aref b i)))
        (cond ((< x y) (return-from key< t))
              ((> x y) (return-from key< nil)))))
    (< la lb)))

(defun key= (a b)
  (and (= (length a) (length b))
       (dotimes (i (length a) t)
         (unless (= (aref a i) (aref b i)) (return nil)))))
