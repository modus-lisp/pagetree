;;;; src/device-sector.lisp — Layer 0: a device over a run of fixed-size SECTORS.
;;;;
;;;; A disk partition, an SD card, a RAM disk: storage that is addressed in
;;;; sectors (512 bytes, usually) and has a FIXED capacity.  The backend is two
;;;; functions the platform supplies, so this file stays pure ANSI CL:
;;;;
;;;;   (funcall read-sectors  lba count buf start)  fill BUF[start, start+count*ss)
;;;;   (funcall write-sectors lba count buf start)  persist the same range
;;;;
;;;; LBA is relative to the device (BASE is added here), so one function serves
;;;; every partition of a disk.  WRITE-SECTORS NIL makes a read-only device.
;;;;
;;;; A fixed capacity breaks one assumption the file backend gets for free: a
;;;; file's LENGTH says how many pages the store owns, and DEV-GROW appends at
;;;; that length.  A partition is always full-length, so the device starts out
;;;; reporting its whole capacity (so the btree reads the meta slots rather
;;;; than bootstrapping over them) and is told the store's real high-water mark
;;;; by DEV-NOTE-HIGH-WATER once the meta is read; growth then starts there.

(in-package #:pagetree.device)

(defclass sector-device ()
  ((read-fn    :initarg :read-fn    :reader sd-read-fn)
   (write-fn   :initarg :write-fn   :reader sd-write-fn)
   (sync-fn    :initarg :sync-fn    :reader sd-sync-fn)
   (base       :initarg :base       :reader sd-base)
   (per-page   :initarg :per-page   :reader sd-per-page)   ; sectors per page
   (capacity   :initarg :capacity   :reader sd-capacity)   ; in pages
   (page-size  :initarg :page-size  :reader sd-page-size)
   (page-count :initarg :page-count :accessor sd-page-count)))

(defun make-sector-device (&key read-sectors write-sectors sync (base 0) sectors
                                (sector-size 512) (page-size +default-page-size+))
  "A device over SECTORS sectors of SECTOR-SIZE bytes starting at sector BASE,
   read and written through READ-SECTORS / WRITE-SECTORS (NIL = read-only)."
  (check-type read-sectors function)
  (check-type sectors (integer 0))
  (unless (zerop (mod page-size sector-size))
    (error "sector-device: page-size ~d is not a multiple of sector-size ~d"
           page-size sector-size))
  (let* ((per (floor page-size sector-size))
         (cap (floor sectors per)))
    (make-instance 'sector-device
                   :read-fn read-sectors :write-fn write-sectors :sync-fn sync
                   :base base :per-page per :capacity cap
                   :page-size page-size :page-count cap)))

(defun sector-device-read-only-p (d) (null (sd-write-fn d)))

(defmethod dev-page-size ((d sector-device)) (sd-page-size d))
(defmethod dev-page-count ((d sector-device)) (sd-page-count d))

(defun %sd-check (d n)
  (unless (< -1 n (sd-capacity d))
    (error "sector-device: page ~d is outside the device (~d pages)" n (sd-capacity d))))

(defmethod dev-read-page ((d sector-device) n buf)
  (%sd-check d n)
  (funcall (sd-read-fn d) (+ (sd-base d) (* n (sd-per-page d))) (sd-per-page d) buf 0)
  buf)

(defmethod dev-write-page ((d sector-device) n buf)
  (%sd-check d n)
  (unless (sd-write-fn d)
    (error "sector-device: write of page ~d to a read-only device" n))
  (funcall (sd-write-fn d) (+ (sd-base d) (* n (sd-per-page d))) (sd-per-page d) buf 0)
  (values))

(defmethod dev-grow ((d sector-device) k)
  "Claim K pages past the high-water mark.  Zeroed, as the protocol promises:
   the pager reads a grown page only after writing it, but a reader opening the
   device later must not find a previous tenant's bytes looking like a page."
  (let ((start (sd-page-count d)))
    (when (> (+ start k) (sd-capacity d))
      (error "sector-device: full (~d of ~d pages in use, ~d more wanted)"
             start (sd-capacity d) k))
    (when (and (plusp k) (sd-write-fn d))
      (let ((zeros (make-array (sd-page-size d) :element-type '(unsigned-byte 8)
                                                :initial-element 0)))
        (dotimes (i k) (dev-write-page d (+ start i) zeros))))
    (setf (sd-page-count d) (+ start k))
    start))

(defmethod dev-sync ((d sector-device))
  (when (sd-sync-fn d) (funcall (sd-sync-fn d)))
  (values))

(defmethod dev-note-high-water ((d sector-device) hw)
  (setf (sd-page-count d) (min hw (sd-capacity d))))

;;; A RAM disk with the sector interface — the same code path as a real disk,
;;; minus the driver.  Tests use it; so does a board with no disk yet.

(defun make-ram-sectors (sectors &key (sector-size 512))
  "Return (values read-fn write-fn bytes) over a zeroed SECTORS-sector buffer."
  (let ((bytes (make-array (* sectors sector-size) :element-type '(unsigned-byte 8)
                                                   :initial-element 0)))
    (values (lambda (lba count buf start)
              (replace buf bytes :start1 start
                                 :start2 (* lba sector-size)
                                 :end2 (* (+ lba count) sector-size)))
            (lambda (lba count buf start)
              (replace bytes buf :start1 (* lba sector-size)
                                 :start2 start
                                 :end2 (+ start (* count sector-size))))
            bytes)))
