(in-package #:image-backend-lisp/tests)

;;; Only IMAGE-ERROR conditions may escape, and nothing may allocate past the
;;; limits — for bombs, truncation and random damage alike.

(deftest bombs
  (ok (signals (img:decode-image (fixture "bomb-header.png") :backend *backend*)
               'img:image-limit-exceeded))
  ;; 16×16 RGB needs 784 bytes after filtering; this IDAT inflates to 64 MiB.
  (ok (signals (img:decode-image (fixture "zlib-bomb.png") :backend *backend*) 'img:image-error)))

(deftest truncation
  (ok (signals (img:decode-image (fixture "truncated.png") :backend *backend*) 'img:image-decode-error)))

(defparameter *case-seconds* 5 "Time bound for one damaged input.")

(defun only-image-errors-p (octets format)
  "Decode OCTETS; T if it succeeded or failed with an IMAGE-ERROR within
*CASE-SECONDS*."
  (flet ((fail (why)
           (let ((path (merge-pathnames (format nil "image-backend-lisp-fuzz.~(~A~)" format)
                                        (uiop:temporary-directory))))
             (with-open-file (out path :direction :output :element-type '(unsigned-byte 8)
                                       :if-exists :supersede)
               (write-sequence octets out))
             (format *error-output* "~&~A on ~A (input saved to ~A)~%" why format path))
           nil))
    (handler-case (progn (#+sbcl sb-ext:with-timeout #+sbcl *case-seconds* #-sbcl progn
                          (handler-bind ((warning #'muffle-warning))
                            (img:decode-image octets :format format :backend *backend*
                                                     :formats '(:png :jpeg :gif :bmp))))
                         t)
      (img:image-error () t)
      #+sbcl (sb-ext:timeout () (fail "timeout"))
      (error (e) (fail (format nil "non-image error ~A" e))))))

(deftest mutational-fuzz
  ;; Deterministic byte flips / truncations over every fixture.
  (let ((seed 1980))
    (flet ((rnd (n)       ; portable, deterministic LCG
             (setf seed (mod (+ (* seed 1103515245) 12345) 2147483648))
             (mod (ash seed -8) n)))
    (dolist (name '("rgb.png" "filters.png" "adam7.png" "palette-trns.png" "anim.apng"
                    "anim.gif" "rgb24.bmp" "rgba32.bmp" "baseline.jpg" "progressive.jpg"))
      (let* ((good (read-octets name))
             (format (img:sniff-format good)))
        (ok (loop repeat 60
                  always (let ((bad (copy-seq good)))
                           (dotimes (k (1+ (rnd 4)))
                             (setf (aref bad (rnd (length bad))) (rnd 256)))
                           (only-image-errors-p (if (zerop (rnd 4))
                                                    (subseq bad 0 (rnd (length bad)))
                                                    bad)
                                                format)))
            name))))))

(deftest zlib-bomb-is-bounded
  ;; The IDAT inflates to 64 MiB; decoding stops at the 784 bytes the header
  ;; allows, so it conses and takes next to nothing.
  (let (#+sbcl (before (sb-ext:get-bytes-consed))
        (start (get-internal-real-time)))
    (ok (signals (img:decode-image (fixture "zlib-bomb.png") :backend *backend*) 'img:image-corrupt))
    #+sbcl (ok (< (- (sb-ext:get-bytes-consed) before) (* 8 1024 1024)) "conses under 8 MiB")
    (ok (< (- (get-internal-real-time) start) (* 2 internal-time-units-per-second)) "under 2 s")))

(deftest truncation-in-every-format
  (dolist (name '("rgb.png" "adam7.png" "anim.apng" "anim.gif" "rgb24.bmp" "rgba32.bmp"
                  "baseline.jpg" "progressive.jpg"))
    (let* ((good (read-octets name))
           (format (img:sniff-format good)))
      (ok (signals (img:decode-frames (subseq good 0 (floor (length good) 2))
                                      :format format :backend *backend*)
                   'img:image-decode-error)
          name))))

(deftest limits-before-pixels
  (let ((tiny (img:make-image-limits :max-pixels 8)))
    (dolist (name '("rgb.png" "anim.gif" "rgb24.bmp" "baseline.jpg"))
      (ok (signals (img:decode-image (fixture name) :backend *backend* :limits tiny)
                   'img:image-limit-exceeded)
          name))))

#+sbcl
(deftest cl-jpeg-runs-checked
  ;; cl-jpeg declares (safety 0); the .asd compiles it with a safety floor of
  ;; 1, so an out-of-range table index is an error, not a stray read.
  (ok (signals (funcall (find-symbol "CSIZE" "JPEG") 100000) 'error)))
