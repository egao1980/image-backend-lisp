(defpackage #:image-backend-lisp/tests
  (:use #:cl #:rove)
  (:local-nicknames (#:img #:image-protocol)))
(in-package #:image-backend-lisp/tests)

(defvar *backend* (make-instance (find-symbol "LISP-IMAGE-BACKEND" "IMAGE-BACKEND-LISP"))
  "The backend under test, used explicitly so other registered backends can't answer.")

(defun fixture (name)
  (asdf:system-relative-pathname "image-backend-lisp" (format nil "tests/fixtures/~A" name)))

(defun read-octets (name)
  (with-open-file (in (fixture name) :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length in) :element-type '(unsigned-byte 8)))) (read-sequence v in) v)))

(defun hex-octets (hex)
  (let ((out (make-array (/ (length hex) 2) :element-type '(unsigned-byte 8))))
    (dotimes (i (length out) out)
      (setf (aref out i) (parse-integer hex :start (* 2 i) :end (+ 2 (* 2 i)) :radix 16)))))

(defun expected ()
  (with-open-file (in (fixture "expected.sexp"))
    (with-standard-io-syntax
      (let ((*read-eval* nil)) (loop for form = (read in nil) while form collect form)))))

(defun psnr (a b)
  (let ((mse (/ (loop for x across a for y across b sum (expt (- x y) 2)) (max 1 (length a)))))
    (if (zerop mse) 99 (* 10 (log (/ (* 255 255) mse) 10)))))

(defun normalize-rgba (octets)
  "Fully transparent pixels compare equal whatever their RGB (undefined with
straight alpha)."
  (let ((out (copy-seq octets)))
    (loop for i from 0 below (length out) by 4
          when (zerop (aref out (+ i 3)))
            do (fill out 0 :start i :end (+ i 4)))
    out))

(defun rgba (image) (normalize-rgba (img:image-pixels (img:convert-image image :rgba))))

(defmacro with-formats ((&rest formats) &body body)
  `(let ((img:*enabled-formats* ',formats)) ,@body))

(defun probe (source)
  "PROBE-IMAGE has no :BACKEND; prefer the backend under test."
  (let ((img:*backend-preference* (list *backend*)))
    (img:probe-image source)))
