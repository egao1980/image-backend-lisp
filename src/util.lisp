(in-package #:image-backend-lisp)

;;; Shared helpers: byte readers, error translation, in-memory streams.

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(defclass lisp-image-backend (img:image-backend) ()
  (:documentation "Pure Common Lisp image-protocol backend: own PNG/APNG and
BMP codecs, cl-jpeg (JPEG), skippy (GIF decode), zpng (PNG encode)."))

(defun %corrupt (backend format fmt &rest args)
  (error 'img:image-corrupt :format format :backend backend
                            :cause (apply #'format nil fmt args)))

(defun %truncated (backend format &optional (cause "unexpected end of data"))
  (error 'img:image-truncated :format format :backend backend :cause cause))

(defmacro with-decode-errors ((backend format) &body body)
  "Run BODY; any non-IMAGE-ERROR error becomes IMAGE-TRUNCATED (end of file)
or IMAGE-CORRUPT, with the original condition as its cause."
  (let ((b (gensym "B")) (f (gensym "F")))
    `(let ((,b ,backend) (,f ,format))
       (handler-bind ((error (lambda (e)
                               (typecase e
                                 (img:image-error nil)
                                 (end-of-file
                                  (error 'img:image-truncated :format ,f :backend ,b :cause e))
                                 (t (error 'img:image-corrupt :format ,f :backend ,b :cause e))))))
         ,@body))))

(defmacro with-encode-errors ((backend format) &body body)
  (let ((b (gensym "B")) (f (gensym "F")))
    `(let ((,b ,backend) (,f ,format))
       (handler-bind ((error (lambda (e)
                               (unless (typep e 'img:image-error)
                                 (error 'img:image-encode-error :format ,f :backend ,b :cause e)))))
         ,@body))))

(declaim (inline %u8 %be16 %be32 %le16 %le32 %le32s))
(defun %u8 (v i) (aref v i))
(defun %be16 (v i) (logior (ash (aref v i) 8) (aref v (1+ i))))
(defun %be32 (v i) (logior (ash (%be16 v i) 16) (%be16 v (+ i 2))))
(defun %le16 (v i) (logior (aref v i) (ash (aref v (1+ i)) 8)))
(defun %le32 (v i) (logior (%le16 v i) (ash (%le16 v (+ i 2)) 16)))
(defun %le32s (v i) (let ((u (%le32 v i))) (if (logbitp 31 u) (- u (expt 2 32)) u)))

(defun %octets (n) (make-array n :element-type '(unsigned-byte 8) :initial-element 0))

(defun %input-stream (octets)
  (flexi-streams:make-in-memory-input-stream octets))

(defmacro with-octet-output ((stream) &body body)
  "→ the octets BODY writes to STREAM."
  `(coerce (flexi-streams:with-output-to-sequence (,stream :element-type '(unsigned-byte 8))
             ,@body)
           'octets))

(defun %8-bit-image (image backend format)
  (unless (eql (img:image-depth image) 8)
    (error 'img:image-unsupported-feature :format format :backend backend
                                          :feature (format nil "depth ~A" (img:image-depth image))))
  image)

(defun %as-frame (image &optional (delay 0))
  "IMAGE → an IMAGE-FRAME with the same slots."
  (img:make-image-frame :width (img:image-width image) :height (img:image-height image)
                        :format (img:image-format image) :depth (img:image-depth image)
                        :pixels (img:image-pixels image)
                        :orientation (img:image-orientation image)
                        :icc-profile (img:image-icc-profile image)
                        :gamma (img:image-gamma image)
                        :color-space (img:image-color-space image)
                        :delay-ms delay))

;;; Straight-alpha Porter-Duff "over" (APNG blend_op OVER, GIF frames).
(declaim (inline %over-pixel))
(defun %over-pixel (dst d src s)
  "Blend RGBA pixel SRC[s] over DST[d] in place, straight alpha, rounded."
  (declare (type octets dst src) (type fixnum d s))
  (let ((sa (aref src (+ s 3))))
    (cond ((= sa 255) (replace dst src :start1 d :end1 (+ d 4) :start2 s))
          ((= sa 0))
          (t (let* ((da (aref dst (+ d 3)))
                    (dw (* da (- 255 sa)))     ; dst weight × 255
                    (sw (* sa 255))            ; src weight × 255
                    (total (+ sw dw)))
               (dotimes (c 3)
                 (setf (aref dst (+ d c))
                       (round (+ (* sw (aref src (+ s c))) (* dw (aref dst (+ d c)))) total)))
               (setf (aref dst (+ d 3)) (round total 255)))))))
