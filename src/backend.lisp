(in-package #:image-backend-lisp)

(defparameter +priority+ 40
  "Below image-backend-stb (50): with both loaded, the native one decodes.")

(defmethod img:backend-formats ((b lisp-image-backend))
  (append (loop for f in '(:png :jpeg :gif :bmp :ico :icns) collect (list f :decode +priority+))
          (loop for f in '(:png :jpeg :bmp :ico :icns) collect (list f :encode +priority+))))

(defmethod img:backend-probe ((b lisp-image-backend) format octets)
  (with-decode-errors (b format)
    (ecase format
      (:png (%png-probe b octets))
      (:jpeg (%jpeg-probe b octets))
      (:gif (%gif-probe b octets))
      (:bmp (%bmp-probe b octets))
      ((:ico :icns) (%icon-probe b format octets)))))

(defmethod img:backend-decode ((b lisp-image-backend) format octets &key limits frames)
  (let ((limits (or limits img:*image-limits*)))
    (with-decode-errors (b format)
      (case format
        (:png (%png-decode b octets limits frames))
        (:gif (%gif-decode b octets limits frames))
        ((:ico :icns) (%icon-decode b format octets limits frames))
        (t (let ((image (ecase format
                          (:jpeg (%jpeg-decode b octets limits))
                          (:bmp (%bmp-decode b octets limits)))))
             (if frames (img:make-image-sequence :frames (list (%as-frame image))) image)))))))

(defmethod img:backend-encode ((b lisp-image-backend) image format
                               &key quality compression-level subsampling progressive
                                 loop-count backend-options retina)
  ;; PNG: salza2 has one deflate level, so COMPRESSION-LEVEL only selects zlib.
  (declare (ignore compression-level loop-count backend-options))
  (case format
    (:png (with-encode-errors (b :png) (%png-encode b image)))
    (:bmp (with-encode-errors (b :bmp) (%bmp-encode b image)))
    (:jpeg (%jpeg-encode b image quality subsampling progressive))
    ;; the protocol passes an IMAGE-SEQUENCE for these two
    (:ico (with-encode-errors (b :ico) (%ico-encode b (img:image-sequence-frames image))))
    (:icns (with-encode-errors (b :icns) (%icns-encode b (img:image-sequence-frames image) retina)))
    (t (error 'img:image-unsupported-format :format format :operation :encode :backend b))))

(img:register-image-backend (make-instance 'lisp-image-backend))
