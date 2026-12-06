(in-package #:image-backend-lisp)

;;; JPEG through cl-jpeg (baseline + progressive decode, baseline encode).
;;; cl-jpeg works in BGR. Quality maps to libjpeg's table scaling (Annex K
;;; tables, IJG formula), so :QUALITY means what it means for Pillow / stb.

(defun %jpeg-header (b octets)
  "→ height width ncomp."
  (multiple-value-bind (buffer h w ncomp)
      (with-decode-errors (b :jpeg) (jpeg:decode-stream (%input-stream octets) :decode-frame nil))
    (declare (ignore buffer))
    (unless (and (integerp h) (integerp w) (plusp h) (plusp w)) (%corrupt b :jpeg "no frame size"))
    (unless (member ncomp '(1 3))
      (error 'img:image-unsupported-feature :format :jpeg :backend b
                                            :feature (format nil "~D components" ncomp)))
    (values h w ncomp)))

(defun %jpeg-probe (b octets)
  (multiple-value-bind (h w ncomp) (%jpeg-header b octets)
    (img:make-image-info :format :jpeg :width w :height h
                         :pixel-format (if (= ncomp 1) :gray :rgb) :depth 8 :frame-count 1)))

(defun %jpeg-decode (b octets limits)
  (multiple-value-bind (h w ncomp) (%jpeg-header b octets)
    (img:check-dimensions w h ncomp :limits limits :format :jpeg)
    (multiple-value-bind (buffer dh dw dn)
        (with-decode-errors (b :jpeg) (jpeg:decode-stream (%input-stream octets)))
      (unless (and (eql dh h) (eql dw w) (eql dn ncomp) (= (length buffer) (* w h ncomp)))
        (%corrupt b :jpeg "frame changed while decoding"))
      (let ((pixels (coerce buffer 'octets)))
        (when (= ncomp 3)               ; BGR → RGB
          (loop for i from 0 below (length pixels) by 3
                do (rotatef (aref pixels i) (aref pixels (+ i 2)))))
        (img:make-image :width w :height h :format (if (= ncomp 1) :gray :rgb) :pixels pixels)))))

(defparameter +jpeg-luminance+
  #(16 11 10 16 24 40 51 61  12 12 14 19 26 58 60 55  14 13 16 24 40 57 69 56
    14 17 22 29 51 87 80 62  18 22 37 56 68 109 103 77  24 35 55 64 81 104 113 92
    49 64 78 87 103 121 120 101  72 92 95 98 112 100 103 99))

(defparameter +jpeg-chrominance+
  #(17 18 24 47 99 99 99 99  18 21 26 66 99 99 99 99  24 26 56 99 99 99 99 99
    47 66 99 99 99 99 99 99  99 99 99 99 99 99 99 99  99 99 99 99 99 99 99 99
    99 99 99 99 99 99 99 99  99 99 99 99 99 99 99 99))

(defun %q-table (base quality)
  "Annex K table BASE scaled for QUALITY 1–100 (libjpeg's jpeg_quality_scaling)
→ cl-jpeg's 8 rows of 8 octets."
  (let ((scale (if (< quality 50) (floor 5000 quality) (- 200 (* 2 quality)))))
    (let ((rows (make-array 8)))
      (dotimes (r 8 rows)
        (let ((row (make-array 8 :element-type '(unsigned-byte 8))))
          (dotimes (c 8)
            (setf (aref row c) (max 1 (min 255 (floor (+ (* (aref base (+ (* r 8) c)) scale) 50) 100)))))
          (setf (aref rows r) row))))))

(defun %jpeg-encode (b image quality subsampling progressive)
  (let* ((image (%8-bit-image image b :jpeg))
         (gray (member (img:image-format image) '(:gray :gray-alpha)))
         (src (img:image-pixels (img:convert-image image (if gray :gray :rgb))))
         (w (img:image-width image)) (h (img:image-height image))
         (quality (or quality 90)))
    (when progressive (img:ignore-option b :jpeg :progressive))
    (let ((buffer (if gray
                      (copy-seq src)
                      (let ((v (copy-seq src)))   ; RGB → BGR
                        (loop for i from 0 below (length v) by 3
                              do (rotatef (aref v i) (aref v (+ i 2))))
                        v))))
      (with-encode-errors (b :jpeg)
        (with-octet-output (s)
          (if gray
              (jpeg:encode-image-stream s buffer 1 h w
                                        :q-tabs (vector (%q-table +jpeg-luminance+ quality)))
              (jpeg:encode-image-stream s buffer 3 h w
                                        :q-tabs (vector (%q-table +jpeg-luminance+ quality)
                                                        (%q-table +jpeg-chrominance+ quality))
                                        :sampling (ecase (or subsampling :420)
                                                    (:444 '((1 1) (1 1) (1 1)))
                                                    (:422 '((2 1) (1 1) (1 1)))
                                                    (:420 '((2 2) (1 1) (1 1)))))))))))
