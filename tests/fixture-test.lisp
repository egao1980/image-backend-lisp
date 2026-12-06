(in-package #:image-backend-lisp/tests)

;;; Every fixture decodes to Pillow's pixels: exactly for lossless formats,
;;; within a PSNR for JPEG. Animated fixtures compare every composited frame.

(deftest backend-claims
  (let ((formats (img:backend-formats *backend*)))
    (dolist (f '(:png :jpeg :gif :bmp))
      (ok (find-if (lambda (e) (and (eq (first e) f) (eq (second e) :decode))) formats)
          (format nil "decodes ~A" f)))
    (dolist (f '(:png :jpeg :bmp))
      (ok (find-if (lambda (e) (and (eq (first e) f) (eq (second e) :encode))) formats)
          (format nil "encodes ~A" f)))))

(deftest-parametrize still-images
    ((name) :rows (loop for e in (expected)
                        when (= 1 (length (getf e :frames)))
                          collect (list (getf e :name))))
  (let* ((e (find name (expected) :key (lambda (x) (getf x :name)) :test #'string=))
         (want (first (getf e :frames)))
         (image (handler-bind ((img:image-crc-mismatch #'muffle-warning))
                  (img:decode-image (fixture name) :backend *backend*))))
    (ok (= (img:image-width image) (getf want :width)) name)
    (ok (= (img:image-height image) (getf want :height)) name)
    (if (eq (getf e :kind) :psnr)
        (ok (> (psnr (rgba image) (normalize-rgba (hex-octets (getf want :rgba)))) (getf e :psnr)) name)
        (ok (equalp (rgba image) (normalize-rgba (hex-octets (getf want :rgba)))) name))))

(deftest-parametrize animations
    ((name) :rows (loop for e in (expected)
                        when (> (length (getf e :frames)) 1) collect (list (getf e :name))))
  (let* ((e (find name (expected) :key (lambda (x) (getf x :name)) :test #'string=))
         (seq (img:decode-frames (fixture name) :backend *backend*))
         (frames (img:image-sequence-frames seq)))
    (ok (= (length frames) (length (getf e :frames))) name)
    (ok (eql (img:image-sequence-loop-count seq) (getf e :loop)) name)
    (loop for got in frames
          for want in (getf e :frames)
          for k from 0
          do (ok (equalp (rgba got) (normalize-rgba (hex-octets (getf want :rgba)))) (format nil "~A frame ~D" name k))
             (ok (= (img:image-frame-delay-ms got) (getf want :delay)) (format nil "~A delay ~D" name k)))
    ;; Without :frames, the first frame.
    (ok (equalp (rgba (img:decode-image (fixture name) :backend *backend*))
                (normalize-rgba (hex-octets (getf (first (getf e :frames)) :rgba))))
        name)))

(deftest bit-depths-reduce-in-the-protocol
  (ok (equalp (img:image-pixels (img:decode-image (fixture "rgb16.png") :backend *backend*))
              #(0 128 255 255 0 128)))
  (ok (= 16 (img:image-info-depth (probe (fixture "rgb16.png"))))))

(deftest probe-reads-headers-only
  (dolist (name '("rgb.png" "anim.gif" "rgb24.bmp" "baseline.jpg"))
    (let ((info (probe (fixture name))))
      (ok (and (img:image-info-p info) (plusp (img:image-info-width info))) name)))
  (ok (img:image-info-animated-p (probe (fixture "anim.apng")))))

(deftest crc-damage-warns-and-continues
  (ok (signals (img:decode-image (fixture "bad-crc.png") :backend *backend*) 'img:image-crc-mismatch))
  (ok (img:image-p (handler-bind ((img:image-crc-mismatch #'muffle-warning))
                     (img:decode-image (fixture "bad-crc.png") :backend *backend*)))))
