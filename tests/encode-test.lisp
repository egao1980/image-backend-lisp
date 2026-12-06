(in-package #:image-backend-lisp/tests)

(deftest lossless-round-trips
  (dolist (name '("rgb.png" "rgba.png" "gray.png" "gray-alpha.png"))
    (let ((image (img:decode-image (fixture name) :backend *backend*)))
      (dolist (format '(:png :bmp))
        (let ((back (img:decode-image (img:encode-image image format :backend *backend*)
                                      :backend *backend*)))
          (ok (equalp (rgba back) (rgba image)) (format nil "~A via ~A" name format)))))))

(deftest jpeg-round-trip
  (let* ((image (img:decode-image (fixture "baseline.jpg") :backend *backend*))
         (jpeg (img:encode-image image :jpeg :quality 95 :backend *backend*)))
    (ok (eq :jpeg (img:sniff-format jpeg)))
    (ok (> (psnr (rgba (img:decode-image jpeg :backend *backend*)) (rgba image)) 30))
    ;; Lower quality, smaller file.
    (ok (< (length (img:encode-image image :jpeg :quality 30 :backend *backend*)) (length jpeg)))))

(deftest gif-encoding-is-unsupported-for-now
  (let ((image (img:decode-image (fixture "rgb.png") :backend *backend*)))
    (ok (signals (img:encode-image image :gif :backend *backend*) 'img:image-error))))
