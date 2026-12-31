(in-package #:image-backend-lisp/tests)

;;; The written files read by what reads them in the field, and the other way
;;; round: Pillow (where uv is on PATH), Windows' own icon loader, macOS'
;;; iconutil. Each test runs only where its tool is.

(defun tool-output (&rest command)
  "→ the output of COMMAND, or an error."
  (uiop:run-program command :output '(:string :stripped t) :error-output :output))

(defun uv-p () (ignore-errors (tool-output "uv" "--version") t))

(rove-fixtures:deffixture work-directory ()
  "A fresh directory, deleted afterwards."
  (let ((dir (uiop:ensure-directory-pathname
              (merge-pathnames (format nil "image-backend-lisp-icons-~36R"
                                       (random (expt 36 8) (make-random-state t)))
                               (uiop:temporary-directory)))))
    (ensure-directories-exist dir)
    (rove-fixtures:yield dir)
    (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore)))

(defun write-octets (octets path)
  (with-open-file (out path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
    (write-sequence octets out))
  path)

(defun file-octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence octets in)
      octets)))

(defun output-sizes (output)
  "\"16 16\" lines → widths."
  (mapcar (lambda (line) (parse-integer line :junk-allowed t))
          (uiop:split-string output :separator '(#\Newline))))

(deftest-parametrize pillow-reads-our-icons
    ((format sides options seen)
     (:ico '(16 24 32 48 64 256) '() '(16 24 32 48 64 256))
     ;; Pillow has no reader for ic04 and ic05: 32 is the 2x version of 16.
     (:icns '(16 32 64 128 256 512) '(:retina t) '(32 64 128 256 256 512 512)))
  (if (uv-p)
      (rove-fixtures:with-fixture (dir work-directory)
        (let* ((images (mapcar #'picture sides))
               (file (write-octets (apply #'encode-icon images format options)
                                   (merge-pathnames (format nil "ours.~(~A~)" format) dir)))
               (pixels (merge-pathnames "pixels.bin" dir))
               (output (tool-output "uv" "run" "--quiet" "--with" "pillow==11.3.0" "python" "-I"
                                    (uiop:native-namestring
                                     (asdf:system-relative-pathname "image-backend-lisp" "scripts/icon-reference.py"))
                                    (uiop:native-namestring file) (uiop:native-namestring pixels))))
          (ok (equal seen (output-sizes output)) output)
          (let ((same (equalp (file-octets pixels)
                              (apply #'octets (loop for side in seen
                                                    collect (img:image-pixels (picture side)))))))
            (ok same "every pixel"))))
      (skip "uv is not on PATH")))

#+(or win32 windows)
(deftest windows-reads-our-ico
  (rove-fixtures:with-fixture (dir work-directory)
    (let* ((sides '(16 24 32 48 64 256))
           (images (mapcar #'picture sides))
           (file (write-octets (encode-icon images :ico) (merge-pathnames "ours.ico" dir)))
           (pixels (merge-pathnames "pixels.bin" dir))
           (output
             (tool-output "powershell" "-NoProfile" "-NonInteractive" "-ExecutionPolicy" "Bypass" "-File"
                  (uiop:native-namestring
                   (asdf:system-relative-pathname "image-backend-lisp" "scripts/read-icon.ps1"))
                  (uiop:native-namestring file) (uiop:native-namestring pixels)
                  (format nil "~{~D~^,~}" sides))))
      (ok (equal sides (output-sizes output)) output)
      (let ((same (equalp (normalize-rgba (file-octets pixels))
                          (normalize-rgba (apply #'octets (mapcar #'img:image-pixels images))))))
        (ok same "every pixel")))))

#+darwin
(deftest iconutil-round-trip
  (rove-fixtures:with-fixture (dir work-directory)
    (let ((points '(16 32 128 256 512))
          (images (mapcar #'picture '(16 32 64 128 256 512 1024))))
      (labels ((native (path) (string-right-trim "/" (uiop:native-namestring path)))
               (png-name (point scale) (format nil "icon_~Dx~:*~D~:[~;@2x~].png" point (= scale 2)))
               (source (side) (find side images :key #'img:image-width))
               (premultiplied (image)
                 (let ((p (copy-seq (img:image-pixels (img:convert-image image :rgba)))))
                   (dotimes (i (length p) p)
                     (unless (= 3 (mod i 4))
                       (setf (aref p i) (round (* (aref p i) (aref p (+ 3 (- i (mod i 4))))) 255))))))
               (check-picture (image name)
                 ;; macOS may round colours under a low alpha: compare what is seen.
                 (let ((db (psnr (premultiplied image) (premultiplied (source (img:image-width image))))))
                   (ok (> db 40) (format nil "~A: ~,1F dB, starts ~A" name db
                                         (subseq (img:image-pixels image) 0 12))))))
        (testing "iconutil takes our file apart"
          (let ((ours (write-octets (encode-icon images :icns :retina t) (merge-pathnames "ours.icns" dir)))
                (iconset (merge-pathnames "ours.iconset/" dir)))
            (tool-output "iconutil" "-c" "iconset" "-o" (native iconset) (native ours))
            (dolist (point points)
              (dolist (scale '(1 2))
                (let ((png (merge-pathnames (png-name point scale) iconset)))
                  (ok (probe-file png) (file-namestring png))
                  (when (probe-file png)
                    (ok (search (format nil "pixelWidth: ~D" (* point scale))
                                (tool-output "sips" "-g" "pixelWidth" (native png))))
                    (check-picture (img:decode-image png :backend *backend*) (file-namestring png))))))))
        (testing "and we read the one it puts together"
          (let ((iconset (merge-pathnames "theirs.iconset/" dir))
                (theirs (merge-pathnames "theirs.icns" dir)))
            (ensure-directories-exist iconset)
            (dolist (point points)
              (dolist (scale '(1 2))
                (write-octets (img:encode-image (source (* point scale)) :png :backend *backend*)
                              (merge-pathnames (png-name point scale) iconset))))
            (tool-output "iconutil" "-c" "icns" "-o" (native theirs) (native iconset))
            (let ((octets (file-octets theirs)))
              (ok (= 10 (length (icon-frames octets))) (format nil "~A" (chunk-types octets)))
              (loop for image in (icon-frames octets)
                    do (check-picture image (img:image-width image))))))))))
