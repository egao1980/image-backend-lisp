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
    ((format sides)
     (:ico '(16 24 32 48 64 256))
     (:icns '(16 32 64 128 256 512)))
  (if (uv-p)
      (rove-fixtures:with-fixture (dir work-directory)
        (let* ((images (mapcar #'picture sides))
               (file (write-octets (encode-icon images format)
                                   (merge-pathnames (format nil "ours.~(~A~)" format) dir)))
               (pixels (merge-pathnames "pixels.bin" dir))
               (output (tool-output "uv" "run" "--quiet" "--with" "pillow==11.3.0" "python" "-I"
                            (uiop:native-namestring
                             (asdf:system-relative-pathname "image-backend-lisp" "scripts/icon-reference.py"))
                            (uiop:native-namestring file) (uiop:native-namestring pixels))))
          (ok (equal sides (output-sizes output)) output)
          (let ((same (equalp (file-octets pixels) (apply #'octets (mapcar #'img:image-pixels images)))))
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
    (let* ((images (mapcar #'picture '(16 32 64 128 256 512 1024)))
           (ours (write-octets (encode-icon images :icns :retina t) (merge-pathnames "ours.icns" dir)))
           (iconset (merge-pathnames "ours.iconset/" dir))
           (theirs (merge-pathnames "theirs.icns" dir)))
      (flet ((native (path) (string-right-trim "/" (uiop:native-namestring path)))
             (close-p (image)
               (let ((source (find (img:image-width image) images :key #'img:image-width)))
                 (> (psnr (normalize-rgba (rgba image)) (normalize-rgba (rgba source))) 30))))
        (tool-output "iconutil" "-c" "iconset" "-o" (native iconset) (native ours))
        (testing "iconutil takes our file apart"
          (dolist (point '(16 32 128 256 512))
            (dolist (scale '(1 2))
              (let ((png (merge-pathnames (format nil "icon_~Dx~:*~D~:[~;@2x~].png" point (= scale 2)) iconset)))
                (ok (probe-file png) (file-namestring png))
                (when (probe-file png)
                  (let ((image (img:decode-image png :backend *backend*)))
                    (ok (= (* point scale) (img:image-width image) (img:image-height image)))
                    (ok (search (format nil "pixelWidth: ~D" (* point scale))
                                (tool-output "sips" "-g" "pixelWidth" (native png))))
                    (let ((close (close-p image)))
                      (ok close (format nil "~A pixels" (file-namestring png))))))))))
        (testing "and we read the one it puts together"
          (tool-output "iconutil" "-c" "icns" "-o" (native theirs) (native iconset))
          (let ((back (icon-frames (file-octets theirs))))
            (ok (subsetp '(16 32 64 128 256 512 1024) (sizes back))
                (format nil "~A ~A" (chunk-types (file-octets theirs)) (sizes back)))
            (let ((far (sizes (remove-if #'close-p back))))
              (ok (null far)))))))))
