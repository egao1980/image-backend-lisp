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
          (sides '(16 32 64 128 256 512 1024))
          (theirs (merge-pathnames "theirs.icns" dir)))
      (labels ((native (path) (string-right-trim "/" (uiop:native-namestring path)))
               (png-name (point scale) (format nil "icon_~Dx~:*~D~:[~;@2x~].png" point (= scale 2)))
               (check-picture (image want name)
                 (let* ((got (rgba image)) (want (rgba want)) (same (equalp got want)))
                   (ok same (format nil "~A, every pixel~@[; largest difference ~D~]" name
                                    (and (not same) (= (length got) (length want))
                                         (loop for a across got
                                               for b across want
                                               maximize (abs (- a b))))))))
               (take-apart (file name)
                 (let ((iconset (merge-pathnames (format nil "~A.iconset/" name) dir)))
                   (tool-output "iconutil" "-c" "iconset" "-o" (native iconset) (native file))
                   iconset)))
        (testing "sips, which reads through ImageIO"
          (dolist (side sides)
            (let ((ours (write-octets (encode-icon (picture side) :icns)
                                      (merge-pathnames (format nil "~D.icns" side) dir)))
                  (png (merge-pathnames (format nil "~D.png" side) dir)))
              (tool-output "sips" "-s" "format" "png" (native ours) "--out" (native png))
              (check-picture (img:decode-image png :backend *backend*) (picture side) side))))
        (testing "we read the file iconutil puts together"
          (let ((iconset (merge-pathnames "source.iconset/" dir)))
            (ensure-directories-exist iconset)
            (dolist (point points)
              (dolist (scale '(1 2))
                (write-octets (img:encode-image (opaque (picture (* point scale))) :png :backend *backend*)
                              (merge-pathnames (png-name point scale) iconset))))
            (tool-output "iconutil" "-c" "icns" "-o" (native theirs) (native iconset))
            (let* ((octets (file-octets theirs)) (images (icon-frames octets)))
              (ok (equal '(16 32 32 64 128 256 256 512 512 1024) (sort (sizes images) #'<))
                  (format nil "~A" (chunk-types octets)))
              (dolist (image images)
                (check-picture image (opaque (picture (img:image-width image)))
                               (img:image-width image))))))
        (testing "iconutil takes our file apart"
          (let* ((ours (write-octets (encode-icon (mapcar (lambda (side) (opaque (picture side))) sides)
                                                  :icns :retina t)
                                     (merge-pathnames "ours.icns" dir)))
                 (from-ours (take-apart ours "ours"))
                 (from-theirs (take-apart theirs "theirs")))
            (dolist (point points)
              (dolist (scale '(1 2))
                (let* ((name (png-name point scale))
                       (png (merge-pathnames name from-ours)))
                  (ok (probe-file png) name)
                  (when (probe-file png)
                    ;; iconutil changes the colours of ic04 and ic05 on the way
                    ;; out, from its own file too: compare with that.
                    (check-picture (img:decode-image png :backend *backend*)
                                   (if (and (= scale 1) (<= point 32))
                                       (img:decode-image (merge-pathnames name from-theirs) :backend *backend*)
                                       (opaque (picture (* point scale))))
                                   name)))))))))))
