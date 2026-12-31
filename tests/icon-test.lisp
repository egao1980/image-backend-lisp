(in-package #:image-backend-lisp/tests)

;;; ICO and ICNS (#3): several sizes of one picture in one file.

(defun icon-expected ()
  (with-open-file (in (fixture "icon-expected.sexp"))
    (with-standard-io-syntax
      (let ((*read-eval* nil)) (loop for form = (read in nil) while form collect form)))))

(defun picture (width &optional (height width) (format :rgba))
  "A gradient with every alpha value, different at every size."
  (let* ((channels (img:channels format))
         (pixels (make-array (* width height channels) :element-type '(unsigned-byte 8))))
    (dotimes (y height)
      (dotimes (x width)
        (dotimes (c channels)
          (setf (aref pixels (+ c (* channels (+ x (* y width)))))
                (mod (+ width (* x (+ 3 (* 2 c))) (* y (+ 5 c))) 256)))))
    (img:make-image :width width :height height :format format :pixels pixels)))

(defun encode-icon (images format &rest options)
  (apply #'img:encode-image images format :backend *backend* options))

(defun decode-icon (octets)
  "The largest image."
  (img:decode-image octets :backend *backend* :formats '(:ico :icns)))

(defun icon-frames (octets)
  (img:image-sequence-frames
   (img:decode-frames octets :backend *backend* :formats '(:ico :icns))))

(defun sizes (images) (mapcar #'img:image-width images))

(defun ascii (string) (map '(vector (unsigned-byte 8)) #'char-code string))

(defun octets (&rest parts)
  "Octets, strings and vectors joined."
  (coerce (loop for part in parts
                append (etypecase part
                         (integer (list part))
                         (string (coerce (ascii part) 'list))
                         (vector (coerce part 'list))))
          '(simple-array (unsigned-byte 8) (*))))

(defun be32 (n) (octets (ldb (byte 8 24) n) (ldb (byte 8 16) n) (ldb (byte 8 8) n) (ldb (byte 8 0) n)))
(defun le32 (n) (reverse (be32 n)))

(defun chunk (type data) (octets type (be32 (+ 8 (length data))) data))
(defun icns (&rest chunks)
  (let ((body (apply #'octets chunks)))
    (octets "icns" (be32 (+ 8 (length body))) body)))

(defun chunk-types (icns)
  (loop with at = 8
        while (< at (length icns))
        collect (map 'string #'code-char (subseq icns at (+ at 4)))
        do (incf at (reduce (lambda (a b) (+ (* 256 a) b)) (subseq icns (+ at 4) (+ at 8))))))

(deftest icon-claims
  (let ((formats (img:backend-formats *backend*)))
    (dolist (format '(:ico :icns))
      (dolist (operation '(:decode :encode))
        (ok (find-if (lambda (e) (and (eq (first e) format) (eq (second e) operation))) formats))))))

(deftest-parametrize icon-round-trip
    ((format sides)
     (:ico '(16 24 32 48 64 256))
     (:icns '(16 32 64 128 256 512)))
  (let* ((images (mapcar #'picture sides))
         (file (encode-icon (reverse images) format))
         (back (icon-frames file)))
    (ok (eq format (img:sniff-format file)))
    (ok (equal sides (sizes back)))
    (let ((same (every (lambda (a b) (equalp (img:image-pixels a) (img:image-pixels b))) images back)))
      (ok same "every pixel"))
    (ok (every (lambda (i) (eq :rgba (img:image-format i))) back))
    (testing "DECODE-IMAGE and PROBE-IMAGE give the largest"
      (ok (equalp (img:image-pixels (decode-icon file)) (img:image-pixels (first (last images)))))
      (with-formats (:ico :icns)
        (let ((info (probe file)))
          (ok (eq format (img:image-info-format info)))
          (ok (= (first (last sides)) (img:image-info-width info) (img:image-info-height info)))
          (ok (= (length sides) (img:image-info-frame-count info)))
          (ng (img:image-info-animated-p info)))))
    (testing "the same file whatever the order of the images"
      (ok (equalp file (encode-icon images format))))))

(deftest ico-bytes
  (let* ((small (picture 1)) (large (picture 256 2))
         (png-1 (img:encode-image small :png :backend *backend*))
         (png-2 (img:encode-image large :png :backend *backend*))
         (at (+ 6 16 16)))
    (ok (equalp (encode-icon (list large small) :ico)
                (octets 0 0 1 0 2 0
                        ;; width height colours reserved planes(2) bits(2) size offset
                        1 1 0 0 1 0 32 0 (le32 (length png-1)) (le32 at)
                        0 2 0 0 1 0 32 0 (le32 (length png-2)) (le32 (+ at (length png-1)))
                        png-1 png-2)))))

(deftest icns-bytes
  (let* ((image (picture 128)) (png (img:encode-image image :png :backend *backend*)))
    (ok (equalp (encode-icon image :icns)
                (octets "icns" (be32 (+ 16 (length png)))
                        "ic07" (be32 (+ 8 (length png))) png))))
  (testing "16 pixels: ARGB planes, runs of 3 to 130, up to 128 octets as they are"
    (let ((image (picture 16)))
      (fill (img:image-pixels image) 7)
      (setf (subseq (img:image-pixels image) 0 8) #(1 7 7 7 2 7 7 7)) ; red starts 1 2
      (let ((plane #(255 7 251 7)))                                   ; 130 + 126
        (ok (equalp (encode-icon image :icns)
                    (let ((data (octets "ARGB" plane 1 1 2 255 7 249 7 plane plane)))
                      (octets "icns" (be32 (+ 16 (length data))) "ic04" (be32 (+ 8 (length data))) data))))))))

(deftest images-without-alpha-are-stored-as-rgba
  ;; Windows wants 32-bit PNG entries.
  (dolist (format '(:ico :icns))
    (let ((back (decode-icon (encode-icon (picture 16 16 :rgb) format))))
      (ok (eq :rgba (img:image-format back)))
      (ok (equalp (rgba back) (rgba (picture 16 16 :rgb)))))))

(deftest icns-types
  ;; The types iconutil writes; with :RETINA all ten of an iconset.
  (let ((images (mapcar #'picture '(16 32 64 128 256 512 1024))))
    (ok (equal '("ic04" "ic05" "ic12" "ic07" "ic08" "ic09" "ic10")
               (chunk-types (encode-icon images :icns))))
    (ok (equal '("ic04" "ic05" "ic11" "ic12" "ic07" "ic08" "ic13" "ic09" "ic14" "ic10")
               (chunk-types (encode-icon images :icns :retina t))))))

(deftest sizes-an-icon-cannot-hold
  (ok (signals (encode-icon (picture 257 16) :ico) 'img:image-encode-error))
  (ok (signals (encode-icon (list (picture 16) (picture 48)) :icns) 'img:image-encode-error))
  (ok (signals (encode-icon (picture 16 32) :icns) 'img:image-encode-error))
  (ok (search "48" (handler-case (encode-icon (picture 48) :icns)
                     (img:image-encode-error (e) (princ-to-string e))))))

(deftest-parametrize icon-fixtures
    ((name) :rows (loop for e in (icon-expected) collect (list (getf e :name))))
  ;; dib.ico: entries of 1, 4, 8, 24 and 32 bits with the AND mask.
  (let ((want (getf (find name (icon-expected) :key (lambda (e) (getf e :name)) :test #'string=)
                    :frames))
        (images (icon-frames (read-octets name))))
    (ok (= (length want) (length images)))
    (loop for w in want for image in images
          do (ok (and (= (getf w :width) (img:image-width image))
                      (= (getf w :height) (img:image-height image))
                      (equalp (rgba image) (normalize-rgba (hex-octets (getf w :rgba)))))
                 (format nil "~A, ~D pixels" name (getf w :width))))))

(deftest icns-argb
  ;; What iconutil writes for 16 and 32 pixels: "ARGB", then the A, R, G and B
  ;; planes, run-length coded. N < 128: N + 1 octets follow; else N - 125 copies.
  (flet ((run (n value) (loop while (plusp n)
                              for k = (min n 130)
                              append (list (+ k 125) value)
                              do (decf n k))))
    (let* ((plane (lambda (v) (coerce (run 256 v) 'vector)))
           (data (octets "ARGB" (funcall plane 255) (funcall plane 10)
                         ;; green: three literals, then runs
                         2 1 2 3 (coerce (run 253 20) 'vector)
                         (funcall plane 30)))
           (image (decode-icon (icns (chunk "ic04" data)))))
      (ok (= 16 (img:image-width image) (img:image-height image)))
      (ok (equalp #(10 1 30 255 10 2 30 255 10 3 30 255 10 20 30 255)
                  (subseq (img:image-pixels image) 0 16)))
      (ok (signals (decode-icon (icns (chunk "ic04" (subseq data 0 12)))) 'img:image-truncated)))))

(defun opaque (image)
  (loop for i from 3 below (length (img:image-pixels image)) by 4
        do (setf (aref (img:image-pixels image) i) 255))
  image)

(deftest iconutil-files
  ;; Made by iconutil on macOS from (PICTURE 16) and (PICTURE 32) as PNG.
  (loop for image in (icon-frames (read-octets "iconutil-opaque.icns"))
        for side in '(16 32)
        do (let ((same (equalp (img:image-pixels image) (img:image-pixels (opaque (picture side))))))
             (ok same (format nil "opaque, ~D pixels" side))))
  (testing "noise: the code is longer than the planes and iconutil cut it off"
    (loop for image in (icon-frames (read-octets "iconutil-gradient.icns"))
          for side in '(16 32)
          for lost in '(8 26)            ; samples at the end of the blue plane
          do (let* ((got (img:image-pixels image))
                    (want (img:image-pixels (picture side)))
                    ;; iconutil went through premultiplied colours, so a colour
                    ;; is off by up to half a step of 255 / alpha.
                    (wrong (loop for i below (length want)
                                 for alpha = (aref want (+ 3 (- i (mod i 4))))
                                 for bound = (cond ((= 3 (mod i 4)) 0)
                                                   ((zerop alpha) 255)
                                                   (t (1+ (/ 255 (* 2 alpha)))))
                                 count (> (abs (- (aref got i) (aref want i))) bound))))
               (ok (<= wrong lost) (format nil "~D pixels, ~D samples lost" side wrong))))))

(deftest argb-as-iconutil-writes-it
  (let ((ours (encode-icon (list (opaque (picture 16)) (opaque (picture 32))) :icns))
        (theirs (read-octets "iconutil-opaque.icns")))
    ;; Theirs has an "info" chunk as well, before these two.
    (let ((same (equalp (subseq ours 8) (subseq theirs (search (ascii "ic04") theirs)))))
      (ok same "ic04 and ic05, every octet"))))

(deftest icns-images-we-cannot-read
  (let* ((old (chunk "it32" #(0 0 0 0 255 1)))
         (jpeg-2000 (chunk "ic09" (octets 0 0 0 12 "jP  " 13 10 135 10)))
         (small (chunk "icp4" (img:encode-image (picture 16) :png :backend *backend*)))
         (toc (chunk "TOC " #(1 2 3))))
    (testing "a clear condition when it is the one asked for"
      (dolist (bad (list old jpeg-2000))
        (ok (signals (decode-icon (icns small bad)) 'img:image-unsupported-feature))))
    (testing "CONTINUE skips it"
      (ok (equal '(16) (sizes (handler-bind ((img:image-unsupported-feature #'continue))
                                (icon-frames (icns old small jpeg-2000)))))))
    (testing "chunks that are not images are passed over"
      (ok (equal '(16) (sizes (icon-frames (icns toc small))))))))

(deftest-parametrize hostile-icons
    ((octets condition)
     ((octets 0 0 1 0 0 0) 'img:image-corrupt)                    ; no images
     ((octets 0 0 1 0 1 0 16 16) 'img:image-truncated)            ; directory cut
     ((octets 0 0 1 0 1 0 16 16 0 0 1 0 32 0 (le32 90) (le32 22)) 'img:image-truncated)
     ((octets 0 0 1 0 255 255) 'img:image-limit-exceeded)         ; 65535 images
     ((octets "icns" (be32 8)) 'img:image-corrupt)
     ((octets "icns" (be32 4000) "icp4") 'img:image-truncated)
     ((octets "icns" (be32 16) "icp4" (be32 0)) 'img:image-corrupt) ; would never end
     ((octets "icns" (be32 16) "icp4" (be32 99)) 'img:image-truncated))
  (ok (signals (icon-frames octets) condition))
  (ok (signals (decode-icon octets) condition)))

(deftest overlapping-entries-are-refused
  ;; A directory whose entries all name the same data decodes it once per entry.
  (let* ((png (img:encode-image (picture 64) :png :backend *backend*))
         (entry (octets 64 64 0 0 1 0 32 0 (le32 (length png)) (le32 (+ 6 32)))))
    (ok (signals (icon-frames (octets 0 0 1 0 2 0 entry entry png)) 'img:image-corrupt))))

(deftest icon-limits-cover-all-images
  (let ((file (encode-icon (mapcar #'picture '(64 128 256)) :ico)))
    (ok (signals (img:decode-frames file :backend *backend* :formats '(:ico)
                                    :limits (img:make-image-limits :max-bytes (* 2 4 256 256)))
                 'img:image-limit-exceeded))
    (ok (signals (img:decode-frames file :backend *backend* :formats '(:ico)
                                    :limits (img:make-image-limits :max-frames 2))
                 'img:image-limit-exceeded))))

(deftest icon-fuzz
  (let ((seed 1980))
    (flet ((rnd (n) (setf seed (mod (+ (* seed 1103515245) 12345) 2147483648))
             (mod (ash seed -8) n)))
      (dolist (good (list (read-octets "dib.ico") (read-octets "pillow.ico")
                          (encode-icon (mapcar #'picture '(16 32)) :icns :retina t)))
        (ok (loop repeat 100
                  always (let ((bad (copy-seq good)))
                           ;; mostly in the headers, where the structure is
                           (dotimes (k (1+ (rnd 4)))
                             (setf (aref bad (rnd (if (zerop (rnd 2)) 200 (length bad)))) (rnd 256)))
                           (when (zerop (rnd 4)) (setf bad (subseq bad 0 (rnd (length bad)))))
                           (handler-case
                               (handler-bind ((warning #'muffle-warning))
                                 (img:decode-frames bad :format (img:sniff-format good) :backend *backend*
                                                        :formats '(:ico :icns))
                                 t)
                             (img:image-error () t)))))))))
