(in-package #:image-backend-lisp)

;;; ICO and ICNS: containers of several sizes of one picture (#3).
;;;
;;; Written: every image as an RGBA PNG, except 16 and 32 pixels in an ICNS
;;; (see +ICNS-WRITTEN+). Windows reads PNG entries at any size since Vista, so
;;; an ICO needs no second, uncompressed form for small sizes.
;;; Read: PNG in both; the DIB entries of older ICO files (1 to 32 bits with
;;; the AND mask); ARGB chunks.

(defstruct icon
  "One image of a file: where its data is and what its header says."
  label                 ; for messages: "image 3", "ic09"
  kind                  ; :PNG, :DIB, :ARGB, or NIL: an encoding not read here
  start end width height
  (bpp 32))

(defun %png-at-p (octets start end)
  (and (<= (+ start 8) end)
       (not (mismatch +png-signature+ octets :start2 start :end2 (+ start 8)))))

(defun %png-icon (b octets start end label)
  (let ((info (%png-probe b (subseq octets start end))))
    (make-icon :label label :kind :png :start start :end end
               :width (img:image-info-width info) :height (img:image-info-height info))))

;;; ICO

(defun %dib-icon (b octets start end label)
  (when (< (- end start) 40) (%truncated b :ico))
  (let ((header (%le32 octets start))
        (width (%le32s octets (+ start 4)))
        (height (%le32s octets (+ start 8))) ; of the pixels and the AND mask together
        (bpp (%le16 octets (+ start 14))))
    (unless (and (= header 40) (plusp width) (plusp height) (evenp height))
      (%corrupt b :ico "~A: header of ~D bytes, ~D × ~D" label header width height))
    (make-icon :label label :kind :dib :start start :end end
               :width width :height (/ height 2) :bpp bpp)))

(defun %parse-ico (b octets limits)
  (let ((n (length octets)) (total 0))
    (when (< n 6) (%truncated b :ico))
    (unless (and (= 0 (%le16 octets 0)) (= 1 (%le16 octets 2)))
      (%corrupt b :ico "not an ICO signature"))
    (let ((count (%le16 octets 4)))
      (when (zerop count) (%corrupt b :ico "no images"))
      (img:check-frames count :limits limits :format :ico)
      (when (> (+ 6 (* 16 count)) n) (%truncated b :ico))
      (loop for i below count
            for at = (+ 6 (* 16 i))
            for size = (%le32 octets (+ at 8))
            for start = (%le32 octets (+ at 12))
            for end = (+ start size)
            for label = (format nil "image ~D" (1+ i))
            do (when (> end n) (%truncated b :ico))
               ;; Entries sharing data would multiply the work a small file asks for.
               (when (> (incf total size) n) (%corrupt b :ico "images overlap"))
            collect (if (%png-at-p octets start end)
                        (%png-icon b octets start end label)
                        (%dib-icon b octets start end label))))))

(defun %decode-dib (b octets icon limits)
  "A DIB entry: a BMP without its file header, then a 1-bit AND mask whose set
bits are transparent. A 32-bit image has its own alpha; the mask counts only
when that alpha is all zero, as in Windows."
  (let* ((start (icon-start icon)) (size (- (icon-end icon) start))
         (w (icon-width icon)) (h (icon-height icon)) (bpp (icon-bpp icon))
         (used (%le32 octets (+ start 32)))
         (colours (cond ((> bpp 8) 0) ((zerop used) (ash 1 bpp)) (t used)))
         (pixels (+ 40 (* 4 colours) (if (= 3 (%le32 octets (+ start 16))) 12 0)))
         (bmp (%octets (+ 14 size))))
    (when (> pixels size) (%truncated b :ico))
    (flet ((u32 (at value) (dotimes (k 4) (setf (aref bmp (+ at k)) (ldb (byte 8 (* 8 k)) value)))))
      (replace bmp octets :start1 14 :start2 start :end2 (icon-end icon))
      (setf (aref bmp 0) 66 (aref bmp 1) 77)
      (u32 10 (+ 14 pixels))
      (u32 22 h))
    (let* ((image (img:convert-image (%bmp-decode b bmp limits) :rgba))
           (out (img:image-pixels image))
           (mask (+ start pixels (* h 4 (ceiling (* w bpp) 32))))
           (stride (* 4 (ceiling w 32))))
      (cond
        ((loop for i from 3 below (length out) by 4 thereis (< (aref out i) 255))) ; its own alpha
        ((<= (+ mask (* h stride)) (icon-end icon))
         (dotimes (y h)
           (let ((row (+ mask (* stride (- h 1 y)))))
             (dotimes (x w)
               (when (logbitp (- 7 (mod x 8)) (aref octets (+ row (floor x 8))))
                 (setf (aref out (+ 3 (* 4 (+ x (* y w))))) 0))))))
        ((< bpp 32) (%truncated b :ico "no room for the AND mask")))
      image)))

(defun %ico-encode (b images)
  (let* ((data (mapcar (lambda (image)
                         (let ((w (img:image-width image)) (h (img:image-height image)))
                           (unless (and (<= 1 w 256) (<= 1 h 256))
                             (error 'img:image-encode-error
                                    :format :ico :backend b
                                    :cause (format nil "~D × ~D image; an ICO holds 1 to 256 pixels a side" w h)))
                           (%png-encode b (img:convert-image image :rgba))))
                       images))
         (offset (+ 6 (* 16 (length images)))))
    (with-octet-output (s)
      (flet ((le (value octets)
               (dotimes (k octets) (write-byte (ldb (byte 8 (* 8 k)) value) s))))
        (le 0 2) (le 1 2) (le (length images) 2)
        (loop for image in images
              for png in data
              do (le (mod (img:image-width image) 256) 1) ; 256 is stored as 0
                 (le (mod (img:image-height image) 256) 1)
                 (le 0 2)                                 ; no palette, reserved
                 (le 1 2) (le 32 2)                       ; planes, bits per pixel
                 (le (length png) 4) (le offset 4)
                 (incf offset (length png))))
      (dolist (png data) (write-sequence png s)))))

;;; ICNS

(defparameter +icns-written+
  '((16 "ic04") (32 "ic05" "ic11") (64 "ic12") (128 "ic07")
    (256 "ic08" "ic13") (512 "ic09" "ic14") (1024 "ic10"))
  "Pixels a side → chunk type and, where there is one, the type of the same
pixels as the 2x version of half the size. ic12 and ic10 are only that (32
and 512 at 2x). These are the types iconutil writes: ic04 and ic05 hold ARGB,
the rest PNG. Not icp4, icp5 and icp6: iconutil takes a PNG there for packed
RGB and reads noise.")

(defparameter +icns-sides+
  '(("icp4" . 16) ("icp5" . 32) ("icp6" . 64) ("ic07" . 128) ("ic08" . 256) ("ic09" . 512)
    ("ic10" . 1024) ("ic11" . 32) ("ic12" . 64) ("ic13" . 256) ("ic14" . 512)
    ("ic04" . 16) ("ic05" . 32) ("icsb" . 18) ("icsB" . 36) ("sb24" . 24) ("SB24" . 48)
    ;; before Mac OS X 10.5: packed RGB with the mask in another chunk
    ("is32" . 16) ("il32" . 32) ("ih32" . 48) ("it32" . 128))
  "Chunk types that are images, with their pixels a side. Any other chunk
(contents, masks, names, 1- to 8-bit icons) is passed over.")

(defun %parse-icns (b octets limits)
  (let ((n (length octets)) (pos 8) (icons '()))
    (when (< n 8) (%truncated b :icns))
    (unless (= #x69636e73 (%be32 octets 0)) (%corrupt b :icns "not an ICNS signature"))
    (let ((total (%be32 octets 4)))
      (when (> total n) (%truncated b :icns))
      (loop while (< pos total)
            do (when (> (+ pos 8) total) (%truncated b :icns))
               (let* ((size (%be32 octets (+ pos 4)))
                      (start (+ pos 8)) (end (+ pos size))
                      (type (map 'string #'code-char (subseq octets pos (+ pos 4))))
                      (side (cdr (assoc type +icns-sides+ :test #'string=))))
                 (when (< size 8) (%corrupt b :icns "chunk of ~D bytes" size))
                 (when (> end total) (%truncated b :icns))
                 (when side
                   (push (cond ((%png-at-p octets start end) (%png-icon b octets start end type))
                               (t (make-icon :label type :start start :end end :width side :height side
                                             :kind (and (<= (+ start 4) end)
                                                        (= #x41524742 (%be32 octets start)) ; "ARGB"
                                                        :argb))))
                         icons)
                   (img:check-frames (length icons) :limits limits :format :icns))
                 (setf pos end))))
    (or (nreverse icons) (%corrupt b :icns "no images"))))

(defun %decode-argb (b octets icon)
  "\"ARGB\", then the A, R, G and B planes, run-length coded: N < 128 is
followed by N + 1 octets, any other N by one octet to repeat N - 125 times.
The colours are not premultiplied. Where the code would be longer than the
planes, iconutil cuts it off at their length: the missing samples are 0."
  (let* ((pos (+ 4 (icon-start icon))) (end (icon-end icon))
         (count (* (icon-width icon) (icon-height icon)))
         (out (%octets (* 4 count)))
         (cut-off-p (= (- end pos) (length out)))
         (at 0))
    (flet ((next ()
             (cond ((< pos end) (prog1 (aref octets pos) (incf pos)))
                   (cut-off-p 0)
                   (t (%truncated b :icns))))
           (put (value)
             (when (< at (length out))
               (multiple-value-bind (plane pixel) (floor at count)
                 (setf (aref out (+ (* 4 pixel) (mod (+ plane 3) 4))) value))
               (incf at))))
      (loop while (< at (length out))
            do (let ((n (next)))
                 (if (< n 128)
                     (loop repeat (1+ n) do (put (next)))
                     (let ((value (next)))
                       (loop repeat (- n 125) do (put value)))))))
    (img:make-image :width (icon-width icon) :height (icon-height icon) :format :rgba :pixels out)))

(defun %argb-encode (image)
  "The RGBA IMAGE as %DECODE-ARGB reads it. A run is 3 to 130 equal octets."
  (let* ((pixels (img:image-pixels image)) (count (floor (length pixels) 4)))
    (with-octet-output (s)
      (write-sequence #(65 82 71 66) s)
      (dolist (channel '(3 0 1 2))
        (flet ((at (i) (aref pixels (+ channel (* 4 i)))))
          (flet ((run (i)
                   (loop for k from i below (min count (+ i 130))
                         while (= (at k) (at i)) count t)))
            (loop with i = 0
                  while (< i count)
                  do (let ((n (run i)))
                       (if (>= n 3)
                           (progn (write-byte (+ n 125) s) (write-byte (at i) s) (incf i n))
                           (let ((end (loop for k from i below (min count (+ i 128))
                                            until (>= (run k) 3)
                                            finally (return k))))
                             (write-byte (- end i 1) s)
                             (loop while (< i end) do (write-byte (at i) s) (incf i))))))))))))

(defun %icns-encode (b images retina)
  (let ((chunks (loop for image in images
                      for w = (img:image-width image)
                      for h = (img:image-height image)
                      for types = (and (= w h) (rest (assoc w +icns-written+)))
                      unless types
                        do (error 'img:image-encode-error
                                  :format :icns :backend b
                                  :cause (format nil "~D × ~D image; an ICNS holds squares of ~{~D~^, ~} pixels"
                                                 w h (mapcar #'first +icns-written+)))
                      append (let ((image (img:convert-image image :rgba)))
                               (loop for type in (if retina types (list (first types)))
                                     collect (cons type (if (member type '("ic04" "ic05") :test #'string=)
                                                            (%argb-encode image)
                                                            (%png-encode b image))))))))
    (with-octet-output (s)
      (flet ((head (type size)
               (loop for c across type do (write-byte (char-code c) s))
               (loop for shift in '(24 16 8 0) do (write-byte (ldb (byte 8 shift) size) s))))
        (head "icns" (reduce #'+ chunks :key (lambda (c) (+ 8 (length (cdr c)))) :initial-value 8))
        (loop for (type . data) in chunks
              do (head type (+ 8 (length data)))
                 (write-sequence data s))))))

;;; Both

(defun %parse-icons (b format octets limits)
  (ecase format
    (:ico (%parse-ico b octets limits))
    (:icns (%parse-icns b octets limits))))

(defun %largest-icon (icons)
  "The icon with the most pixels, then the most colours."
  (flet ((area (icon) (* (icon-width icon) (icon-height icon))))
    (reduce (lambda (a b)
              (if (or (> (area b) (area a)) (and (= (area b) (area a)) (> (icon-bpp b) (icon-bpp a))))
                  b
                  a))
            icons)))

(defun %icon-probe (b format octets)
  (let* ((icons (%parse-icons b format octets img:*image-limits*))
         (largest (%largest-icon icons)))
    (img:make-image-info :format format :width (icon-width largest) :height (icon-height largest)
                         :pixel-format :rgba :depth 8 :frame-count (length icons))))

(defun %decode-icon-image (b format octets icon limits)
  (ecase (icon-kind icon)
    (:png (%png-decode b (subseq octets (icon-start icon) (icon-end icon)) limits nil))
    (:dib (%decode-dib b octets icon limits))
    (:argb (%decode-argb b octets icon))
    ((nil) (error 'img:image-unsupported-feature
                  :format format :backend b
                  :feature (format nil "~A, ~D pixels, neither PNG nor ARGB"
                                   (icon-label icon) (icon-width icon))))))

(defun %icon-decode (b format octets limits frames)
  "The largest image or, with FRAMES, every one in file order. There the
restart CONTINUE leaves out an image of an encoding not read here."
  (let ((icons (%parse-icons b format octets limits)))
    (if frames
        (progn
          (img:check-dimensions (reduce #'max icons :key #'icon-width)
                                (reduce #'max icons :key #'icon-height)
                                4 :limits limits :format format :frames (length icons))
          (img:make-image-sequence
           :frames (loop for icon in icons
                         for image = (with-simple-restart (continue "Leave out ~A." (icon-label icon))
                                       (%decode-icon-image b format octets icon limits))
                         when image collect (%as-frame image))))
        (%decode-icon-image b format octets (%largest-icon icons) limits))))
