(in-package #:image-backend-lisp)

;;; PNG + APNG decoder. Chunks are checked (CRC damage warns), every
;;; zlib stream is inflated through compression-protocol with MAX-OUTPUT set
;;; to the exact size the header implies, so a zlib bomb stops there.

(defparameter +png-signature+ #(137 80 78 71 13 10 26 10))

(defstruct (png (:conc-name png-))
  width height depth ctype interlace
  palette            ; octets, 3 per entry
  trns               ; raw tRNS octets
  gamma icc
  actl-frames actl-plays
  (idat '())         ; list of (start . end), in order
  idat-frame         ; FCTL if IDAT is the first animation frame
  (frames '()))      ; list of FCTLs, in order

(defstruct fctl width height x y delay-ms dispose blend (data '()))

(defun %crc (octets start end)
  (let ((c (make-instance 'salza2:crc32-checksum)))
    (salza2:update c octets start (- end start))
    (salza2:result c)))

(defun %chunk-type (v i)
  (let ((s (make-string 4)))
    (dotimes (k 4 s)
      (let ((b (aref v (+ i k))))
        (unless (or (<= 65 b 90) (<= 97 b 122)) (return nil))
        (setf (char s k) (code-char b))))))

(defun %map-png-chunks (b octets function &key verify-crc)
  "Call FUNCTION with (type start end) for each chunk up to and including
IEND. Truncation and bad structure signal IMAGE-DECODE-ERRORs."
  (let ((n (length octets)) (pos 8))
    (unless (and (>= n 8) (every #'= +png-signature+ (subseq octets 0 8)))
      (%corrupt b :png "not a PNG signature"))
    (loop
      (when (> (+ pos 12) n) (%truncated b :png))
      (let* ((len (%be32 octets pos))
             (type (or (%chunk-type octets (+ pos 4)) (%corrupt b :png "bad chunk type")))
             (start (+ pos 8))
             (end (+ start len)))
        (when (> len #x7fffffff) (%corrupt b :png "chunk length ~D" len))
        (when (> (+ end 4) n) (%truncated b :png))
        (when (and verify-crc (/= (%crc octets (+ pos 4) end) (%be32 octets end)))
          (warn 'img:image-crc-mismatch :chunk type))
        (funcall function type start end)
        (when (string= type "IEND") (return))
        (setf pos (+ end 4))))))

(defun %png-channels (ctype)
  (ecase ctype (0 1) (2 3) (3 1) (4 2) (6 4)))

(defun %png-out-format (png)
  (let ((trns (png-trns png)))
    (ecase (png-ctype png)
      (0 (if trns :gray-alpha :gray))
      ((2 3) (if trns :rgba :rgb))
      (4 :gray-alpha)
      (6 :rgba))))

(defun %parse-fctl (b octets start end png)
  (unless (= (- end start) 26) (%corrupt b :png "fcTL length"))
  (let* ((w (%be32 octets (+ start 4))) (h (%be32 octets (+ start 8)))
         (x (%be32 octets (+ start 12))) (y (%be32 octets (+ start 16)))
         (num (%be16 octets (+ start 20))) (den (%be16 octets (+ start 22)))
         (dispose (aref octets (+ start 24))) (blend (aref octets (+ start 25))))
    (when (or (zerop w) (zerop h) (> (+ x w) (png-width png)) (> (+ y h) (png-height png)))
      (%corrupt b :png "fcTL region ~D×~D+~D+~D outside the canvas" w h x y))
    (unless (and (<= dispose 2) (<= blend 1)) (%corrupt b :png "fcTL ops"))
    (make-fctl :width w :height h :x x :y y
               :delay-ms (round (* num 1000) (if (zerop den) 100 den))
               :dispose (aref #(:none :background :previous) dispose)
               :blend (aref #(:source :over) blend))))

(defun %parse-png (b octets &key verify-crc header-only)
  "→ a PNG struct. HEADER-ONLY stops at the first IDAT."
  (let ((png nil) (seen-idat nil) (current nil))
    (block walk
      (%map-png-chunks
       b octets
       (lambda (type start end)
         (let ((len (- end start)))
           (cond
             ((null png)
              (unless (and (string= type "IHDR") (= len 13)) (%corrupt b :png "IHDR must come first"))
              (let ((w (%be32 octets start)) (h (%be32 octets (+ start 4)))
                    (depth (aref octets (+ start 8))) (ctype (aref octets (+ start 9)))
                    (interlace (aref octets (+ start 12))))
                (unless (and (< 0 w #x80000000) (< 0 h #x80000000))
                  (%corrupt b :png "size ~D×~D" w h))
                (unless (member depth (case ctype (0 '(1 2 4 8 16)) (3 '(1 2 4 8)) ((2 4 6) '(8 16))))
                  (%corrupt b :png "colour type ~D at depth ~D" ctype depth))
                (unless (and (zerop (aref octets (+ start 10))) (zerop (aref octets (+ start 11)))
                             (<= interlace 1))
                  (%corrupt b :png "compression, filter or interlace method"))
                (setf png (make-png :width w :height h :depth depth :ctype ctype :interlace interlace))))
             ((string= type "IHDR") (%corrupt b :png "second IHDR"))
             ((string= type "PLTE")
              (unless (and (zerop (mod len 3)) (<= 3 len 768)) (%corrupt b :png "PLTE length ~D" len))
              (setf (png-palette png) (subseq octets start end)))
             ((string= type "tRNS")
              (unless seen-idat
                (when (case (png-ctype png) (0 (= len 2)) (2 (= len 6)) (3 (<= len 256)))
                  (setf (png-trns png) (subseq octets start end)))))
             ((string= type "gAMA")
              (when (and (= len 4) (not seen-idat) (plusp (%be32 octets start)))
                (setf (png-gamma png) (/ (%be32 octets start) 100000))))
             ((string= type "iCCP")
              (unless (or seen-idat header-only)
                (let ((nul (position 0 octets :start start :end (min end (+ start 80)))))
                  (when (and nul (< (+ nul 2) end))
                    (setf (png-icc png)
                          (handler-case
                              (cmp:decompress (subseq octets (+ nul 2) end) :algorithm :zlib
                                              :max-output (* 16 1024 1024))
                            (error () nil)))))))
             ((string= type "acTL")
              (when (and (= len 8) (not seen-idat))
                (setf (png-actl-frames png) (%be32 octets start)
                      (png-actl-plays png) (%be32 octets (+ start 4)))))
             ((string= type "fcTL")
              (when (png-actl-frames png)
                (setf current (%parse-fctl b octets start end png))
                (if seen-idat
                    (push current (png-frames png))
                    (setf (png-idat-frame png) current))))
             ((string= type "IDAT")
              (when (and seen-idat (not (eq seen-idat :open)))
                (%corrupt b :png "IDAT chunks are not consecutive"))
              (when header-only (return-from walk))
              (setf seen-idat :open)
              (push (cons start end) (png-idat png)))
             ((string= type "fdAT")
              (unless (and current (not (eq current (png-idat-frame png))) (>= len 4))
                (%corrupt b :png "fdAT without fcTL"))
              (push (cons (+ start 4) end) (fctl-data current)))
             ((string= type "IEND"))
             ((logbitp 5 (char-code (char type 0))))   ; ancillary: skip
             (t (%corrupt b :png "unknown critical chunk ~A" type)))
           (when (and (eq seen-idat :open) (not (string= type "IDAT")))
             (setf seen-idat t))))
       :verify-crc verify-crc))
    (unless png (%corrupt b :png "no IHDR"))
    (when (and (= (png-ctype png) 3) (null (png-palette png)) (not header-only))
      (%corrupt b :png "palette image without PLTE"))
    (unless (or header-only (png-idat png)) (%corrupt b :png "no IDAT"))
    (setf (png-idat png) (nreverse (png-idat png))
          (png-frames png) (nreverse (png-frames png)))
    (dolist (f (png-frames png)) (setf (fctl-data f) (nreverse (fctl-data f))))
    (when (png-idat-frame png) (setf (fctl-data (png-idat-frame png)) (png-idat png)))
    png))

;;; Adam7: (x0 y0 dx dy) per pass.
(defparameter +adam7+ '((0 0 8 8) (4 0 8 8) (0 4 4 8) (2 0 4 4) (0 2 2 4) (1 0 2 2) (0 1 1 2)))

(defun %passes (png width height)
  "→ list of (x0 y0 dx dy pass-width pass-height), empty passes dropped."
  (loop for (x0 y0 dx dy) in (if (= 1 (png-interlace png)) +adam7+ '((0 0 1 1)))
        for pw = (if (>= x0 width) 0 (ceiling (- width x0) dx))
        for ph = (if (>= y0 height) 0 (ceiling (- height y0) dy))
        when (and (plusp pw) (plusp ph))
          collect (list x0 y0 dx dy pw ph)))

(defun %row-bytes (png pw)
  (ceiling (* pw (%png-channels (png-ctype png)) (png-depth png)) 8))

(defun %concat-ranges (octets ranges)
  (let* ((total (loop for (s . e) in ranges sum (- e s)))
         (out (%octets total)) (pos 0))
    (loop for (s . e) in ranges
          do (replace out octets :start1 pos :start2 s :end2 e)
             (incf pos (- e s)))
    out))

(defun %inflate-exact (b octets ranges size)
  "Inflate the zlib stream in RANGES → exactly SIZE octets, never more."
  (let ((data (handler-case
                  (cmp:decompress (%concat-ranges octets ranges) :algorithm :zlib :max-output size)
                (cmp:compression-limit-exceeded ()
                  (%corrupt b :png "image data inflates past ~:D bytes" size))
                (cmp:compression-error (e) (%corrupt b :png "~A" e)))))
    (when (< (length data) size)
      (%truncated b :png (format nil "~:D of ~:D image bytes" (length data) size)))
    data))

(defun %paeth (a b c)
  (declare (type fixnum a b c))
  (let* ((p (- (+ a b) c)) (pa (abs (- p a))) (pb (abs (- p b))) (pc (abs (- p c))))
    (cond ((and (<= pa pb) (<= pa pc)) a) ((<= pb pc) b) (t c))))

(defun %unfilter (b data start rows row-bytes bpp)
  "Undo the filters of ROWS scanlines (each 1 + ROW-BYTES) at START, in place."
  (declare (type octets data) (type fixnum start rows row-bytes bpp))
  (let ((stride (1+ row-bytes)))
    (dotimes (r rows)
      (let* ((f (aref data (+ start (* r stride))))
             (cur (+ start (* r stride) 1))
             (prev (- cur stride))
             (first-row (zerop r)))
        (declare (type fixnum cur prev))
        (flet ((up (i) (if first-row 0 (aref data (+ prev i))))
               (left (i) (if (>= i bpp) (aref data (+ cur (- i bpp))) 0))
               (up-left (i) (if (or first-row (< i bpp)) 0 (aref data (+ prev (- i bpp))))))
          (declare (inline up left up-left))
          (case f
            (0)
            (1 (loop for i from bpp below row-bytes
                     do (setf (aref data (+ cur i)) (logand 255 (+ (aref data (+ cur i)) (left i))))))
            (2 (unless first-row
                 (dotimes (i row-bytes)
                   (setf (aref data (+ cur i)) (logand 255 (+ (aref data (+ cur i)) (up i)))))))
            (3 (dotimes (i row-bytes)
                 (setf (aref data (+ cur i))
                       (logand 255 (+ (aref data (+ cur i)) (ash (+ (left i) (up i)) -1))))))
            (4 (dotimes (i row-bytes)
                 (setf (aref data (+ cur i))
                       (logand 255 (+ (aref data (+ cur i)) (%paeth (left i) (up i) (up-left i)))))))
            (t (%corrupt b :png "filter type ~D" f))))))))

(defun %decode-png-pixels (b png octets ranges width height)
  "Decode the zlib stream in RANGES as a WIDTH × HEIGHT PNG image → octets in
(%PNG-OUT-FORMAT PNG), depth 8."
  (let* ((passes (%passes png width height))
         (size (loop for (nil nil nil nil pw ph) in passes sum (* ph (1+ (%row-bytes png pw)))))
         (data (%inflate-exact b octets ranges size))
         (depth (png-depth png)) (ctype (png-ctype png))
         (ch (%png-channels ctype))
         (bpp (max 1 (floor (* ch depth) 8)))
         (out-format (%png-out-format png))
         (och (img:channels out-format))
         (out (%octets (* width height och)))
         (palette (png-palette png))
         (ncolors (if palette (floor (length palette) 3) 0))
         (trns (png-trns png))
         (scale (case depth (1 255) (2 85) (4 17) (t 1)))
         (mask (1- (ash 1 (min depth 8))))
         (pos 0))
    (declare (type octets data out) (type fixnum pos))
    (loop for (x0 y0 dx dy pw ph) in passes
          for row-bytes = (%row-bytes png pw)
          do (%unfilter b data pos ph row-bytes bpp)
             (dotimes (j ph)
               (let ((rs (+ pos (* j (1+ row-bytes)) 1))
                     (y (+ y0 (* j dy))))
                 (declare (type fixnum rs))
                 (flet ((raw (k)
                          (declare (type fixnum k))
                          (case depth
                            (8 (aref data (+ rs k)))
                            (16 (%be16 data (+ rs (* 2 k))))
                            (t (let ((bit (* k depth)))
                                 (logand mask (ash (aref data (+ rs (ash bit -3)))
                                                   (- (- 8 depth (logand bit 7))))))))))
                   (flet ((v8 (raw)
                            (if (= depth 16) (round (* raw 255) 65535) (* raw scale))))
                     (dotimes (i pw)
                       (let ((o (* och (+ (* y width) x0 (* i dx))))
                             (k (* i ch)))
                         (ecase ctype
                           (0 (let ((g (raw k)))
                                (setf (aref out o) (v8 g))
                                (when trns
                                  (setf (aref out (1+ o)) (if (= g (%be16 trns 0)) 0 255)))))
                           (2 (let ((r (raw k)) (g (raw (+ k 1))) (bl (raw (+ k 2))))
                                (setf (aref out o) (v8 r) (aref out (+ o 1)) (v8 g)
                                      (aref out (+ o 2)) (v8 bl))
                                (when trns
                                  (setf (aref out (+ o 3))
                                        (if (and (= r (%be16 trns 0)) (= g (%be16 trns 2))
                                                 (= bl (%be16 trns 4)))
                                            0 255)))))
                           (3 (let ((idx (raw k)))
                                (when (< idx ncolors)
                                  (replace out palette :start1 o :start2 (* 3 idx) :end2 (* 3 (1+ idx))))
                                (when trns
                                  (setf (aref out (+ o 3))
                                        (if (< idx (length trns)) (aref trns idx) 255)))))
                           (4 (setf (aref out o) (v8 (raw k)) (aref out (1+ o)) (v8 (raw (1+ k)))))
                           (6 (dotimes (c 4) (setf (aref out (+ o c)) (v8 (raw (+ k c)))))))))))))
             (incf pos (* ph (1+ row-bytes))))
    out))

(defun %png-image (png pixels width height)
  (img:make-image :width width :height height :format (%png-out-format png) :pixels pixels
                  :gamma (png-gamma png) :icc-profile (png-icc png)))

(defun %png-probe (b octets)
  (let ((png (%parse-png b octets :header-only t)))
    (img:make-image-info :format :png :width (png-width png) :height (png-height png)
                         :pixel-format (%png-out-format png)
                         :depth (if (= 16 (png-depth png)) 16 8)
                         :animated-p (and (png-actl-frames png) (> (png-actl-frames png) 1) t)
                         :frame-count (or (png-actl-frames png) 1)
                         :icc-p (and (png-icc png) t))))

(defun %png-decode (b octets limits frames)
  (let* ((png (%parse-png b octets :verify-crc t))
         (w (png-width png)) (h (png-height png))
         (animation (and frames (png-actl-frames png)
                         (append (and (png-idat-frame png) (list (png-idat-frame png)))
                                 (png-frames png)))))
    (cond
      ((not animation)
       (img:check-dimensions w h (img:channels (%png-out-format png)) :limits limits :format :png)
       (let ((image (%png-image png (%decode-png-pixels b png octets (png-idat png) w h) w h)))
         (if frames
             (img:make-image-sequence :frames (list (%as-frame image)))
             image)))
      (t
       (let ((n (length animation)))
         (img:check-frames n :limits limits :format :png)
         (img:check-dimensions w h 4 :limits limits :format :png :frames n)
         (img:make-image-sequence
          :frames (%compose-apng b png octets animation w h)
          :loop-count (png-actl-plays png)))))))

(defun %compose-apng (b png octets frames w h)
  "Composite the APNG FRAMES on a W × H RGBA canvas (APNG spec: dispose,
then blend with straight-alpha OVER) → list of IMAGE-FRAMEs."
  (let ((canvas (%octets (* w h 4))) (out '()))
    (loop for f in frames
          for k from 0
          for fw = (fctl-width f) for fh = (fctl-height f)
          for fx = (fctl-x f) for fy = (fctl-y f)
          for dispose = (if (and (zerop k) (eq (fctl-dispose f) :previous)) :background (fctl-dispose f))
          for saved = (and (eq dispose :previous) (copy-seq canvas))
          do (unless (fctl-data f) (%corrupt b :png "frame ~D has no data" k))
             (let* ((raw (%decode-png-pixels b png octets (fctl-data f) fw fh))
                    (src (img:image-pixels
                          (img:convert-image (img:make-image :width fw :height fh
                                                             :format (%png-out-format png)
                                                             :pixels raw)
                                             :rgba))))
               (declare (type octets src))
               (dotimes (j fh)
                 (dotimes (i fw)
                   (let ((d (* 4 (+ (* (+ fy j) w) fx i))) (s (* 4 (+ (* j fw) i))))
                     (if (eq (fctl-blend f) :over)
                         (%over-pixel canvas d src s)
                         (replace canvas src :start1 d :end1 (+ d 4) :start2 s))))))
             (push (img:make-image-frame :width w :height h :format :rgba :pixels (copy-seq canvas)
                                         :delay-ms (fctl-delay-ms f)
                                         :frame-rect (list fx fy fw fh)
                                         :disposal (fctl-dispose f) :blend (fctl-blend f)
                                         :gamma (png-gamma png) :icc-profile (png-icc png))
                   out)
             (case dispose
               (:background
                (dotimes (j fh)
                  (let ((d (* 4 (+ (* (+ fy j) w) fx))))
                    (fill canvas 0 :start d :end (+ d (* 4 fw))))))
               (:previous (setf canvas saved))))
    (nreverse out)))

;;; Encoding goes through zpng (salza2 deflate, one compression level).

(defun %png-encode (b image)
  (let* ((image (%8-bit-image image b :png))
         (png (make-instance 'zpng:png
                             :width (img:image-width image) :height (img:image-height image)
                             :color-type (ecase (img:image-format image)
                                           (:gray :grayscale) (:gray-alpha :grayscale-alpha)
                                           (:rgb :truecolor) (:rgba :truecolor-alpha))
                             :image-data (img:image-pixels image))))
    (with-octet-output (s) (zpng:write-png-stream png s))))
