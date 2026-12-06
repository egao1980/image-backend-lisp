(in-package #:image-backend-lisp)

;;; GIF decoding: our own block walk first (sizes, frame count, NETSCAPE
;;; loop count; checked against the limits before skippy allocates), then
;;; skippy for LZW, then our compositor (straight alpha, browser disposal:
;;; restore-background clears to transparent).

(defun %gif-scan (b octets)
  "→ width height frames loop-count, where FRAMES is a list of (w h)."
  (let ((n (length octets)) (pos 13) (frames '()) (loop-count nil))
    (labels ((need (k) (when (> (+ pos k) n) (%truncated b :gif)))
             (byte* () (need 1) (prog1 (aref octets pos) (incf pos)))
             (skip-blocks ()
               (loop for size = (byte*) until (zerop size) do (need size) (incf pos size))))
      (unless (and (>= n 13) (= (aref octets 0) 71) (= (aref octets 1) 73) (= (aref octets 2) 70))
        (%corrupt b :gif "not a GIF signature"))
      (let ((w (%le16 octets 6)) (h (%le16 octets 8)) (flags (aref octets 10)))
        (when (logbitp 7 flags) (need (* 3 (ash 1 (1+ (logand flags 7))))) (incf pos (* 3 (ash 1 (1+ (logand flags 7))))))
        (loop
          (case (byte*)
            (#x21 (let ((label (byte*)))
                    (if (and (= label #xff) (progn (need 1) (= (aref octets pos) 11)))
                        (progn
                          (need 12)
                          (let ((netscape (every #'= (map 'vector #'char-code "NETSCAPE2.0")
                                                 (subseq octets (1+ pos) (+ pos 12)))))
                            (incf pos 12)
                            (when (and netscape (progn (need 1) (= (aref octets pos) 3)))
                              (need 4)
                              (when (= (aref octets (1+ pos)) 1)
                                (setf loop-count (%le16 octets (+ pos 2)))))
                            (skip-blocks)))
                        (skip-blocks))))
            (#x2c (need 9)
                  (let ((fw (%le16 octets (+ pos 4))) (fh (%le16 octets (+ pos 6)))
                        (fflags (aref octets (+ pos 8))))
                    (incf pos 9)
                    (when (logbitp 7 fflags)
                      (let ((k (* 3 (ash 1 (1+ (logand fflags 7)))))) (need k) (incf pos k)))
                    (byte*)                       ; LZW minimum code size
                    (skip-blocks)
                    (push (list fw fh) frames)))
            (#x3b (return))
            (t (%corrupt b :gif "unknown block at ~D" (1- pos)))))
        (when (or (zerop w) (zerop h)) (%corrupt b :gif "screen size ~D×~D" w h))
        (unless frames (%corrupt b :gif "no image"))
        (values w h (nreverse frames) loop-count)))))

(defun %gif-probe (b octets)
  (multiple-value-bind (w h frames) (%gif-scan b octets)
    (img:make-image-info :format :gif :width w :height h :pixel-format :rgba :depth 8
                         :animated-p (> (length frames) 1) :frame-count (length frames))))

(defun %gif-decode (b octets limits all-frames)
  (multiple-value-bind (w h frames loop-count) (%gif-scan b octets)
    (let ((count (if all-frames (length frames) 1)))
      (img:check-frames count :limits limits :format :gif)
      (img:check-dimensions w h 4 :limits limits :format :gif :frames count)
      ;; skippy allocates each frame at its own size, whatever the screen.
      (loop for (fw fh) in frames do (img:check-dimensions fw fh 1 :limits limits :format :gif)))
    (let* ((stream (with-decode-errors (b :gif)
                     (let ((skippy:*default-delay-time* 0))
                       (skippy:read-data-stream (%input-stream octets)))))
           (images (skippy:images stream))
           (global (skippy:color-table stream))
           (canvas (%octets (* w h 4)))
           (out '()))
      (when (zerop (length images)) (%corrupt b :gif "no image"))
      (with-decode-errors (b :gif)
        (loop for image across images
              for k from 0
              while (or all-frames (zerop k))
              do (let* ((table (or (skippy:color-table image) global
                                   (%corrupt b :gif "frame ~D has no colour table" k)))
                        (ncolors (skippy:color-table-size table))
                        (fw (skippy:width image)) (fh (skippy:height image))
                        (fx (skippy:left-position image)) (fy (skippy:top-position image))
                        (data (skippy:image-data image))
                        (transparent (skippy:transparency-index image))
                        (disposal (skippy:disposal-method image))
                        (saved (and (eq disposal :restore-previous) (copy-seq canvas))))
                   (dotimes (j fh)
                     (let ((y (+ fy j)))
                       (when (< y h)
                         (dotimes (i fw)
                           (let ((x (+ fx i)) (idx (aref data (+ (* j fw) i))))
                             (when (and (< x w) (not (eql idx transparent)) (< idx ncolors))
                               (multiple-value-bind (r g bl) (skippy:color-rgb (skippy:color-table-entry table idx))
                                 (let ((d (* 4 (+ (* y w) x))))
                                   (setf (aref canvas d) r (aref canvas (+ d 1)) g
                                         (aref canvas (+ d 2)) bl (aref canvas (+ d 3)) 255)))))))))
                   (push (img:make-image-frame :width w :height h :format :rgba :pixels (copy-seq canvas)
                                               :delay-ms (* 10 (skippy:delay-time image))
                                               :frame-rect (list fx fy fw fh)
                                               :disposal (case disposal
                                                           (:restore-background :background)
                                                           (:restore-previous :previous)
                                                           (t :none))
                                               :blend :over)
                         out)
                   (case disposal
                     (:restore-background
                      (when (< fx w)
                        (loop for y from fy below (min h (+ fy fh))
                              do (fill canvas 0 :start (* 4 (+ (* y w) fx))
                                                :end (* 4 (+ (* y w) (min w (+ fx fw))))))))
                     (:restore-previous (setf canvas saved))))))
      (setf out (nreverse out))
      (if all-frames
          (img:make-image-sequence :frames out :loop-count loop-count)
          (let ((f (first out)))
            (img:make-image :width w :height h :format :rgba :pixels (img:image-pixels f)))))))
