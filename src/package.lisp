(defpackage #:image-backend-lisp
  (:use #:cl)
  (:local-nicknames (#:img #:image-protocol)
                    (#:cmp #:compression-protocol))
  (:export #:lisp-image-backend))
