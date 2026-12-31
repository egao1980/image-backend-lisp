;;; cl-jpeg compiles its codec at (safety 0). Untrusted JPEGs must not run
;;; unchecked code, so on SBCL its files compile under a safety floor of 1,
;;; into their own fasl directory (a cached safety-0 build is never reused).
#+sbcl
(progn
  (defparameter cl-user::*image-backend-lisp-safe-systems* '("cl-jpeg"))
  (defun cl-user::%image-backend-lisp-safe-p (c)
    (member (asdf:primary-system-name (asdf:component-system c))
            cl-user::*image-backend-lisp-safe-systems* :test #'string=))
  ;; ASDF's around-compile hook: cl-repo's own PERFORM :AROUND methods stay.
  (defmethod asdf::around-compile-hook :around ((c asdf:cl-source-file))
    (let ((next (call-next-method)))
      (if (cl-user::%image-backend-lisp-safe-p c)
          (lambda (thunk)
            (let ((sb-c::*policy-min* sb-c::*policy-min*)
                  (sb-c::*policy-max* sb-c::*policy-max*))
              (sb-ext:restrict-compiler-policy 'safety 1)
              (if next (uiop:call-around-hook next thunk) (funcall thunk))))
          next)))
  (defmethod asdf:output-files :around ((o asdf:compile-op) (c asdf:cl-source-file))
    (if (cl-user::%image-backend-lisp-safe-p c)
        (values (mapcar (lambda (p)
                          (merge-pathnames
                           (make-pathname :directory '(:relative "safety-1"))
                           p))
                        (call-next-method))
                t)
        (call-next-method))))

(defsystem "image-backend-lisp"
  :version "0.2.0"
  :description "Pure Common Lisp image-protocol backend: own PNG/APNG, BMP, ICO and ICNS codecs, cl-jpeg, skippy, zpng"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "image-protocol" "0.5.0")
               (:version "compression-protocol" "0.8.0")
               (:version "compression-backend-chipz" "0.4.0")
               ;; 0.8.3: a stream read stops at the end of damaged zlib data
               (:version "chipz" "0.8.3")
               "salza2" "flexi-streams" "zpng" "cl-jpeg" "skippy")
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "util")
               (:file "png")
               (:file "bmp")
               (:file "jpeg")
               (:file "gif")
               (:file "icon")
               (:file "backend"))
  :in-order-to ((test-op (test-op "image-backend-lisp/tests"))))

(defsystem "image-backend-lisp/tests"
  :depends-on ("image-backend-lisp" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "fixture-test")
               (:file "hostile-test")
               (:file "encode-test")
               (:file "icon-test")
               (:file "icon-tools-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
