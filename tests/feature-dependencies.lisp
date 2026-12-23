(defpackage #:quickdist-tests
  (:use #:cl)
  (:export #:test-feature-dependencies))
(in-package #:quickdist-tests)

(defun test-feature-dependencies ()
  (let ((fixture (asdf:system-relative-pathname "quickdist" "tests/feature-probe.asd.in")))
    (uiop:with-temporary-file (:pathname marker)
      (let* ((root (uiop:subpathname (uiop:pathname-directory-pathname marker)
                                     (format nil "~A-fixtures/" (pathname-name marker))))
             (project (uiop:subpathname root "feature-probe/"))
             (asd-file (uiop:subpathname project "feature-probe.asd")))
        (unwind-protect
             (progn
               (ensure-directories-exist asd-file)
               (uiop:copy-file fixture asd-file)
               (dolist (features (list (remove :quickdist-test-feature *features*)
                                       (adjoin :quickdist-test-feature *features*)))
                 (let* ((*features* features)
                        (*print-pretty* nil)
                        (quickdist::*external-dependencies* (make-hash-table :test 'equal))
                        (systems (asdf/session:with-asdf-session
                                     (:override t :override-cache t :override-forcing t)
                                   (quickdist:make-systems-info project)))
                        (rows (mapcar (lambda (system)
                                        (string-right-trim '(#\Newline) (princ-to-string system)))
                                      systems)))
                   (assert (equal (sort rows #'string<)
                                  (list (concatenate 'string
                                                     "feature-probe feature-probe feature-probe"
                                                     " feature-probe/core required-system versioned-system")
                                        "feature-probe feature-probe feature-probe/core subsystem-dependency"))))))
          (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))))
