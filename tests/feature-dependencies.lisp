(defpackage #:quickdist-tests
  (:use #:cl)
  (:export #:test-feature-dependencies))
(in-package #:quickdist-tests)

(defun test-feature-dependencies ()
  (let ((fixture (asdf:system-relative-pathname
                  "quickdist" "tests/feature-probe/")))
    (dolist (features (list (remove :quickdist-test-feature *features*)
                            (adjoin :quickdist-test-feature *features*)))
      (let* ((*features* features)
             (*print-pretty* nil)
             (quickdist::*external-dependencies* (make-hash-table :test 'equal))
             (rows (mapcar (lambda (system)
                             (string-right-trim '(#\Newline) (princ-to-string system)))
                           (asdf/session:with-asdf-session (:override t :override-cache t :override-forcing t)
                             (quickdist:make-systems-info fixture)))))
        (assert (equal (sort rows #'string<)
                       '("feature-probe feature-probe feature-probe feature-probe/core required-system versioned-system"
                         "feature-probe feature-probe feature-probe/core subsystem-dependency")))))))
