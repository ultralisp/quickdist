(asdf:defsystem "feature-probe"
  :depends-on ("feature-probe/core" "required-system"
               (:version "versioned-system" "1.0")
               (:feature :quickdist-test-feature "conditional-system")
               (:require "implementation-module")))

(asdf:defsystem "feature-probe/core"
  :depends-on ("subsystem-dependency"
               (:feature (:not :quickdist-test-feature)
                         (:version "conditional-versioned-system" "1.0"))))
