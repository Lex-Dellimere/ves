;;;; The names that the parts of the test drivers give to a driver.

(defpackage :ves-tests
  (:use :cl :ves-base :ves-base/patterns)
  (:export #:is-chosen #:choose-names
           #:find-shell-code #:join-first-lines #:add-exit-line #:describe-diff
           #:find-target #:find-emulator #:find-processor-seconds #:read-first-words #:is-executable
           #:replace-in-file #:build-project
           #:call-simulator #:prepare-simulator
           #:kase-name #:kase-want #:kase-level #:kase-target #:kase-place #:kase-sources
           #:source-path #:read-cases #:find-source #:join-source
           #:is-linux-target #:make-case-build))
