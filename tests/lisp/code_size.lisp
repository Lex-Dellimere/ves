;;;; Lets the test drivers build every program with code = Small: CODE=Small in front of the driver.

(defpackage :code-size
  (:use :cl :ves-base)
  (:export #:add-code-size #:is-too-exact))

(in-package :code-size)

(defparameter *opening* "Project = Project {")

(defparameter *exact-boards*
  '("deadline_beside_a_log" "feather_limit_at_its_own_clock" "lines_after_a_fault"
    "pico2_halt_samples" "pico2_whole_lines" "pico_behind_an_old_hub"
    "refused_watchdog_period_too_long" "refused_watchdog_reactor_too_slow"
    "refused_watchdog_unknown_reactor" "shared_lines" "stuck_bus" "whole_lines")
  "They expect the times of fast code, or a line of build.ves that the setting moves.")

(defun is-small ()
  (string= (environment-text "CODE" "Fast") "Small"))

(defun is-too-exact (name)
  (and (is-small)
       (member name *exact-boards* :test #'string=)))

(defun wants-small-code (text)
  (and (is-small)
       (contains *opening* text)
       (not (contains " code = " text))))

(defun add-code-size (text)
  "The text of a build.ves, with the setting when the driver asks for it."
  (if (wants-small-code text)
      (replace-text text *opening* (format nil "~a~%    code = Small," *opening*))
      text))
