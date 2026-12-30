;;;; The comments of the C stand in the docs of the Ves.

(defpackage :comment-tests
  (:use :cl :ves-base :checks :translations))

(in-package :comment-tests)

(defun join-lines (&rest lines)
  (format nil "~{~A~%~}" lines))

(defun test-comments-stand-above-what-they-describe ()
  (translate-only "comments")

  (check-parts (read-result "src/current.ves")
               (join-lines "@module \"\"\"" "Copyright (c) 2019 Example Pumps" "")
               (join-lines "    What the supervisor thinks of the pump."
                           ""
                           "    Off: no gate signal"
                           "    Running: current above 200 mA")
               (join-lines "    sum: 16 times the mean" "    count: samples so far")
               (join-lines "    @doc \"\"\""
                           "    LSB, from the shunt amplifier"
                           "    measured at 25 °C"
                           "    \"\"\""
                           "    shunt_offset: i32 = 11 $ {")
               "    filter: Filter of the only channel."
               "    Returns milliamps. Call at 1 kHz, not from the ISR!"))

(defun test-comments-inside-a-function-keep-their-place ()
  (translate-only "comments")

  (check-parts (read-result "src/current.ves")
               (join-lines "    current.c:31: 11 LSB, not 0"
                           "    current.c:33: The first samples only"
                           "        fill the filter.")
               "    current.c:52: rotor locked"
               "      VBAT ---[ R ]---+--- pump"))

(defun test-comments-without-a-place-are-told ()
  (check-parts (translate-only "comments")
               (join-lines "2 comments left out, since the C beside each is not in the result:"
                           "  current.c:10"
                           "  current.c:46")))

(defun test-comments-change-no-answer ()
  "The result builds with every comment in it, three quotes included."
  (let ((report (outcome-output (translate (list (find-sample "comments") (place-result))))))
    (check-same "the same answers" (read-same-count report) '(2 2))
    (build-result)))
