;;;; Builds a program with deadlines, measures it in QEMU and holds the times to the bounds.

(defpackage :deadlines-judging
  (:use :cl :ves-base :ves-base/json :compiling :deadlines-writer :deadlines-text
        :deadlines-plain :deadlines-recount :deadlines-image)
  (:import-from :deadlines-text #:*cycles*)
  (:import-from :ves-base/patterns #:find-match #:find-matches)
  (:import-from :reports #:read-report)
  (:export #:bench #:make-bench #:judgement #:make-judgement #:judgement-seed #:judgement-what
           #:judgement-why #:judgement-rows #:row #:row-mark #:row-measured #:row-bound #:row-name
           #:judge-timed #:judge-plain))

(in-package :deadlines-judging)

(defparameter *board-build*
  "flash: Region = Region { start = 0x0800_0000, size = 1MiB }
sram: Region = Region { start = 0x2000_0000, size = 112KiB }

build: Project = Project {
    entry = \"src/main.ves\",
    board = FeatherF405,
    regions = [flash, sram],
    proof = Flow,
    faults = Restart { limit = 3, within = 1s, then = Exit },
}
")

(defparameter *missed-deadline* "0427"
  "The code of a deadline that the bound does not keep.")

(defstruct bench
  "Where a program is built, and how long it runs."
  compiler
  folder
  shift
  seconds)

(defstruct judgement
  "What came of one program: a word, what is behind it and the measured deadlines."
  seed
  what
  (why "")
  (rows '()))

(defstruct row
  "A deadline that was measured, with its bound in cycles."
  mark
  measured
  bound
  name)

(defun build (bench text)
  "NIL when the program is there, or else the code of the first error and the message."
  (let ((message (build-program (bench-compiler bench) (bench-folder bench) text)))
    (when message
      (let ((found (find-match "error\\[V(\\d+)\\]: (.*)" message)))
        (values (if found (second found) "?") message)))))

(defun report-build (bench)
  (read-report (bench-compiler bench) (bench-folder bench)))

(defun prepare-build (bench)
  (write-text (join-path (bench-folder bench) "build.ves") *board-build*))

(defun join-line-ends (text)
  "The text with one kind of line end."
  (let ((newline (string #\Newline)))
    (replace-text (replace-text text (coerce (list #\Return #\Newline) 'string) newline)
                  (string #\Return)
                  newline)))

(defun read-shown (printed)
  "The numbers behind each name that the program logs."
  (let ((shown (make-hash-table :test #'equal)))
    (loop for (nil name numbers) in (find-matches "(?m)^(\\w+) (\\d+(?: \\d+)?)$" printed)
          do (setf (gethash name shown) numbers))

    shown))

(defun run-board (bench)
  "What the program logs, and its exit code or the words too long."
  (let* ((words (list "qemu-system-arm" "-icount" (format nil "shift=~d,sleep=off"
                                                          (bench-shift bench))
                      "-M" "netduinoplus2" "-display" "none" "-monitor" "none" "-serial" "null"
                      "-semihosting-config" "enable=on,target=native"
                      "-kernel" (find-program (bench-folder bench))))
         (result (run-program words :seconds 60)))
    (if (outcome-timed-out result)
        (values nil "too long")
        (values (read-shown (join-line-ends (concatenate 'string
                                                         (outcome-output result)
                                                         (outcome-errors result))))
                (find-exit-code result)))))

(defun find-shown (shown name)
  (or (gethash name shown)
      (error "the program logs no ~a" name)))

(defun list-raised-timers (program)
  (loop for part in (timed-program-parts program)
        append (remove-if-not (lambda (timer) (is-raised (timer-level timer)))
                              (part-timers part))))

(defun find-places (bench report raised)
  (find-time-places (find-program (bench-folder bench)) report (length raised)))

(defun settle-places (bench program settings report raised)
  "Builds with the places until they are those of the program that prints them. Gives the
settings, or NIL and the message of a failed build."
  (let ((places (find-places bench report raised)))
    (loop repeat 2
          do (setf (settings-places settings) places)
             (multiple-value-bind (code message)
                 (build bench (print-timed-program program settings))
               (when code
                 (return-from settle-places (values nil message))))

             (setf places (find-places bench (report-build bench) raised)))

    (setf (settings-places settings) places)

    settings))

(defun read-times (shown places)
  (loop for index below (length places)
        collect (destructuring-bind (low high)
                    (split-words (find-shown shown (format nil "place~d" index)))
                  (+ (ash (parse-integer high) 32) (parse-integer low)))))

(defun find-dues (program settings raised times)
  "When each timer is due first. One above the thread keeps its own next time."
  (let* ((start (- (first times) (* (settings-rounds settings) 50000000)))
         (dues (loop for timer in (timed-program-timers program)
                     collect (cons (timer-period timer)
                                   (+ start (* (timer-period timer) 1000))))))
    (loop for timer in raised
          for time in (rest times)
          for period = (* (timer-period timer) 1000)
          for turns = (round (/ (coerce (- time start) 'double-float)
                                (coerce period 'double-float)))
          do (setf (cdr (assoc (timer-period timer) dues))
                   (- time (* (1- turns) period))))

    dues))

(defun list-rows (program shown report)
  "The deadlines that have a bound and were measured."
  (let ((asked (loop for line in (timed-program-lines program)
                     when (line-is-asked line)
                       collect (mark-of-line line))))
    (loop for mark in (list-marks program)
          for deadline across (find-json report "deadlines")
          for measured = (parse-integer (find-shown shown mark))
          for is-measured = (and (plusp measured)
                                 (or (char/= (char mark 0) #\l)
                                     (member mark asked :test #'string=)))
          when (and (nth-value 1 (find-json deadline "bound")) is-measured)
            collect (make-row :mark mark
                              :measured (floor (* measured *cycles*) 1000)
                              :bound (find-json deadline "bound")
                              :name (find-json deadline "name")))))

(defun list-limits (marks report)
  "The deadline in microseconds that the bound of each mark just keeps."
  (loop for mark in marks
        for deadline across (find-json report "deadlines")
        when (nth-value 1 (find-json deadline "bound"))
          collect (cons mark (ceiling (find-json deadline "bound") *cycles*))))

(defun is-over (rows)
  (some (lambda (row) (> (row-measured row) (row-bound row))) rows))

(defun check-limits (bench program seed settings report rows)
  "Whether the bounds pass as deadlines and one below a bound stops the build."
  (let ((marks (list-marks program)))
    (setf (settings-limits settings) (list-limits marks report))

    (multiple-value-bind (code message) (build bench (print-timed-program program settings))
      (when code
        (return-from check-limits
          (make-judgement :seed seed :what "limit" :why message :rows rows))))

    (let* ((mark (nth (mod seed (length marks)) marks))
           (limit (or (assoc mark (settings-limits settings) :test #'string=)
                      (error "the mark ~a has no bound" mark))))
      (decf (cdr limit))

      (if (equal (build bench (print-timed-program program settings)) *missed-deadline*)
          (make-judgement :seed seed :what (if (is-over rows) "over" "same") :rows rows)
          (make-judgement :seed seed
                        :what "limit"
                        :why (format nil "a deadline below the bound of ~a built" mark)
                        :rows rows)))))

(defun measure-first (bench program seed settings raised)
  "The first run, which says when the timers started. Gives the settings with their dues, or NIL
and the judgement that stops here."
  (multiple-value-bind (shown code) (run-board bench)
    (if (eql code 0)
        (let ((times (read-times shown (settings-places settings))))
          (setf (settings-dues settings) (find-dues program settings raised times))

          settings)
        (values nil (make-judgement :seed seed
                                  :what "broken"
                                  :why (format nil "the first run ended with ~a" code))))))

(defun measure-second (bench program seed settings)
  "Builds with the dues, measures, and holds the bounds as limits."
  (multiple-value-bind (code message) (build bench (print-timed-program program settings))
    (when code
      (return-from measure-second (make-judgement :seed seed :what "broken" :why message))))

  (let ((report (report-build bench)))
    (multiple-value-bind (shown code) (run-board bench)
      (if (eql code 0)
          (check-limits bench program seed settings report (list-rows program shown report))
          (make-judgement :seed seed
                        :what "broken"
                        :why (format nil "the second run ended with ~a" code))))))

(defun measure (bench program seed settings report)
  (let ((raised (list-raised-timers program)))
    (multiple-value-bind (placed message)
        (settle-places bench program settings report raised)
      (unless placed
        (return-from measure (make-judgement :seed seed :what "broken" :why message))))

    (multiple-value-bind (timed stopped) (measure-first bench program seed settings raised)
      (if timed
          (measure-second bench program seed settings)
          stopped))))

(defun judge-first-build (seed code message)
  (make-judgement :seed seed
                :what (if (string= code *missed-deadline*) "refused" "broken")
                :why message))

(defun judge-sums (seed complaints)
  "The judgement without a run: the first three of what the sums miss."
  (make-judgement :seed seed
                :what (if complaints "miscounted" "same")
                :why (join-texts (subseq complaints 0 (min 3 (length complaints))) "; ")))

(defun judge-timed (bench seed)
  (let ((program (draw-timed-program seed))
        (settings (make-settings :rounds (* (bench-seconds bench) 20))))
    (prepare-build bench)

    (multiple-value-bind (code message) (build bench (print-timed-program program settings))
      (when code
        (return-from judge-timed (judge-first-build seed code message))))

    (let* ((report (report-build bench))
           (complaints (recount-timed program report)))
      (if (or complaints (zerop (bench-seconds bench)))
          (judge-sums seed complaints)
          (measure bench program seed settings report)))))

(defun list-plain-rows (periods shown report)
  "The reactions whose bound is within one step, which the count of the timer can measure."
  (loop for period in periods
        for deadline across (find-json report "deadlines")
        for bound = (or (find-json deadline "bound")
                        (error "~a has no bound" (find-json deadline "name")))
        for mark = (format nil "t~d" period)
        when (< bound (* (first periods) *cycles*))
          collect (make-row :mark mark
                            :measured (parse-integer (find-shown shown mark))
                            :bound bound
                            :name (find-json deadline "name"))))

(defun check-plain-limits (bench program seed report rows)
  (let* ((limits (loop for period in (plain-program-periods program)
                       for deadline across (find-json report "deadlines")
                       collect (cons period
                                     (ceiling (find-json deadline "bound") *cycles*))))
         (text (print-plain-program program (bench-seconds bench) limits)))
    (multiple-value-bind (code message) (build bench text)
      (make-judgement :seed seed
                    :what (cond (code "limit")
                                ((is-over rows) "over")
                                (t "same"))
                    :why (if code message "")
                    :rows rows))))

(defun measure-plain (bench program seed report)
  (multiple-value-bind (shown code) (run-board bench)
    (if (eql code 0)
        (check-plain-limits
         bench
         program
         seed
         report
         (list-plain-rows (plain-program-periods program) shown report))
        (make-judgement :seed seed :what "broken" :why (format nil "the run ended with ~a" code)))))

(defun judge-plain (bench seed)
  (let ((program (draw-plain-program seed)))
    (prepare-build bench)

    (multiple-value-bind (code message)
        (build bench (print-plain-program program (bench-seconds bench)))
      (when code
        (return-from judge-plain (judge-first-build seed code message))))

    (let* ((report (report-build bench))
           (complaints (recount-plain (plain-program-periods program) report)))
      (if (or complaints (zerop (bench-seconds bench)))
          (judge-sums seed complaints)
          (measure-plain bench program seed report)))))
