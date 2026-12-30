;;;; Demands one valid JSON object from ves report --json, for good projects and for broken ones.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base-texts")
(ves-loader:load-parts "../running/checks" "small_projects")

(defpackage :report-json
  (:use :cl :ves-base :ves-base/patterns :ves-base/json :checks :small-projects))

(in-package :report-json)

(defparameter *error-keys* '("code" "file" "line" "message" "notes" "help"))

(defparameter *build* (read-source "build_linux.ves"))
(defparameter *build-feather* (read-source "build_feather.ves"))
(defparameter *wheel* (read-source "wheel.ves"))
(defparameter *light* (read-source "light.ves"))

;;; Projects

(defun make-content (parts)
  "The bytes of texts and of numbers that stand for one byte."
  (apply #'concatenate
         '(vector (unsigned-byte 8))
         (loop for part in parts
               collect (if (stringp part) (encode-text part) (list part)))))

(defstruct project
  "The code is the exit code that the report has to give."
  name
  (build *build*)
  main
  (code 1))

(defun make-broken (name &rest parts)
  "The parts of the first line stand before a good program."
  (make-project :name name
                :main (make-content (append parts (list (string #\Newline) *good-main*)))))

(defun write-thirty-errors ()
  (format nil "~{x~D: u8 = nope~:*~D~^~%~}" (loop for index below 30 collect index)))

(defparameter *projects*
  (list (make-project :name "good" :main *good-main* :code 0)
        (make-project :name "warning"
                      :main (format nil "largest(one: T, two: T) = T -> max([one, two])~%~%~A"
                                    *good-main*)
                      :code 0)
        (make-broken "unknown name" "x: u8 = nope")
        (make-broken "range with notes and help" "low(value: u16) = u8 -> value")
        (make-broken "quotes and a backslash" "x: u8 = \"a\\\\ \\\" b\"")
        (make-broken "letters outside ASCII" "x: u8 = \"Größe → 7\"")
        (make-broken "a letter in a name" "größe: u8 = 3")
        (make-broken "broken UTF-8"
                     "x: u8 = \"" #xFF #xC3 " " #xE2 #x82 " " #xED #xA0 #x80 " " #xF4 #x90 #x80
                     #x80 "\"")
        (make-broken "control bytes" "x: u8 = \"" #x01 #x07 #x09 "b\"")
        (make-project :name "build file"
                      :build (replace-once *build* "LinuxX86_64" "Nonsense")
                      :main *good-main*)
        (make-project :name "no project" :build "" :main *good-main*)
        (make-broken "thirty errors" (write-thirty-errors))))

;;; Answers

(defun ask (folder &rest words)
  "The outputs are bytes."
  (run-ves (cons "report" words) :folder folder :form :bytes :seconds 60))

(defun read-answer (outcome)
  "The object of the output, which has to be whole UTF-8."
  (parse-json (sb-ext:octets-to-string (outcome-output outcome) :external-format :utf-8)))

(defun list-keys (object)
  (loop for key being the hash-keys of object
        collect key))

(defun check-error-form (held)
  (check-same "the keys of an error" (list-keys held) *error-keys*)
  (check-that "the line is a whole number" (integerp (gethash "line" held)))

  (loop for name in '("notes" "help")
        do (loop for line across (gethash name held)
                 do (check-that (format nil "the line ~S is text alone" line)
                                (not (or (string= line "") (starts-with "help: " line)))))))

(defun read-printed-errors (printed)
  "The code, message, file and line of each error in the text form."
  (loop for (nil code message file line)
          in (find-matches "(?m)^error\\[(V\\d+)\\]: (.*)\\nat (.*):(\\d+)$" printed)
        collect (list code message file (parse-integer line))))

(defun is-plain (text)
  (every (lambda (character) (< (char-code character) 128)) text))

(defun check-same-error (printed held)
  (destructuring-bind (code message file line) printed
    (check-same "the code, file and line of an error"
                (list (gethash "code" held) (gethash "file" held) (gethash "line" held))
                (list code file line))

    (when (is-plain message)
      (check-same "the message of an error" (gethash "message" held) message))))

(defun check-errors (answer printed)
  (check-same "the keys of the answer" (list-keys answer) '("errors"))

  (let ((errors (coerce (gethash "errors" answer) 'list)))
    (check-that "there are errors" errors)
    (mapc #'check-error-form errors)
    (check-same "the count of errors" (length errors) (length printed))
    (mapc #'check-same-error printed errors)))

(defun check-figures (answer)
  (check-that "the figures are there" (nth-value 1 (gethash "code" answer)))
  (check-that "there are no errors" (not (nth-value 1 (gethash "errors" answer)))))

(defun check-project (project)
  (with-work-folder (folder)
    (write-project folder (project-build project) (project-main project))

    (let* ((outcome (ask folder "--json"))
           (answer (read-answer outcome)))
      (check-same "the exit code" (outcome-code outcome) (project-code project))

      (if (zerop (project-code project))
          (check-figures answer)
          (check-errors answer
                        (read-printed-errors (decode-text (outcome-errors outcome)))))))

  nil)

;;; Boards

(defstruct board-case
  build
  main
  words
  target
  clock
  pins)

(defun find-line (text words)
  "The number of the line that holds the words."
  (1+ (position-if (lambda (line) (contains words line)) (split-lines text))))

(defparameter *wheel-pins*
  (list (make-json-object "name" "pb6" "mode" "device" "device" "pwm4" "owner" "Wheel.motor"
                          "owner_line" (find-line *wheel* "owns motor") "line" 7)
        (make-json-object "name" "pc3" "mode" "input" "edges" "falling" "owner" "Wheel.button"
                          "owner_line" (find-line *wheel* "owns button") "line" 2)))

(defparameter *feather-light*
  (list (make-json-object "name" "pc1" "mode" "output" "level" "low" "owner" "Light.led"
                          "owner_line" (find-line *light* "owns led") "line" 12)))

(defparameter *pico-light*
  (list (make-json-object "name" "gp25" "number" 25 "mode" "output" "level" "low"
                          "owner" "Light.led" "owner_line" (find-line *light* "owns led")
                          "line" 13)))

(defparameter *board-cases*
  (list (make-board-case :build *build* :main *good-main* :target "LinuxX86_64")
        (make-board-case :build *build-feather* :main *wheel* :target "FeatherF405"
                         :clock 16000000 :pins *wheel-pins*)
        (make-board-case :build *build-feather* :main *light* :words '("--board" "FeatherF405")
                         :target "FeatherF405" :clock 16000000 :pins *feather-light*)
        (make-board-case :build *build-feather* :main *light* :words '("--board" "Pico2")
                         :target "Pico2" :clock 150000000 :pins *pico-light*)))

(defun read-pins (answer)
  "The pins by name, without the file that each stands in. Each owner stands in the project."
  (let ((pins (coerce (read-field answer "pins") 'list)))
    (dolist (pin pins)
      (check-same "the file of an owner" (gethash "owner_file" pin) "src/main.ves")
      (remhash "owner_file" pin)
      (remhash "file" pin))

    (sort pins #'string< :key (lambda (pin) (gethash "name" pin)))))

(defun check-board (case)
  (with-work-folder (folder)
    (write-project folder (board-case-build case) (board-case-main case))

    (let ((answer (read-answer (apply #'ask folder "--json" (board-case-words case)))))
      (check-same "the target" (read-field answer "target") (board-case-target case))
      (check-same "the clock" (find-json answer "clock") (board-case-clock case))
      (check-same "the pins" (read-pins answer) (board-case-pins case))))

  nil)

;;; The contacts of a board as they lie on it

(defparameter *rover* (read-source "rover.ves"))

(defun list-contacts (answer)
  "Side, position, print and pin of each contact, in the order of the answer."
  (loop for contact across (read-field answer "header")
        collect (list (read-field contact "side")
                      (read-field contact "position")
                      (read-field contact "print")
                      (find-json contact "pin"))))

(defun ask-contacts (board &rest names-and-texts)
  (with-work-folder (folder)
    (write-project folder *build-feather* *light*)

    (loop for (name text) on names-and-texts by #'cddr
          do (write-text (join-path folder name) text))

    (list-contacts (read-answer (ask folder "--json" "--board" board)))))

(defun check-pico-contacts ()
  (let ((contacts (ask-contacts "Pico2")))
    (check-same "how many" (length contacts) 40)
    (check-same "contact 1" (first contacts) '("left" 1 "GP0" "gp0"))
    (check-same "contact 3" (third contacts) '("left" 3 "GND" nil))
    (check-same "contact 20" (nth 19 contacts) '("left" 20 "GP15" "gp15"))
    (check-same "contact 40" (nth 20 contacts) '("right" 1 "VBUS" nil))
    (check-same "contact 21" (nth 39 contacts) '("right" 20 "GP16" "gp16"))
    (check-same "the pins"
                (sort (loop for pin in (mapcar #'fourth contacts)
                            when pin
                              collect (parse-integer pin :start 2))
                      #'<)
                (append (loop for number to 22 collect number) '(26 27 28)))))

(defun check-contacts-of-an-own-board ()
  (check-same "the contacts"
              (ask-contacts "Rover" "src/boards/rover.ves" *rover*)
              '(("left" 1 "TX" "gp0") ("left" 2 "RX" "gp1") ("left" 3 "GND" nil)
                ("right" 1 "3V3" nil) ("right" 2 "GP22" "gp22") ("right" 3 "LED" "gp25"))))

(defun check-board-without-contacts ()
  (check-same "the contacts" (ask-contacts "FeatherF405") '()))

;;; Other answers

(defun has-joined-code (function)
  "Says whether a function has figures and no code of its own."
  (and (not (read-field function "in_image"))
       (eql-to-true (read-field function "bytes" "value"))
       (eql-to-true (read-field function "cycles" "value"))))

(defun eql-to-true (value)
  "Zero, null and false stand for nothing."
  (not (member value '(0 nil null))))

(defun check-joined-functions ()
  "The line of each function that the build put into others, and those that hold it."
  (with-work-folder (folder)
    (write-project folder *build-feather* *wheel*)

    (let ((functions (read-field (read-answer (ask folder "--json")) "functions")))
      (check-same "the functions inside others"
                  (loop for function across functions
                        when (has-joined-code function)
                          collect (list (read-field function "name")
                                        (read-field function "line")
                                        (sort (coerce (read-field function "inside") 'list)
                                              #'string<)))
                  '(("Wheel on start" 14 ("the schedule"))
                    ("share_of" 23 ("Wheel on interrupt pressed" "the schedule"))))))

  nil)

(defun check-missing-folder ()
  (with-work-folder (folder)
    (let ((outcome (ask folder "no such \"folder\"" "--json")))
      (check-same "the exit code" (outcome-code outcome) 1)
      (check-same "the file of the error"
                  (read-field (read-answer outcome) "errors" 0 "file")
                  "no such \"folder\"")))

  nil)

(defun check-word-behind-an-option ()
  "A folder stands before the options, so one behind them is an error."
  (with-work-folder (folder)
    (write-project folder *build* *good-main*)

    (let ((outcome (ask folder "--json" "/no/such/folder")))
      (check-same "the exit code" (outcome-code outcome) 1)
      (check-same "the size of the output" (length (outcome-output outcome)) 0)))

  nil)

(defun check-kept-program ()
  "A report leaves the program of the last build as it is."
  (with-work-folder (folder)
    (write-project folder *build* *good-main*)
    (write-files folder "build/program" "the last build")
    (ask folder "--json")

    (check-same "the program" (read-text (find-built-program folder)) "the last build"))

  nil)

(defun check-text-form ()
  "The text form prints no figures for a broken project."
  (with-work-folder (folder)
    (write-project folder *build-feather* (format nil "x: u8 = nope~%"))
    (check-same "the size of the output" (length (outcome-output (ask folder))) 0))

  nil)

(defun list-checks ()
  "Pairs of a name and a function."
  (append (loop for project in *projects*
                collect (let ((project project))
                          (cons (project-name project) (lambda () (check-project project)))))
          (loop for case in *board-cases*
                collect (let ((case case))
                          (cons (format nil "~A~{ ~A~}" (board-case-target case)
                                        (board-case-words case))
                                (lambda () (check-board case)))))
          '(("the contacts of the Pico 2" . check-pico-contacts)
            ("the contacts of an own board" . check-contacts-of-an-own-board)
            ("a board without contacts" . check-board-without-contacts)
            ("functions inside others" . check-joined-functions)
            ("a folder that is not there" . check-missing-folder)
            ("a word behind an option" . check-word-behind-an-option)
            ("the program of the last build" . check-kept-program)
            ("the text form of a broken project" . check-text-form))))

(defun main ()
  (report-tally (check-all (lambda (check) (funcall (cdr check))) (list-checks) :name #'car)
                "answers of report --json are right"))

(run-driver #'main :about "Tests ves report --json. VES names the compiler.")
