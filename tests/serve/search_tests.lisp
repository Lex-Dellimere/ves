;;;; The search for names: the calls that are built in, the page that shows them, and descriptions.

(defpackage :search-tests
  (:use :cl :ves-base :ves-base/json :checks :editor :workspace :stopped-checks))

(in-package :search-tests)

(defparameter *page* "explanations/calls.txt")

(defparameter *names-of-the-examples*
  "work: Stack = Stack::carve(ram, 64KiB)

measure() = none -> Log::info(\"measured\")

add_bytes(bytes: untrusted [u8; ..16]) = usize -> length(bytes)

connect Main.speeds -> Reader.speeds

reactor Reader {
    input speeds: u32

    on input speeds(speed) {
        Log::info(\"{speed}\")
    }
}

reactor Main {
    owns core: Core = main_core
    owns memory: Region = ram
    output speeds: u32
    var numbers: [u32; 4] = [4, 1, 3, 2]
    var readings: Bounded<u32, 8> = Bounded()

    on start {
        others: [u32; 4] = [1, 2, 3, 4]
        speed: u32 = length(numbers) as u32
        place = ref numbers[0]
        address = place
        is_match: secret bool = speed == 60
"
  "What stands behind the names in the examples of the page.")

(defun search-names (workspace query)
  (coerce (request (workspace-editor workspace)
                   "workspace/symbol"
                   (make-json-object "query" query))
          'list))

(defun name-found (symbol)
  "The name behind its owner, such as Log::info."
  (let ((owner (read-field symbol "containerName"))
        (name (read-field symbol "name")))
    (if (string= owner "")
        name
        (format nil "~A::~A" owner name))))

(defun is-built-in (symbol)
  (ends-with *page* (read-field symbol "location" "uri")))

(defun list-page-lines ()
  (coerce (uiop:read-file-lines (project-path *page*)) 'vector))

(defun name-value (example)
  "The name that an example gives to its value, or NIL."
  (let ((end (position-if-not (lambda (letter) (or (alpha-char-p letter) (char= letter #\_)))
                              example)))
    (when (or (eql (search " = " example) end) (eql (search ": " example) end))
      (subseq example 0 end))))

(defun list-examples ()
  "The third line of each call, without those that stand outside a function. Each value is read."
  (let ((lines (list-page-lines)))
    (loop for number from 14 below (length lines) by 4
          for line = (string-trim " " (aref lines number))
          when (search "readings" line)
            append '("Bounded::clear(readings)" "Bounded::append(readings, 1)")
          unless (search "Stack::carve" line)
            collect line
            and when (name-value line)
                  collect (format nil "_ = ~A" (name-value line)))))

(defun write-program-of-examples ()
  "The local names of an example end with it, so each stands in a reaction of its own block."
  (format nil "~A~{        ~A~%~}    }~%}~%"
          *names-of-the-examples*
          (list-examples)))

(defun test-built-in-calls-are-found-by-name ()
  (with-halves (workspace)
    (open-and-rest workspace)
    (check-same "the first for Log::info"
                (name-found (first (search-names workspace "Log::info")))
                "Log::info")
    (check-same "the first three for Log"
                (mapcar #'name-found (subseq (search-names workspace "Log") 0 3))
                '("Log::info" "Log::warn" "Log::error"))))

(defun test-a-word-of-a-description-leads-to-the-call ()
  (with-halves (workspace)
    (open-and-rest workspace)
    (let ((names (mapcar #'name-found (search-names workspace "print"))))
      (check-that "Log::info stands among the first ten"
                  (find "Log::info" (subseq names 0 (min 10 (length names))) :test #'string=)))))

(defun test-a-module-comes-first-for-its-name ()
  (with-halves (workspace)
    (open-and-rest workspace)
    (check-same "the first for Linux"
                (read-field (first (search-names workspace "linux")) "name")
                "Linux")))

(defun test-each-call-leads-to-its-line-of-the-page ()
  (with-halves (workspace)
    (open-and-rest workspace)
    (let ((lines (list-page-lines))
          (calls (remove-if-not #'is-built-in (search-names workspace ""))))
      (check-same "the lines of the page" (length lines) (+ 12 (* 4 (length calls))))

      (dolist (call calls)
        (let ((line (read-field call "location" "range" "start" "line")))
          (check-that (format nil "~A stands on line ~D" (name-found call) line)
                      (starts-with (format nil "~A(" (name-found call)) (aref lines line))))))))

(defun test-each-example-of-the-page-builds ()
  (with-workspace (workspace (make-files "build.ves" (read-source "build.ves")
                                         *main* (write-program-of-examples)))
    (check-same "what the build refuses" (list-refusals workspace) '())))
