;;;; The parameters that the service shows while a call is typed.

(defpackage :call-help-tests
  (:use :cl :ves-base :ves-base/json :ves-base/patterns :checks :text-places :editor :workspace
        :offers :writing-tests))

(in-package :call-help-tests)

(defun ask-help (workspace words)
  "The help behind words that stand alone on a line of the reaction."
  (let* ((text (shown-text workspace))
         (line (count-lines text (search "Log::info" text)))
         (row (format nil "        ~A" words)))
    (show-text workspace (insert-row text line row))

    (prog1 (ask-file workspace
                     "textDocument/signatureHelp"
                     :more (list "position" (make-position line (length row))))
      (show-text workspace text))))

(defun sum-up (help)
  "The parameters and the number of the one at the place, or nothing."
  (and help
       (cons (read-field help "activeParameter")
             (read-fields (read-field help "signatures" 0 "parameters") "label"))))

(defparameter *built-in-calls*
  '(("x = clamp(5" 0 "x" "T")
    ("x = clamp(5, " 1 "x" "T")
    ("x = wrap(count, " 1 "x" "T")
    ("x = bits(" 0 "x" "T")
    ("x = min(" 0 "list")
    ("x = max([1, 2" 0 "list")
    ("x = length(" 0 "list")
    ("x = validate(" 0 "value")
    ("each(1..3, " 1 "list" "function")
    ("x = map(1..3, (turn) -> turn" 1 "list" "function")
    ("x = min([clamp(count, " 1 "x" "T")
    ("send(out, " 1 "port" "value")
    ("Bounded::append(list, " 1 "change list: Bounded<T, n>" "item: T")
    ("Memory::read_at(ram, 4, " 2 "region: Region" "address: usize" "index: usize")
    ("CPU::on_stack(" 0 "core: Core" "stack: Stack" "function")
    ("Log::info(" 0 "message: text"))
  "Words in a reaction, the number of the parameter at their end, and all parameters.")

(defun check-help (workspace rows)
  (check-each (lambda (row)
                (check-same "the parameters"
                            (sum-up (ask-help workspace (first row)))
                            (rest row)))
              rows))

(defun test-built-in-calls-show-their-parameters ()
  (with-ticker (workspace)
    (check-help workspace *built-in-calls*)))

(defun list-known-calls ()
  "The owner, name and signature of each built-in name that takes a list of arguments."
  (loop for (nil owner name signature)
          in (find-matches "keep\\(\\s*index,\\s*\"(\\w*)\",\\s*\"(\\w+)\",\\s*\"([^\"]*)\""
                           (read-text (project-path "tools/lsp/completion/known.ves")))
        when (starts-with (format nil "~A(" name) signature)
          collect (list (if (string= owner "") name (format nil "~A::~A" owner name))
                        signature)))

(defun test-every-built-in-call-has-help ()
  (let ((calls (list-known-calls)))
    (check-that "the table of built-in names is read" (>= (length calls) (length *built-in-calls*)))

    (with-ticker (workspace)
      (check-each (lambda (call)
                    (let ((help (ask-help workspace (format nil "x = ~A(" (first call)))))
                      (check-same "the label"
                                  (and help (read-field help "signatures" 0 "label"))
                                  (second call))
                      (check-that "it has parameters" (rest (sum-up help)))))
                  calls))))

(defun test-help-stays-inside-a-text ()
  (with-ticker (workspace)
    (check-help workspace
                '(("Log::info(\"sta" 0 "message: text")
                  ("Log::info(\"a (b, c" 0 "message: text")
                  ("Log::info(\"at {clamp(count, " 1 "x" "T")))))

(defun test-no-help-outside-of-a-call ()
  (with-ticker (workspace)
    (check-each (lambda (words) (check-same "the help" (sum-up (ask-help workspace words)) nil))
                '("x = clamp" "x = clamp(5, u8)" "x = (count" "when (count, ")
                :name #'identity)))

(defun test-help-has-the-text-of-the-name ()
  (with-ticker (workspace)
    (let ((signature (read-field (ask-help workspace "x = clamp(") "signatures" 0)))
      (check-same "the label" (read-field signature "label") "clamp(x, T)")
      (check-same "the text"
                  (read-field signature "documentation")
                  "Limits x to the range of T."))))

(defun test-offers-have-the-text-of-a-function ()
  (with-ticker (workspace)
    (let* ((text (shown-text workspace))
           (line (count-lines text (search "Log::info" text)))
           (offers (ask-offers-on-line workspace line "        x = Linux::exi"))
           (offer (find "exit" offers :key (lambda (item) (read-field item "label"))
                                      :test #'string=)))
      (check-that "exit is offered" offer)
      (check-that "with its text" (plusp (length (read-field offer "documentation")))))))
