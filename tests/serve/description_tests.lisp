;;;; What the service says of names, functions and keywords.

(defpackage :description-tests
  (:use :cl :ves-base :ves-base/json :ves-base/patterns :checks :text-places :editor :workspace
        :writing-tests))

(in-package :description-tests)

(defun insert-above (text mark row)
  "The text with a row above the one that holds the words."
  (let ((rows (split-rows text)))
    (join-rows (loop for held in rows
                     when (contains mark held)
                       collect row
                     collect held))))

(defun test-library-is-described ()
  (with-ticker (workspace)
    (check-parts (hover-text workspace "L^og::info") "log port")
    (check-parts (hover-text workspace "Log::i^nfo") "info(message: text)" "In Log.")))

(defun test-a-call-without-a-value-is-not-described ()
  (with-ticker (workspace)
    (show-text workspace
               (insert-above (shown-text workspace)
                             "Log::info"
                             "        Log::info(\"light {count}\")"))

    (dolist (mark '("info^(\"light" "Log^::info(\"light" "\"li^ght"))
      (check-that (format nil "no word of none at ~A" mark)
                  (not (contains "none" (hover-text workspace mark)))))

    (check-that "no answer inside the text" (null (ask-at workspace "hover" "\"li^ght")))
    (check-parts (hover-text workspace "light {co^unt") "count" "u32")))

(defun test-built-in-functions-are-described ()
  (with-ticker (workspace)
    (show-text workspace
               (insert-above (shown-text workspace) "Log::info" "        _ = wrap(count, u8)"))
    (check-parts (hover-text workspace "w^rap(count") "wrap(x, T)")))

(defun test-name-left-of-an-assignment ()
  (with-ticker (workspace)
    (check-parts (hover-text workspace "c^ount = count") "var count: u32")
    (check-same "the line of the definition"
                (read-field (ask-at workspace "definition" "c^ount = count") "range" "start" "line")
                2)))

(defun test-pure-is-said-only-where-it-holds ()
  (with-ticker (workspace)
    (show-text workspace (join-texts (list (read-source "purity.ves") (shown-text workspace))))

    (loop for (mark is-pure) in '(("^now() =" nil) ("^told(n" t) ("^twice(n" t)
                                  ("Linux::^time_now" nil) ("Linux::^exit" nil))
          for words = (hover-text workspace mark)
          do (check-that (format nil "~A is described" mark) (string/= words ""))
             (check-same (format nil "~A is called pure" mark) (contains "Pure." words) is-pure))))

;;; Keywords

(defun read-spelled-keywords ()
  "The keywords of the language, from the source of the compiler."
  (let* ((source (read-text (project-path "ves/source/words.ves")))
         (words (split-words
                 (join-texts (mapcar #'second
                                     (find-matches "known_\\d+: text = \"([^\"]*)\"" source))
                             " ")))
         (last (second (find-match "last_keyword: u32 = (\\d+)" source))))
    (subseq words 0 (parse-integer last))))

(defun read-described-keywords ()
  "Those for which the service has a sentence."
  (mapcar #'second
          (find-matches "keep\\(\\s*index,\\s*\"\",\\s*\"([^\"]*)\""
                        (read-text (project-path "tools/lsp/completion/known.ves")))))

(defun test-each-keyword-has-a-sentence ()
  (check-same "keywords without a sentence"
              (set-difference (read-spelled-keywords) (read-described-keywords) :test #'string=)
              '()))

(defun test-each-keyword-stands-in-the-reference ()
  (let ((reference (read-text (project-path "docs/reference.md")))
        (words (remove-if-not (lambda (word) (match-whole "[a-z_]+" word))
                              (read-described-keywords))))
    (check-that "there are more than 48" (> (length words) 48))
    (check-same "words that are missing"
                (remove-if (lambda (word) (find-match (format nil "\\b~A\\b" word) reference))
                           words)
                '())))

(defun test-keywords-are-described ()
  (with-ticker (workspace)
    (check-parts (hover-text workspace "on e^very") "period")
    (check-parts (hover-text workspace "o^wns out") "reactor")
    (check-parts (hover-text workspace "w^hen count") "branch")
    (check-that "a word inside a text is no function"
                (not (contains "function" (hover-text workspace "\"c^ount {"))))))
