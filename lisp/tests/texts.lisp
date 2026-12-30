;;;; Checks of texts and of reading the messages of the compiler.

(in-package :ves-base-tests)

(define-check "texts are cut into pieces and joined"
  (demand-equal '("a" "" "b" "") (split-text "a,,b," ","))
  (demand-equal '("") (split-text "" ","))
  (demand-equal '("one" "" "two") (split-lines (format nil "one~%~%two~%")))
  (demand-equal '("one" "two") (split-lines (format nil "one~%two")))
  (demand-equal nil (split-lines ""))
  (demand-equal '("a" "b" "c") (split-words (format nil "  a ~C b~%c " #\Tab)))
  (demand-equal nil (split-words " "))
  (demand-equal "a, b" (join-texts '("a" "b") ", ")))

(define-check "texts are searched"
  (demand (starts-with "ab" "abc") "abc starts with ab")
  (demand (not (starts-with "abc" "ab")) "ab does not start with abc")
  (demand (ends-with "bc" "abc") "abc ends with bc")
  (demand (not (ends-with "abc" "bc")) "bc does not end with abc")
  (demand (contains "b" "abc") "abc contains b")
  (demand-equal 2 (count-places "aa" "aaaa a"))
  (demand-equal "x-x-a" (replace-text "aabaaba" "aab" "x-"))
  (demand-equal "abc" (cut-text "abcdef" 3))
  (demand-equal "ab" (cut-text "ab" 3))
  (demand-equal "a.b" (cut-ending ".ves" "a.b.ves")))

(define-check "a text is replaced at one place only"
  (demand-equal "a+c" (replace-once "abc" "b" "+"))
  (demand-fault "stands at 2 places" (lambda () (replace-once "abcb" "b" "+")))
  (demand-fault "stands at 0 places" (lambda () (replace-once "ac" "b" "+"))))

(define-check "the first difference of two texts"
  (demand-equal nil (describe-difference "a" "a"))
  (demand-equal "line 2 is \"x\", wanted \"b\""
                (describe-difference (format nil "a~%b~%c") (format nil "a~%x~%c")))
  (demand (describe-difference (format nil "a~%") "a") "a missing end of the line is a difference")
  (demand (describe-difference "a" (format nil "a~%b")) "another line is a difference"))

(define-check "the messages of the compiler"
  (let ((messages (read-messages (format nil "Built.~%error[V0101]: # is no: letter~%~
                                              at src/main.ves:1~%    # x~%warning[V0903]: old~%"))))
    (demand-equal '(("error" "V0101" "# is no: letter" "src/main.ves:1")
                    ("warning" "V0903" "old" nil))
                  (loop for message in messages
                        collect (list (message-kind message) (message-code message)
                                      (message-words message) (message-place message))))))

(define-check "the reference names all that the base offers"
  (let ((reference (read-text (project-path "lisp/reference.md"))))
    (do-external-symbols (name :ves-base)
      (demand (contains (format nil "`(~(~A~)" name) reference)
              (format nil "reference.md names ~(~A~)" name)))))

(define-check "the example of the README runs"
  (with-work-folder (work)
    (let* ((parts (split-text (read-text (project-path "lisp/README.md")) "```"))
           (example (replace-once (cut-ending (string #\Newline)
                                              (subseq (second parts) (length "lisp")))
                                  "\"../../lisp/load.lisp\""
                                  (format nil "~S" (project-path "lisp/load.lisp"))))
           (driver (write-text (join-path work "run.lisp") example)))
      (demand-equal (format nil "5 of 5 greetings are right~%")
                    (outcome-output (run-program (list-driver-words driver "--count" "5")))))))
