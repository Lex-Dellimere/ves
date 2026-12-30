;;;; What the compiler has to refuse: time that depends on a secret, and ways out undeclassified.

(defpackage :secret-refusals
  (:use :cl :ves-base :secret-projects :secret-linux :refusal-messages)
  (:export #:list-refused-cases #:judge-time-cases #:test-refused #:test-ways-out #:test-opened))

(in-package :secret-refusals)

(defparameter *opened-tests* '("== 0" "== 1" "< 1" "> 0" "< 0x8000_0000"))

(defparameter *opened-sums*
  '("key[0] ^ key[1]" "key[0] +% key[1]" "key[0] -% key[1]" "key[0] *% key[1]"
    "key[0] & key[1]" "key[0] | key[1]" "key[0] << 3" "key[0] >> 3"
    "key[0] ^ 5" "key[0] +% 1" "key[0] & 8" "key[0] & 0xFF"))

(defparameter *opened-program* "one(key: secret [u32; 2], n: u32) = u32 {
    sum = SUM
    when declassify(sum TEST) {
        true -> Linux::exit(9)
        false -> none
    }

    n +% 7
}

reactor Main {
    owns out: Stdout = stdout
    var n: u32 = 1

    on start {
        Show::unsigned(out, one([n, n +% 3], n))
        n = 2
        Linux::exit(0)
    }
}
")

(defun combine (&rest lists)
  "Every list with one item of each, the last changing fastest."
  (if lists
      (loop for item in (first lists)
            append (loop for others in (apply #'combine (rest lists))
                         collect (cons item others)))
      '(())))

(defun judge-time (compiler folder target name)
  "A program whose time depends on a secret must stop with V1102, and with no other error first."
  (let* ((built (build-source-file compiler folder target (join-path "refused" name)))
         (found (find-own-error (built-messages built))))
    (unless (and (null (built-program built))
                 found
                 (string= (message-code found) *time-code*))
      (format nil "~a is not refused on ~a: ~a"
              name target (find-first-line (built-messages built))))))

(defun list-refused-cases ()
  "Every target with every program that it has to refuse."
  (combine *target-names*
           (list-files (join-path *secrets-folder* "refused") :pattern "*.ves")))

(defun judge-time-cases (compiler cases)
  (collect-complaints (lambda (folder item)
                        (destructuring-bind (target name) item
                          (judge-time compiler folder target name)))
                      cases))

(defun test-refused (compiler)
  (judge-time-cases compiler (list-refused-cases)))

(defun read-ways (name)
  "Pairs of a name and a body. A line such as == name opens each of them."
  (loop with ways = '()
        for line in (split-lines (read-text (join-path *secrets-folder* "ways_out" name)))
        do (if (starts-with "== " line)
               (push (list (subseq line 3)) ways)
               (push line (rest (first ways))))
        finally (return (loop for (way-name . lines) in (reverse ways)
                              collect (cons way-name
                                            (string-right-trim '(#\Newline #\Space)
                                                               (join-texts (reverse lines)
                                                                           (string #\Newline))))))))

(defun judge-way (compiler folder way is-allowed)
  "Each way is the body of a function that takes a key and gives a plain number."
  (destructuring-bind (name . body) way
    (let* ((frame (read-text (join-path *secrets-folder* "ways_out" "frame.ves")))
           (built (build-source compiler folder "LinuxX86_64" (replace-text frame "BODY" body)))
           (found (find-own-error (built-messages built))))
      (cond
        ((and is-allowed found)
         (format nil "~a stops with ~a ~a" name (message-code found) (message-words found)))
        (is-allowed nil)
        ((null found) (format nil "~a is let out" name))
        ((not (names-the-secret found))
         (format nil "~a stops with ~a ~a" name (message-code found) (message-words found)))))))

(defun test-ways-out (compiler)
  "The allowed ways have to compile, which tells that the frame around all of them does."
  (collect-complaints (lambda (folder item)
                        (destructuring-bind (way is-allowed) item
                          (judge-way compiler folder way is-allowed)))
                      (append (loop for way in (read-ways "allowed.txt")
                                    collect (list way t))
                              (loop for way in (read-ways "refused.txt")
                                    collect (list way nil)))))

(defun judge-opened (compiler folder target sum test)
  "A branch on an opened test of a secret sum has to compile."
  (let* ((source (replace-text (replace-text *opened-program* "SUM" sum) "TEST" test))
         (built (build-source compiler folder target source)))
    (unless (built-program built)
      (format nil "~a, ~a ~a: ~a" target sum test (find-first-line (built-messages built))))))

(defun test-opened (compiler)
  (collect-complaints (lambda (folder item)
                        (apply #'judge-opened compiler folder item))
                      (combine *target-names* *opened-sums* *opened-tests*)))
