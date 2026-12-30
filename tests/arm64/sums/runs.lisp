;;;; Builds and runs a part with and without lanes and judges what it prints.

(in-package :arm64-list-sums)

(defun count-vector-sums (path)
  "Counts addv and addp to one lane. Each VectorLoop ends with one of them."
  (let ((code (read-bytes path)))
    (loop for start from 0 to (- (length code) 4) by 4
          count (let ((word (loop for i below 4
                                  sum (ash (aref code (+ start i)) (* 8 i)))))
                  (or (= (logand word #xFF3FFC00) #x4E31B800)
                      (= (logand word #xFFFFFC00) #x5EF1B800))))))

(defstruct ran
  sums
  (loops 0)
  said)

(defun describe-end (outcome)
  (let* ((errors (outcome-errors outcome))
         (tail (subseq errors (max 0 (- (length errors) 300)))))
    (string-trim '(#\Space #\Newline #\Tab #\Return)
                 (format nil "ends with ~D ~A"
                         (or (outcome-code outcome) (- (outcome-signal outcome)))
                         tail))))

(defun run-built (path)
  (let* ((runner (split-words (environment-text "RUN" "qemu-aarch64")))
         (outcome (run-program (append runner (list path)) :seconds 60)))
    (if (outcome-timed-out outcome)
        (make-ran :loops (count-vector-sums path) :said "does not end in 60 seconds")
        (make-ran :sums (split-words (outcome-output outcome))
                  :loops (count-vector-sums path)
                  :said (describe-end outcome)))))

(defun run-part (folder text lanes)
  (make-folder (join-path folder "src"))
  (make-folder (join-path folder "build"))
  (copy-file (project-path "tests/programs/shared/show.ves") (join-path folder "src/show.ves"))
  (write-text (join-path folder "src/main.ves") text)
  (write-text (join-path folder "build.ves") (fill-names *settings* "LANES" lanes))

  (let ((built (run-program (list (find-compiler) folder)))
        (path (join-path folder "build/program")))
    (if (is-file path)
        (run-built path)
        (make-ran :said (format nil "NOT BUILT ~A"
                                (cut-text (format nil "~A~A"
                                                  (outcome-output built)
                                                  (outcome-errors built))
                                          1500))))))

(defun spell-key (key)
  (cond ((consp key) (format nil "(~{~A~^, ~})" (mapcar #'spell-key key)))
        ((stringp key) (format nil "'~A'" key))
        (t (format nil "~D" key))))

(defun is-part-right (part lanes folder)
  (let* ((ran (run-part folder (write-program part) lanes))
         (got (ran-sums ran))
         (wanted (part-wanted part))
         (wrong (loop for (key . want) in wanted
                      for have in got
                      unless (string= want have)
                        collect key))
         (loops (ran-loops ran))
         (least (if (zerop lanes) 0 (part-least part)))
         (is-good (and (= (length got) (length wanted))
                       got
                       (not wrong)
                       (if (zerop lanes) (= loops 0) (>= loops least))
                       (starts-with (part-ends part) (ran-said ran)))))
    (print-line "~A, lanes ~D: ~D of ~D sums, ~D wrong [~{~A~^, ~}], ~D vector loops, ~
                 wanted ~D~@[, FAIL ~A~]"
                (part-name part) lanes (length got) (length wanted) (length wrong)
                (mapcar #'spell-key (subseq wrong 0 (min 4 (length wrong))))
                loops least (unless is-good (ran-said ran)))

    is-good))

(defun count-failed-programs (parts keep)
  (loop for part in parts
        sum (loop for lanes in '(128 0)
                  count (not (is-part-right part lanes
                                            (join-path keep (format nil "~A_~D"
                                                                    (part-name part) lanes)))))))
