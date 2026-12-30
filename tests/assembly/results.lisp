;;;; Compares the bytes of Ves and of GNU as, and prints what differs.

(in-package :assembly-instructions)

(defconstant cases-of-a-build 2000)

(defstruct finding
  text
  said
  line)

(defstruct results
  (right 0)
  (refused-by-both 0)
  (wrong nil)
  (gaps nil)
  (warnings nil)
  (checked (make-hash-table :test 'equal)))

(defun judge-case (results test-case wanted made refusal warning)
  (let ((text (test-case-text test-case))
        (line (test-case-line test-case)))
    (flet ((note (said)
             (make-finding :text text :said said :line line)))
      (cond ((and (null wanted) (null made))
             (incf (results-refused-by-both results)))
            ((null wanted)
             (push (note (format nil "gives ~A and GNU as refuses it" (spell-hex made)))
                   (results-wrong results)))
            ((null made)
             (push (note refusal) (results-gaps results)))
            ((not (equalp wanted made))
             (push (note (format nil "gives ~A wanted ~A" (spell-hex made) (spell-hex wanted)))
                   (results-wrong results)))
            (t
             (incf (results-right results))
             (setf (gethash line (results-checked results)) t)

             (when warning
               (push (note warning) (results-warnings results))))))))

(defun compare-group (results setup scratch cases is-for-chip)
  "cases: those that run on one target."
  (let ((target (if is-for-chip (setup-chip setup) (setup-process setup)))
        (texts (map 'vector #'test-case-text cases)))
    (multiple-value-bind (wanted warned) (assemble-cases setup scratch texts)
      (loop for start from 0 below (length cases) by cases-of-a-build
            for chunk = (subseq cases start (min (length cases) (+ start cases-of-a-build)))
            do (multiple-value-bind (made refused)
                   (build-ours setup scratch chunk target is-for-chip)
                 (loop for test-case in chunk
                       for place from 0
                       for index = (+ start place)
                       do (judge-case results
                                      test-case
                                      (gethash index wanted)
                                      (gethash place made)
                                      (gethash place refused)
                                      (gethash index warned))))))))

(defun compare-cases (setup scratch cases)
  (let ((results (make-results)))
    (dolist (is-for-chip '(nil t))
      (let ((chosen (remove-if-not (lambda (test-case)
                                     (eq (test-case-is-for-chip test-case) is-for-chip))
                                   cases)))
        (when chosen
          (compare-group results setup scratch chosen is-for-chip))))

    (setf (results-wrong results) (reverse (results-wrong results)))
    (setf (results-gaps results) (reverse (results-gaps results)))
    (setf (results-warnings results) (reverse (results-warnings results)))

    results))

(defun print-findings (title findings shown)
  "The findings of each line of a table together, with so many examples."
  (dolist (line (remove-duplicates (mapcar #'finding-line findings) :test #'string= :from-end t))
    (let ((examples (remove line findings :key #'finding-line :test-not #'string=)))
      (format t "~A: ~D of ~A~%" title (length examples) line)

      (loop for finding in examples
            repeat shown
            do (format t "    ~44A ~A~%"
                       (shorten-spaces (finding-text finding))
                       (finding-said finding))))))

(defun print-results (results)
  (let ((shown (parse-integer (environment-text "SHOWN" "3"))))
    (print-findings "WRONG" (results-wrong results) shown)

    (when (environment-text "GAPS")
      (print-findings "gap" (results-gaps results) shown)
      (print-findings "GNU as warns" (results-warnings results) shown))))

(defun print-summary (kind table only without results)
  (let* ((lines (table-lines table))
         (checked (results-checked results))
         (chosen (remove-if-not (lambda (line) (contains only line)) lines)))
    (format t "~A: ~D instructions are equal from ~D of ~D lines, ~D are refused by both, ~
               ~D wrong, ~D gaps, ~D with a warning of GNU as~%"
            kind
            (results-right results)
            (hash-table-count checked)
            (length lines)
            (results-refused-by-both results)
            (length (results-wrong results))
            (length (results-gaps results))
            (length (results-warnings results)))

    (format t "lines with a place or only inside an IT block: ~D; lines never equal: ~D~%"
            (length without)
            (count-if (lambda (line)
                        (not (or (gethash line checked)
                                 (member line without :test #'string=))))
                      chosen))

    (when (environment-text "UNSEEN")
      (format t "~{~A~^~%~}~%"
              (remove-if (lambda (line) (gethash line checked)) chosen)))))
