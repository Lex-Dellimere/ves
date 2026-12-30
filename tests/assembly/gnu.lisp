;;;; Asks GNU as for the bytes of each instruction.

(in-package :ves-assembly)

(defun write-assembly (head cases left)
  (with-output-to-string (stream)
    (write-string head stream)

    (dolist (index left)
      (format stream "t_~D: ~A~% e_~D: nop~%"
              index
              (replace-text (spell-two-lines (aref cases index)) "@" (format nil "~D" index))
              index))

    (format stream "t_end:~%")))

(defstruct complaint
  place
  line-of-case
  kind
  said)

(defun read-complaints (errors head)
  "What GNU as said, with the case and the line of the case that it is about."
  (let ((head-lines (count #\Newline head)))
    (loop for (nil number kind said)
            in (find-matches "all\\.s:(\\d+): (Error|Warning|Info): (.*)" errors)
          collect (let ((offset (- (parse-integer number) 1 head-lines)))
                    (make-complaint :place (floor offset 3)
                                    :line-of-case (mod offset 3)
                                    :kind kind
                                    :said said)))))

(defun find-refused-places (complaints count)
  "The places of the cases that GNU as refuses. An error behind a case counts only if it stands
alone."
  (let* ((errors (remove "Error" complaints :key #'complaint-kind :test-not #'string=))
         (alone (loop for complaint in errors
                      when (< (complaint-line-of-case complaint) 2)
                        collect (complaint-place complaint)))
         (after (loop for complaint in errors
                      when (= (complaint-line-of-case complaint) 2)
                        collect (complaint-place complaint)))
         (refused (loop for complaint in errors
                        for place = (complaint-place complaint)
                        when (and (< place count) (member place alone))
                          collect place)))
    (or refused after)))

(defun assemble-once (setup folder cases left)
  "One call of GNU as. Returns its outcome and what it said."
  (write-text (join-path folder "all.s") (write-assembly (setup-head setup) cases left))

  (let ((outcome (run-tool (append (list (format nil "~Aas" (setup-tools setup)))
                                   (setup-options setup)
                                   (list "-o" "all.o" "all.s"))
                           :folder folder)))
    (values outcome (read-complaints (outcome-errors outcome) (setup-head setup)))))

(defun assemble-accepted (setup folder cases)
  "Leaves out what GNU as refuses until it takes the rest. Returns the rest and the warnings."
  (let ((left (loop for index below (length cases) collect index))
        (warned (make-hash-table)))
    (loop
      (multiple-value-bind (outcome complaints) (assemble-once setup folder cases left)
        (let ((refused (find-refused-places complaints (length left))))
          (dolist (complaint complaints)
            (when (string= (complaint-kind complaint) "Warning")
              (setf (gethash (nth (complaint-place complaint) left) warned)
                    (complaint-said complaint))))

          (when (has-succeeded outcome)
            (return (values left warned)))

          (unless refused
            (give-up "~A" (cut-text (outcome-errors outcome) 2000)))

          (setf left (loop for index in left
                           for place from 0
                           unless (member place refused)
                             collect index)))))))

(defun read-symbols (setup folder)
  "The places of the labels t_ and e_ of all.o."
  (let ((outcome (run-tool (list (format nil "~Anm" (setup-tools setup)) "all.o") :folder folder))
        (places (make-hash-table :test 'equal)))
    (loop for (nil place name) in (find-matches "(?m)^(\\w+) \\w ([te]_\\w+)$"
                                                (outcome-output outcome))
          do (setf (gethash name places)
                   (logandc2 (parse-integer place :radix 16) (setup-low-bit setup))))

    places))

(defun assemble-cases (setup folder cases)
  "The bytes GNU as writes for each case that it takes, and its warnings, as tables by index.
cases: a vector of texts."
  (make-folder folder)

  (multiple-value-bind (left warned) (assemble-accepted setup folder cases)
    (run-tool (list (format nil "~Aobjcopy" (setup-tools setup))
                    "-O" "binary" "-j" ".text" "all.o" "all.bin")
              :folder folder)

    (let ((places (read-symbols setup folder))
          (whole (read-bytes (join-path folder "all.bin")))
          (made (make-hash-table)))
      (dolist (index left)
        (setf (gethash index made)
              (subseq whole
                      (gethash (format nil "t_~D" index) places)
                      (gethash (format nil "e_~D" index) places))))

      (values made warned))))

(defun find-section-place (setup program)
  "The address and the place in the file of the first section of a program."
  (let* ((outcome (run-tool (list (format nil "~Aobjdump" (setup-tools setup)) "-h" program)))
         (found (find-match "(?m)^\\s*\\d+\\s+\\S*\\s+(\\w{8,})\\s+(\\w{8,})\\s+\\w+\\s+(\\w{8,})"
                            (outcome-output outcome))))
    (values (parse-integer (third found) :radix 16)
            (parse-integer (fourth found) :radix 16))))

(defun list-table-texts (kind setup table chance)
  "Each instruction once, from every line that a process may run and that has no label."
  (let ((seen (make-hash-table :test 'equal))
        (texts nil))
    (dolist (line (table-lines table))
      (unless (starts-with "!" line)
        (let ((made (list-texts kind setup table line chance)))
          (unless (eq made :unknown)
            (dolist (text made)
              (unless (or (position #\@ text) (gethash text seen))
                (setf (gethash text seen) t)
                (push text texts)))))))

    (reverse texts)))

(defun list-accepted (kind setup folder chance)
  "Instructions of the tables that a process may run and that GNU as takes."
  (let* ((table (read-table kind setup))
         (texts (coerce (list-table-texts kind setup table chance) 'vector))
         (made (assemble-cases setup folder texts)))
    (loop for index below (length texts)
          when (gethash index made)
            collect (aref texts index))))
