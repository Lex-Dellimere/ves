;;;; The instructions to try for one line of a table.

(in-package :ves-assembly)

(defstruct operand
  letter
  inside
  outside)

(defun list-set-values (table spelled chance)
  "A class of register sets: some of one, two and five words, all, the lowest and the highest."
  (let ((words (make-hash-table))
        (numbers nil))
    (loop for (word . number) in (find-names table spelled)
          unless (gethash number words)
            do (setf (gethash number words) word)
               (push number numbers))

    (setf numbers (reverse numbers))

    (flet ((pick (chosen)
             (join-texts (mapcar (lambda (number) (gethash number words))
                                 (sort (copy-list (coerce chosen 'list)) #'<))
                         ", ")))
      (let* ((ordered (sort (copy-list numbers) #'<))
             (some-sets (loop for count in '(1 2 5)
                              collect (pick (choose-some chance ordered
                                                         (min count (length ordered)))))))
        (append some-sets
                (list (pick numbers)
                      (pick (list (first ordered)))
                      (pick (last ordered))))))))

(defun list-operand-values (kind setup table spelled chance)
  "What to write for one operand: values in its range and values outside it, or NIL if unknown."
  (cond ((starts-with "_" spelled)
         (list (list-set-values table spelled chance) nil))
        ((find-names table spelled)
         (let ((held (mapcar #'car (find-names table spelled))))
           (list held
                 (when (member (first held) (setup-others setup) :test #'string=)
                   (remove-if (lambda (word) (member word held :test #'string=))
                              (setup-others setup))))))
        ((and (string= kind "x86") (find-x86-places spelled chance))
         (find-x86-places spelled chance))
        ((member spelled *places* :test #'string=)
         (list (list "here_@") nil))
        (t
         (let ((found (find-candidates spelled chance)))
           (when found
             (loop for values in found
                   collect (loop for value in values
                                 collect (format nil "~A~D" (setup-mark setup) value))))))))

(defun merge-operand (operand inside outside)
  "A letter that stands twice takes the values that both classes take."
  (let ((common (remove-if-not (lambda (value) (member value inside :test #'string=))
                               (operand-inside operand))))
    (setf (operand-outside operand)
          (remove-if (lambda (value) (member value common :test #'string=))
                     (append (operand-outside operand) outside)))
    (setf (operand-inside operand) common)))

(defun list-operands (kind setup table whole chance)
  "The operands of the instruction, or :unknown."
  (let ((operands nil))
    (loop for (nil letter spelled) in (find-matches "<(\\w):([^>]*)>" whole)
          do (let ((found (list-operand-values kind setup table spelled chance))
                   (former (find letter operands :key #'operand-letter :test #'string=)))
               (unless found
                 (return-from list-operands :unknown))

               (if former
                   (merge-operand former (first found) (second found))
                   (push (make-operand :letter letter
                                       :inside (first found)
                                       :outside (second found))
                         operands))))

    (reverse operands)))

(defun draw-fill (operands chance)
  "A value for each letter, as a list of pairs."
  (loop for operand in operands
        collect (cons (operand-letter operand) (choose chance (operand-inside operand)))))

(defun sample-list (chance values count)
  (coerce (choose-some chance values count) 'list))

(defun list-edge-values (setup operand chance)
  "Every value, or of a long list of registers the ends and some."
  (let* ((most (setup-most setup))
         (inside (operand-inside operand))
         (outside (operand-outside operand))
         (is-register (member (first inside) (setup-others setup) :test #'string=))
         (ends (if (or (<= (length inside) most) (not is-register))
                   inside
                   (append (list (first inside) (first (last inside)))
                           (sample-list chance inside most))))
         (beyond (if (or (<= (length outside) most) (not is-register))
                     outside
                     (sample-list chance outside most))))
    (append ends beyond)))

(defun list-fills (setup operands chance)
  "One fill at random, and then one for each value of each letter."
  (let ((base (draw-fill operands chance)))
    (cons base
          (loop for operand in operands
                append (loop for value in (list-edge-values setup operand chance)
                             collect (let ((fill (draw-fill operands chance)))
                                       (setf (cdr (assoc (operand-letter operand) fill
                                                         :test #'string=))
                                             value)
                                       fill))))))

(defun fill-operands (whole fill)
  (let ((words (replace-matches "<(\\w):[^>]*>" whole
                                (lambda (parts)
                                  (cdr (assoc (second parts) fill :test #'string=))))))
    (loop for place = (position #\/ words)
          while place
          do (setf (char words place) #\{)
             (let ((closing (position #\/ words)))
               (when closing
                 (setf (char words closing) #\}))))

    words))

(defun trim-blanks (text)
  (string-trim '(#\Space #\Tab #\Newline #\Return) text))

(defun put-into-choice (table words chance)
  "The instruction in an IT block of its own."
  (let* ((text (trim-blanks words))
         (space (position #\Space text))
         (first-word (subseq text 0 space))
         (after (if space (subseq text (1+ space)) ""))
         (condition-word (car (choose chance (find-names table "cond")))))
    (format nil "it ~A~%        ~A~A ~A" condition-word first-word condition-word after)))

(defun write-text-of-fill (table whole fill in-choice chance)
  "The instruction with these values, or NIL if it can't stand in an IT block."
  (let ((words (fill-operands whole fill)))
    (unless (and in-choice (contains "here_@" words))
      (when in-choice
        (setf words (put-into-choice table words chance)))

      (when (contains "here_@" words)
        (setf words (format nil "here_@:~%        ~A" (trim-blanks words))))

      (trim-blanks words))))

(defun write-pattern (line in-choice)
  "The instruction of the line with its operands, or NIL if the line is not for this place."
  (let* ((left (string-left-trim "!" (first (split-text line " == "))))
         (space (position #\Space left))
         (name (subseq left 0 space))
         (rest-part (if space (subseq left (1+ space)) "")))
    (unless (ends-with (if in-choice ":out" ":in") name)
      (setf name (replace-matches ":(in|out)$" name ""))

      (unless (position #\< name)
        (setf name (nth (if (and in-choice (position #\/ name)) 1 0) (split-text name "/"))))

      (replace-matches "<(\\w)>" (format nil "~A ~A" name rest-part)
                       (lambda (parts)
                         (format nil "<~A:reg>" (second parts)))))))

(defun list-texts (kind setup table line chance &key in-choice)
  "The instructions to try for one line, or :unknown if an operand is of no known class."
  (let ((whole (write-pattern line in-choice)))
    (if (null whole)
        nil
        (let ((operands (list-operands kind setup table whole chance)))
          (cond ((eq operands :unknown) :unknown)
                ((some (lambda (operand) (null (operand-inside operand))) operands) :unknown)
                (t
                 (let ((made (loop for fill in (list-fills setup operands chance)
                                   for text = (write-text-of-fill table whole fill in-choice chance)
                                   when text
                                     collect text)))
                   (if in-choice
                       (sample-list chance made (min (length made) 12))
                       made))))))))
