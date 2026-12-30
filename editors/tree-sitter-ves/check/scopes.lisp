;;;; Reads a file with a TextMate grammar and gives the scopes of each letter, as an editor would.

(defpackage :ves-editors/scopes
  (:use :cl :ves-base :ves-base/json)
  (:export #:read-grammar #:list-scopes))

(in-package :ves-editors/scopes)

(defstruct rule
  "A rule with its patterns ready to use. inner: the rules inside a span, once they are looked up."
  start end name inner-name start-groups end-groups holder inner)

(defstruct grammar
  root repository)

(defstruct level
  "A span that is open, and the names around its letters from the outermost one on."
  rule names)

(defstruct found
  "The first place of a pattern on a line, with the places of its groups."
  start end group-starts group-ends)

(defun read-groups (captures)
  "The number of each group with a name of its own, in order."
  (when captures
    (sort (loop for number being the hash-keys of captures using (hash-value capture)
                collect (cons (parse-integer number) (find-json capture "name")))
          #'<
          :key #'car)))

(defun compile-pattern (pattern)
  (and pattern (cl-ppcre:create-scanner pattern)))

(defun read-rule (holder)
  "Makes a rule of an object of the grammar file."
  (let ((match (find-json holder "match")))
    (make-rule :start (compile-pattern (or match (find-json holder "begin")))
               :end (compile-pattern (find-json holder "end"))
               :name (find-json holder "name")
               :inner-name (find-json holder "contentName")
               :start-groups (read-groups (find-json holder (if match "captures" "beginCaptures")))
               :end-groups (read-groups (find-json holder "endCaptures"))
               :holder holder)))

(defun read-repository (root)
  "The rules of each part, where one that includes another part stands as the name of that part."
  (let ((repository (make-hash-table :test 'equal)))
    (loop for name being the hash-keys of (find-json root "repository") using (hash-value part)
          do (setf (gethash name repository) (read-patterns part)))

    repository))

(defun read-patterns (holder)
  (loop for pattern across (or (find-json holder "patterns") #())
        for included = (find-json pattern "include")
        collect (if included
                    (subseq included 1)
                    (read-rule pattern))))

(defun read-grammar (path)
  (let ((root (parse-json (read-text path))))
    (make-grammar :root (make-rule :holder root)
                  :repository (read-repository root))))

(defun expand-rules (grammar rules)
  "The rules with each included part in place of its name."
  (loop for rule in rules
        append (if (stringp rule)
                   (expand-rules grammar (gethash rule (grammar-repository grammar)))
                   (list rule))))

(defun find-inner-rules (grammar rule)
  (or (rule-inner rule)
      (setf (rule-inner rule)
            (expand-rules grammar (read-patterns (rule-holder rule))))))

(defun find-pattern (scanner line place)
  "Looks from a place on, where the text before it still counts for what a pattern looks back at."
  (multiple-value-bind (start end group-starts group-ends)
      (cl-ppcre:scan scanner line :start place :real-start-pos 0)
    (when start
      (make-found :start start :end end :group-starts group-starts :group-ends group-ends))))

(defun look-up (seen scanner line place)
  "The first place of a pattern from here on. seen: keeps what was found on this line."
  (multiple-value-bind (found is-known) (gethash scanner seen)
    (if (and is-known (or (null found) (>= (found-start found) place)))
        found
        (setf (gethash scanner seen) (find-pattern scanner line place)))))

(defun choose-rule (grammar level seen line place)
  "The rule that matches first and where. The rule is NIL when the end of the open span does."
  (let* ((open-rule (level-rule level))
         (best (and (rule-end open-rule) (look-up seen (rule-end open-rule) line place)))
         (chosen nil))
    (dolist (rule (find-inner-rules grammar open-rule))
      (let ((found (look-up seen (rule-start rule) line place)))
        (when (and found (or (null best) (< (found-start found) (found-start best))))
          (setf best found)
          (setf chosen rule))))

    (values best chosen)))

(defun fill-names (given start end names)
  (fill given names :start start :end end))

(defun name-match (given found names name groups)
  "Names the letters of a match, and then those of its groups."
  (let ((around (if name (append names (list name)) names)))
    (fill-names given (found-start found) (found-end found) around)

    (loop for (number . group-name) in groups
          for start = (find-group found number #'found-start #'found-group-starts)
          for end = (find-group found number #'found-end #'found-group-ends)
          when start
            do (fill-names given start end (append around (list group-name))))))

(defun find-group (found number whole groups)
  "The place of a group, where group 0 is the whole match."
  (if (zerop number)
      (funcall whole found)
      (svref (funcall groups found) (1- number))))

(defun open-level (level rule)
  (make-level :rule rule
              :names (append (level-names level)
                             (remove nil (list (rule-name rule) (rule-inner-name rule))))))

(defun read-line-scopes (grammar line levels)
  "Gives the names of each letter of a line, and the spans that are open behind it."
  (let ((given (make-array (length line) :initial-element nil))
        (seen (make-hash-table :test 'eq))
        (place 0))
    (loop while (< place (length line))
          do (let ((level (first levels)))
               (multiple-value-bind (found rule) (choose-rule grammar level seen line place)
                 (unless found
                   (fill-names given place (length line) (level-names level))
                   (return))

                 (fill-names given place (found-start found) (level-names level))
                 (setf place (max (found-end found)
                                  (if (and rule (= (found-start found) (found-end found)))
                                      (1+ place)
                                      place)))

                 (cond ((null rule)
                        (let ((closed (level-rule level)))
                          (pop levels)
                          (name-match given found (level-names level)
                                      (rule-name closed) (rule-end-groups closed))))
                       (t
                        (name-match given found (level-names level)
                                    (rule-name rule) (rule-start-groups rule))

                        (when (rule-end rule)
                          (push (open-level level rule) levels)))))))

    (values given levels)))

(defun list-scopes (grammar text)
  "For each letter of the text the names around it, outermost first."
  (let ((levels (list (make-level :rule (grammar-root grammar) :names '())))
        (parts '()))
    (dolist (line (split-text text (string #\Newline)))
      (multiple-value-bind (given left)
          (read-line-scopes grammar (concatenate 'string line (string #\Newline)) levels)
        (setf levels left)
        (push given parts)))

    (apply #'concatenate 'vector (reverse parts))))
