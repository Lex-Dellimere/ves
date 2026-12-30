;;;; The numbers that guards and claims speak about, what they are compared with and the tests.

(in-package :proofs-claims)

(defun is-word-letter (letter)
  (or (alphanumericp letter)
      (char= letter #\_)))

(defun list-name-words (text)
  "The words of a text that start with a lower case letter and end in a digit."
  (loop with end = (length text)
        for start = (position-if #'is-word-letter text)
          then (position-if #'is-word-letter text :start after)
        while start
        for after = (or (position-if-not #'is-word-letter text :start start) end)
        when (and (char<= #\a (char text start) #\z)
                  (digit-char-p (char text (1- after))))
          collect (subseq text start after)))

(defun is-seen (hunt spoken)
  "Whether all that the number reads is still in sight."
  (let ((scope (writer-scope (hunt-writer hunt))))
    (every (lambda (name)
             (some (lambda (held)
                     (and (not (scope-name-is-hidden held))
                          (string= (scope-name-text held) name)))
                   scope))
           (spoken-uses spoken))))

(defun note-place (hunt node &optional (held (find-held node)))
  "Speaks about a number that is a place, so that later claims may pick it."
  (when held
    (let ((scope (writer-scope (hunt-writer hunt)))
          (uses (cons (scope-name-text held) (list-name-words (node-text node nil)))))
      (add-item (make-spoken :node node
                             :uses (remove-if-not (lambda (name)
                                                    (find name
                                                          scope
                                                          :key #'scope-name-text
                                                          :test #'string=))
                                                  uses))
                (hunt-focus hunt)))))

(defun copy-place (node)
  "The same number again, which nothing may write to."
  (let ((operation (node-operation node)))
    (make-node (node-parts node)
               (if (eq operation 'work-read-place) 'work-read-copy operation)
               (node-operands node)
               :kind (node-kind node)
               :low (node-low node)
               :high (node-high node)
               :role :place)))

(defun choose-number (hunt &key (depth 1) (is-signed t))
  "A number place, most often one that a guard has just spoken about, or NIL."
  (let ((writer (hunt-writer hunt))
        (usable (remove-if-not (lambda (spoken)
                                 (is-seen hunt spoken))
                               (hunt-focus hunt))))
    (if (and (plusp (length usable)) (is-likely writer 0.75d0))
        (copy-place (spoken-node (pick writer (last-items usable 4))))
        (choose-place writer
                      (lambda (kind)
                        (and (is-number-kind kind)
                             (or is-signed (>= (kind-low kind) 0))))
                      depth))))

(defun write-length-of (hunt listed)
  (make-node (list "length(" listed ")")
             'work-length
             (list listed)
             :kind (writer-usize (hunt-writer hunt))
             :low 0
             :high (kind-count (node-kind listed))))

(defun write-pool-literal (hunt node)
  (let* ((writer (hunt-writer hunt))
         (value (pick writer *pool*)))
    (when (and (< (node-low node) 0) (is-likely writer 0.3d0))
      (setf value (- value)))

    (write-literal writer value)))

(defun choose-other-limit (hunt node)
  (let ((writer (hunt-writer hunt))
        (other (choose-number hunt)))
    (cond
      ((or (not other) (string= (node-text other nil) (node-text node nil)))
       (write-literal writer (pick writer *pool*)))
      (t (note-place hunt other)
         other))))

(defun choose-limit (hunt node)
  "Something to compare a number with: a small literal, another number or a length."
  (let* ((writer (hunt-writer hunt))
         (roll (draw-roll writer)))
    (if (< roll 0.6d0)
        (write-pool-literal hunt node)
        (or (when (< roll 0.75d0)
              (let ((listed (choose-place writer #'is-list-kind 0)))
                (when listed
                  (write-length-of hunt listed))))
            (choose-other-limit hunt node)))))

(defun write-shifted (node amount)
  (make-node (list node (format nil " ~:[-~;+~] ~d" (> amount 0) (abs amount)))
             'work-add
             (list node amount)
             :low (+ (node-low node) amount)
             :high (+ (node-high node) amount)))

(defun move-number (hunt node)
  "The number itself, or a little more or less."
  (let ((writer (hunt-writer hunt)))
    (if (is-likely writer 0.65d0)
        node
        (let ((amount (pick writer '(1 1 2 3))))
          (write-shifted node (if (is-likely writer 0.6d0) amount (- amount)))))))

(defparameter *comparisons*
  '(("<" . <) ("<=" . <=) (">" . >) (">=" . >=) ("==" . =) ("!=" . /=)))

(defparameter *opposites*
  '(("<" . ">=") ("<=" . ">") (">" . "<=") (">=" . "<") ("==" . "!=") ("!=" . "==")))

(defun find-sign-work (sign)
  (cdr (assoc sign *comparisons* :test #'string=)))

(defun write-comparison (side sign limit)
  (make-node (list side (format nil " ~a " sign) limit)
             'work-compare
             (list (find-sign-work sign) side limit)
             :kind *bool-kind*))

(defun write-joined-test (hunt holds more)
  "The test joined with one on another number, and the same turned round."
  (let* ((writer (hunt-writer hunt))
         (limit (write-literal writer (pick writer *pool*)))
         (other (make-node (list more " < " limit)
                           'work-compare
                           (list '< more limit)
                           :kind *bool-kind*)))
    (note-place hunt more)

    (let ((both (make-node (list "(" holds ") and (" other ")")
                           'work-and
                           (list holds other)
                           :kind *bool-kind*)))
      (values both
              (make-node (list "not ((" holds ") and (" other "))")
                         'work-not
                         (list both)
                         :kind *bool-kind*)))))

(defun write-test (hunt node)
  "A condition on a number, and the same condition turned round."
  (let* ((writer (hunt-writer hunt))
         (limit (choose-limit hunt node))
         (side (move-number hunt node)))
    (unless (fits-word (node-low side) (node-high side))
      (setf side node))

    (let* ((sign (pick writer '("<" "<" "<=" ">" ">=" "==" "!=")))
           (holds (write-comparison side sign limit))
           (fails (write-comparison side
                                    (cdr (assoc sign *opposites* :test #'string=))
                                    limit))
           (more (when (is-likely writer 0.2d0)
                   (choose-number hunt))))
      (if more
          (write-joined-test hunt holds more)
          (values holds fails)))))
