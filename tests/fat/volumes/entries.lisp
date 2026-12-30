;;;; The names in a folder, short and long. A problem is a list of its kind and where it is.

(in-package :card-tests)

(defstruct entry
  name
  short
  size
  cluster
  is-folder)

(defun add-up-short (short)
  "Gives the sum by which the parts of a long name know their short one."
  (reduce (lambda (total letter)
            (logand #xFF (+ (ash (logand total 1) 7) (ash total -1) letter)))
          short
          :initial-value 0))

(defun show-letters (letters is-small)
  (let ((text (string-right-trim " " (map 'string #'code-char letters))))
    (if is-small (string-downcase text) text)))

(defun show-short (record)
  "Gives a short name as people read it. Bits 3 and 4 of byte 12 ask for small letters."
  (let ((stem (show-letters (subseq record 0 8) (logbitp 3 (aref record 12))))
        (ending (show-letters (subseq record 8 11) (logbitp 4 (aref record 12)))))
    (if (string= ending "") stem (join-text stem "." ending))))

(defun read-units (part)
  "Gives the 13 units of a part of a long name."
  (loop for (first count) in '((1 5) (14 6) (28 2))
        append (loop for i below count
                     collect (read-number part (+ first (* 2 i)) 2))))

(defun decode-units (units)
  "Turns UTF-16 into a text."
  (with-output-to-string (text)
    (loop while units
          for unit = (pop units)
          do (write-char
              (code-char
               (if (and units (<= #xD800 unit #xDBFF))
                   (+ #x10000 (* 1024 (- unit #xD800)) (- (pop units) #xDC00))
                   unit))
              text))))

(defun is-in-order (parts)
  (and (logbitp 6 (aref (first parts) 0))
       (loop for part in parts
             for order downfrom (length parts)
             always (= (logand (aref part 0) #x3F) order))))

(defun belongs-to-short (parts short)
  (loop with sum = (add-up-short short)
        for part in parts
        always (and (= (aref part 13) sum) (= (aref part 11) #x0F))))

(defun join-parts (parts short)
  "Gives the long name in front of a short one or NIL, and a problem or NIL."
  (cond ((null parts) (values nil nil))
        ((not (and (is-in-order parts) (belongs-to-short parts short)))
         (values nil (list "wrong long name" short)))
        (t (let* ((units (loop for part in (reverse parts) append (read-units part)))
                  (end (or (position 0 units) (length units)))
                  (rest (nthcdr (1+ end) units)))
             (values (decode-units (subseq units 0 end))
                     (unless (every (lambda (unit) (= unit #xFFFF)) rest)
                       (list "wrong end of a long name" short)))))))

(defun find-record-kind (record)
  (cond ((zerop (aref record 0)) :end)
        ((= (aref record 0) #xE5) :free)
        ((= (logand (aref record 11) #x3F) #x0F) :part)
        ((or (= (aref record 0) #x2E) (logbitp 3 (aref record 11))) :label)
        (t :held)))

(defun make-held-entry (record name)
  (make-entry :name (or name (show-short record))
              :short (subseq record 0 11)
              :size (read-number record 28 4)
              :cluster (logior (ash (read-number record 20 2) 16) (read-number record 26 2))
              :is-folder (logbitp 4 (aref record 11))))

(defun read-entries (folder)
  "Gives the names of a folder up to its end, and the problems among them."
  (let ((entries '())
        (problems '())
        (parts '()))
    (loop for place below (length folder) by 32
          for record = (subseq folder place (+ place 32))
          for kind = (find-record-kind record)
          until (eq kind :end)
          do (when (and parts (eq kind :free))
               (push (list "part of a name without a file" record) problems))

             (when (eq kind :held)
               (multiple-value-bind (name problem)
                   (join-parts (reverse parts) (subseq record 0 11))
                 (push (make-held-entry record name) entries)

                 (when problem
                   (push problem problems))))

             (if (eq kind :part)
                 (push record parts)
                 (setf parts '())))

    (values (reverse entries) (reverse problems))))
