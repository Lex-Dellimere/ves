;;;; Random words joined from bytes of a list, with writes between the reads, against a model.

(defpackage :joined-bytes
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :steps)
  (:export #:*targets* #:write-program))

(in-package :joined-bytes)

(defparameter *targets*
  #("LinuxX86_64" "LinuxThumb" "LinuxArm64" "LinuxThumb" "LinuxX86_64" "LinuxRISCV32"
    "LinuxArm64" "LinuxRISCV64"))

(defparameter *function-count* 4)

(defparameter *calls-of-each* 4)

(defparameter *data-size* 32)

(defparameter *most-start* 8)

(defparameter *word-types* '("u16" "u32" "u32" "u64" "u64"))

(defstruct place
  "A byte of the list, at a fixed offset or so far behind the parameter at."
  is-moving
  offset)

(defstruct writer
  source
  (statements '())
  (name-count 0)
  (bytes '())
  (words '()))

(defstruct part
  "A byte with the place that it takes in a word, 0 for the lowest."
  expression
  position)

(defun make-name (writer start)
  (format nil "~a~d" start (incf (writer-name-count writer))))

(defun add-statement (writer line work)
  (push (make-statement :lines (list line) :work work) (writer-statements writer)))

(defun keep-value (writer start type expression)
  "Declares a name of the type that holds what the expression gives."
  (let* ((name (make-name writer start))
         (value (make-value :name name :type type)))
    (add-statement writer
                   (format nil "~a: ~a = ~a" name type (expression-text expression))
                   (lambda (state)
                     (setf (gethash name state) (work-out expression state))))

    value))

(defun find-most-offset (is-moving)
  (if is-moving
      (- *data-size* 1 *most-start*)
      (1- *data-size*)))

(defun draw-place (source)
  (let ((is-moving (is-chosen source 0.6d0)))
    (make-place :is-moving is-moving
                :offset (draw-below source (1+ (find-most-offset is-moving))))))

(defun move-place (place distance)
  "The place so many bytes on, or the nearest one that the list has."
  (let* ((is-moving (place-is-moving place))
         (offset (+ (place-offset place) distance)))
    (make-place :is-moving is-moving
                :offset (max 0 (min offset (find-most-offset is-moving))))))

(defun print-place (place)
  (format nil "data[~:[~;at + ~]~d]" (place-is-moving place) (place-offset place)))

(defun find-index (place state)
  (+ (place-offset place) (if (place-is-moving place) (gethash "at" state) 0)))

(defun read-place (place)
  (make-expression :text (print-place place)
                   :work (lambda (state)
                           (aref (gethash "data" state) (find-index place state)))))

(defun load-byte (writer)
  (let* ((place (draw-place (writer-source writer)))
         (value (keep-value writer "byte" "u8" (read-place place))))
    (push (cons place value) (writer-bytes writer))))

(defun choose-word (writer)
  "A word that stands already, or a fixed one when there is none."
  (let ((words (writer-words writer)))
    (if words
        (choose (writer-source writer) words)
        (make-value :name "key" :type "u64"))))

(defun store-byte (writer)
  "Writes one byte of a word into the list, often beside a byte that was read before."
  (let* ((source (writer-source writer))
         (known-place (car (first (writer-bytes writer))))
         (place (if (and known-place (is-chosen source 0.6d0))
                    (move-place known-place (draw-range source -1 3))
                    (draw-place source)))
         (number (cast-value (choose-word writer) "u8")))
    (add-statement writer
                   (format nil "~a = ~a" (print-place place) (expression-text number))
                   (lambda (state)
                     (setf (aref (gethash "data" state) (find-index place state))
                           (work-out number state))))))

(defun widen (expression type)
  "The expression in a type that holds all of its values."
  (make-expression :text (format nil "(~a as ~a)" (expression-text expression) type)
                   :work (expression-work expression)))

(defun raise-part (part type)
  "The byte of a part, moved to its place in a word of the type."
  (let ((byte (widen (part-expression part) type))
        (distance (* 8 (part-position part))))
    (if (zerop distance)
        byte
        (make-expression :text (format nil "(~a << ~d)" (expression-text byte) distance)
                         :work (lambda (state)
                                 (cut-number (ash (work-out byte state) distance) type))))))

(defun join-expressions (sign one two type)
  (make-expression :text (format nil "(~a ~a ~a)" (expression-text one) sign (expression-text two))
                   :work (lambda (state)
                           (calculate sign (work-out one state) (work-out two state) type))))

(defun draw-sign (source)
  (choose-one-of source "|" "|" "|" "^" "+%"))

(defun join-in-tree (source expressions type)
  "Joins all expressions two by two, in any grouping."
  (loop while (rest expressions)
        do (let* ((index (draw-below source (1- (length expressions))))
                  (joined (join-expressions (draw-sign source)
                                            (nth index expressions)
                                            (nth (1+ index) expressions)
                                            type)))
             (setf expressions (append (subseq expressions 0 index)
                                       (list joined)
                                       (nthcdr (+ index 2) expressions)))))

  (first expressions))

(defun join-by-shifts (source parts type)
  "Moves what is joined so far up by a byte and adds the next one, from the highest part down."
  (let ((bytes (mapcar #'part-expression (sort (copy-list parts) #'> :key #'part-position))))
    (loop with joined = (widen (first bytes) type)
          for byte in (rest bytes)
          for moved = (raise-part (make-part :expression joined :position 1) type)
          do (setf joined (join-expressions (draw-sign source) moved (widen byte type) type))
          finally (return joined))))

(defun mask-byte (expression mask)
  (make-expression :text (format nil "(~a & ~d)" (expression-text expression) mask)
                   :work (lambda (state) (logand (work-out expression state) mask))))

(defun change-part (source parts size)
  "Breaks the order of the bytes in one place."
  (let* ((index (draw-below source (length parts)))
         (part (nth index parts))
         (others (append (subseq parts 0 index) (nthcdr (1+ index) parts)))
         (expression (part-expression part)))
    (ecase (draw-below source 4)
      (0 (or others parts))
      (1 (cons (make-part :expression expression :position (draw-below source size)) others))
      (2 (cons (make-part :expression (mask-byte expression 127) :position (part-position part))
               others))
      (3 (cons (make-part :expression expression :position (draw-below source size)) parts)))))

(defun join-parts (writer parts size type)
  "A word out of its bytes. One of four has a byte that is out of its place, missing or cut."
  (let* ((source (writer-source writer))
         (changed-parts (if (is-chosen source 0.25d0) (change-part source parts size) parts))
         (expression (if (is-chosen source 0.25d0)
                         (join-by-shifts source changed-parts type)
                         (join-in-tree source
                                       (loop for part in (shuffle source changed-parts)
                                             collect (raise-part part type))
                                       type))))
    (push (keep-value writer "word" type expression) (writer-words writer))))

(defun draw-size (source type)
  "How many bytes a word gets. Most words are filled."
  (let ((whole-size (floor (find-width type) 8)))
    (if (is-chosen source 0.7d0)
        whole-size
        (draw-range source 2 (1+ whole-size)))))

(defun find-byte (writer place)
  "The place in the list, or a name that got its byte before and may be older than the last write."
  (let ((known (find place (writer-bytes writer) :key #'car :test #'equalp)))
    (if (and known (is-chosen (writer-source writer) 0.6d0))
        (read-value (cdr known))
        (read-place place))))

(defun join-neighbours (writer)
  "A word out of bytes that stand side by side in the list, with the low or the high one first."
  (let* ((source (writer-source writer))
         (type (choose source *word-types*))
         (size (draw-size source type))
         (known-place (car (first (writer-bytes writer))))
         (start (if (and known-place (is-chosen source 0.5d0)) known-place (draw-place source)))
         (first-place (move-place (move-place start (1- size)) (- 1 size)))
         (goes-up (is-chosen source 0.5d0))
         (parts (loop for i below size
                      for place = (move-place first-place i)
                      collect (make-part :expression (find-byte writer place)
                                         :position (if goes-up i (- size 1 i))))))
    (join-parts writer parts size type)))

(defun take-byte (word position)
  "One byte of an expression, as a mask or a cast cuts it out."
  (let ((distance (* 8 position)))
    (make-expression :text (format nil "((~a >> ~d) & 255)" (expression-text word) distance)
                     :work (lambda (state)
                             (ldb (byte 8 distance) (work-out word state))))))

(defun turn-word (writer)
  "A word out of the bytes of another one, most of them in the opposite order."
  (let* ((source (writer-source writer))
         (type (choose source *word-types*))
         (word (cast-value (choose-word writer) type))
         (size (draw-size source type))
         (goes-down (is-chosen source 0.8d0))
         (parts (loop for i below size
                      collect (make-part :expression (take-byte word i)
                                         :position (if goes-down (- size 1 i) i)))))
    (join-parts writer parts size type)))

(defun cut-word (writer)
  "Moves or masks a word by whole bytes, behind a cast that may drop its high bits."
  (let* ((source (writer-source writer))
         (type (choose source *word-types*))
         (word (cast-value (choose-word writer) type))
         (distance (* 8 (draw-below source (floor (find-width type) 8))))
         (mask (choose-one-of source 255 65535 65280 16711935 (find-most type)))
         (expression (make-expression
                      :text (format nil "((~a >> ~d) & ~d)"
                                    (expression-text word)
                                    distance
                                    (min mask (find-most type)))
                      :work (lambda (state)
                              (logand (ash (work-out word state) (- distance))
                                      (min mask (find-most type)))))))
    (push (keep-value writer "word" type expression) (writer-words writer))))

(defun pair-words (writer)
  "One word above another."
  (let* ((type (choose-one-of (writer-source writer) "u32" "u64" "u64"))
         (half-type (if (string= type "u64") "u32" "u16"))
         (half-width (find-width half-type))
         (low (widen (cast-value (choose-word writer) half-type) type))
         (high (widen (cast-value (choose-word writer) half-type) type))
         (raised (make-expression :text (format nil "(~a << ~d)" (expression-text high) half-width)
                                  :work (lambda (state)
                                          (ash (work-out high state) half-width))))
         (sign (draw-sign (writer-source writer))))
    (push (keep-value writer "word" type (join-expressions sign raised low type))
          (writer-words writer))))

(defun join-past-the-end (writer)
  "Bytes that leave a narrow word at its top, and a byte above them once the word is widened."
  (let* ((source (writer-source writer))
         (is-long (is-chosen source 0.5d0))
         (narrow-type (if is-long "u32" "u16"))
         (wide-type (if is-long "u64" "u32"))
         (size (floor (find-width wide-type) 8))
         (first-place (move-place (move-place (draw-place source) (1- size)) (- 1 size)))
         (parts (loop for i below size
                      collect (make-part :expression (read-place (move-place first-place i))
                                         :position i)))
         (narrow-word (join-by-shifts source (butlast parts) narrow-type))
         (top-byte (raise-part (first (last parts)) wide-type)))
    (push (keep-value writer
                      "word"
                      wide-type
                      (join-expressions (draw-sign source)
                                        (widen narrow-word wide-type)
                                        top-byte
                                        wide-type))
          (writer-words writer))))

(defparameter *makers*
  '((load-byte . 26) (store-byte . 14) (join-neighbours . 32) (turn-word . 14) (cut-word . 8)
    (pair-words . 6) (join-past-the-end . 8)))

(defstruct joined-function
  name
  statements
  values)

(defun write-function (source name)
  (let ((writer (make-writer :source source)))
    (loop repeat (choose-one-of source 6 12 24)
          do (funcall (choose-weighted source *makers*) writer))

    (make-joined-function :name name
                          :statements (reverse (writer-statements writer))
                          :values (append (mapcar #'cdr (writer-bytes writer))
                                          (writer-words writer)))))

(defun print-function (function)
  (let ((totals (loop for value in (joined-function-values function)
                      collect (format nil "total = (total *% 31) +% wrap(~a, u64)"
                                      (value-name value)))))
    (format nil "~a(change data: [u8; ~d], at: Start, key: u64) = u64 {~%~a~%}~%~%"
            (joined-function-name function)
            *data-size*
            (indent-lines (append (list-lines (joined-function-statements function))
                                  (list "var total: u64 = key" "_ = at" "_ = data[0]")
                                  totals
                                  (list "total"))
                          1))))

(defun run-function (function data start key)
  "What the function gives. It leaves its writes in the data."
  (let ((state (make-hash-table :test #'equal)))
    (setf (gethash "data" state) data)
    (setf (gethash "at" state) start)
    (setf (gethash "key" state) key)
    (run-statements (joined-function-statements function) state)

    (loop with total = key
          for value in (joined-function-values function)
          do (setf total (cut-number (+ (* total 31) (read-name state (value-name value))) "u64"))
          finally (return total))))

(defstruct joined-call
  function
  start
  key)

(defun draw-calls (source functions)
  (loop for function in functions
        append (loop repeat *calls-of-each*
                     collect (make-joined-call :function function
                                               :start (draw-below source (1+ *most-start*))
                                               :key (draw-bits source 64)))))

(defun print-call (call index)
  (list (format nil "start~d: Start = min([wrap(z +% ~d, usize), ~d])"
                index (joined-call-start call) *most-start*)
        (format nil "made~d = ~a(data, start~d, z +% ~d)"
                index (joined-function-name (joined-call-function call)) index
                (joined-call-key call))
        (format nil "Log::info(\"~d {made~d}\")" index index)))

(defun print-text (functions calls data)
  (let ((lines (append (list "z: u64 = Atomic::read(zero)"
                             (format nil "var data: [u8; ~d] = map(first_data, (item) -> ~
                                          item +% wrap(z, u8))"
                                     *data-size*))
                       (loop for call in calls
                             for index from 0
                             append (print-call call index))
                       (list "sum = reduce(data, 7 as u64, (held, item) -> (held *% 31) +% item)"
                             "Log::info(\"data {sum}\")"))))
    (format nil "zero: atomic u32 = 0~%~%type Start: usize ? 0..~d~%~%~
                 first_data: [u8; ~d] = [~{~d~^, ~}]~%~%~{~a~}~a"
            *most-start*
            *data-size*
            (coerce data 'list)
            (mapcar #'print-function functions)
            (print-reactor lines))))

(defun add-up-data (data)
  (reduce (lambda (held item) (cut-number (+ (* held 31) item) "u64")) data :initial-value 7))

(defun list-wanted-lines (calls data)
  (append (loop for call in calls
                for index from 0
                collect (format nil "~d ~d"
                                index
                                (run-function (joined-call-function call)
                                              data
                                              (joined-call-start call)
                                              (joined-call-key call))))
          (list (format nil "data ~d" (add-up-data data)))))

(defun write-program (seed)
  (let* ((source (make-chance (format nil "joined bytes ~d" seed)))
         (data (coerce (loop repeat *data-size*
                             collect (draw-below source 256))
                       'vector))
         (functions (loop for index below *function-count*
                          collect (write-function source (format nil "join~d" index))))
         (calls (draw-calls source functions)))
    (make-program :text (print-text functions calls data)
                  :wanted (list-wanted-lines calls (copy-seq data))
                  :target (aref *targets* (mod seed (length *targets*))))))
