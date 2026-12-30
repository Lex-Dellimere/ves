;;;; Random loops over bits with other work beside them and uses of all kinds behind them.

(defpackage :tables
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :loop-steps :table-rounds)
  (:export #:*targets* #:write-program))

(in-package :tables)

(defparameter *targets*
  #("LinuxX86_64" "LinuxThumb" "LinuxArm64" "LinuxX86_64" "LinuxRISCV32" "LinuxRISCV64"))

(defparameter *table-count* 4)

(defparameter *calls-of-each* 5)

(defparameter *seen-size* 8)

(defstruct writer
  source
  type
  (draft (make-draft))
  (keeps-last nil))

(defstruct table
  name
  type
  statements
  keeps-last)

(defstruct frame
  "What the names of a function hold while the model runs it."
  seen
  start
  key
  rest
  total
  (last-rest 0)
  (place 0))

(defun make-opening (type)
  (make-statement :lines (list (format nil "var rest: ~a = start" type))
                  :work (constantly nil)))

(defun make-last-sum (type)
  (make-statement
   :lines (list (if (string= type "u32")
                    "total = total +% rest"
                    "total = total +% (rest as u64)"))
   :work (lambda (frame) (grow-total (frame-total frame) 1 (frame-rest frame)))))

(defun make-turn (number)
  (make-statement :lines (list (format nil "rest = ~a" (expression-text number)))
                  :work (lambda (frame)
                          (setf (frame-rest frame) (work-out number (frame-rest frame))))))

(defun write-seen (frame number)
  (setf (aref (frame-seen frame) (logand (frame-place frame) 7)) number))

(defun make-store (writer counter)
  (make-statement
   :lines (list (format nil "seen[~a & 7] = rest~a"
                        counter
                        (if (string= (writer-type writer) "u32") "" " as u32")))
   :work (lambda (frame) (write-seen frame (frame-rest frame)))))

(defun print-long-turn (name turn)
  (format nil "~a = (~a *% ~d) ^ (~a >> ~d)"
          name name (+ (* 2 turn) 3) name (1+ (mod turn 13))))

(defun work-out-long-turns (number turn-count)
  (loop for turn below turn-count
        do (setf number (logxor (cut-number (* number (+ (* 2 turn) 3)) "u32")
                                (ash number (- (1+ (mod turn 13)))))))

  number)

(defun make-long-store (writer counter)
  "Other work of many steps, whose end alone goes into the list."
  (let* ((name (take-name (writer-draft writer) "turned"))
         (turn-count (choose-one-of (writer-source writer) 10 20 40)))
    (make-statement
     :lines (append (list (format nil "var ~a: u32 = wrap(~a, u32) +% key" name counter))
                    (loop for turn below turn-count
                          collect (print-long-turn name turn))
                    (list (format nil "seen[~a & 7] = ~a" counter name)))
     :work (lambda (frame)
             (let ((number (cut-number (+ (frame-place frame) (frame-key frame)) "u32")))
               (write-seen frame (work-out-long-turns number turn-count)))))))

(defun make-sum (writer counter)
  (declare (ignore writer counter))

  (make-statement
   :lines (list "total = (total *% 3) +% rest")
   :work (lambda (frame) (grow-total (frame-total frame) 3 (frame-rest frame)))))

(defun make-last-keeper (writer counter)
  (declare (ignore counter))

  (setf (writer-keeps-last writer) t)

  (make-statement :lines (list "last = rest")
                  :work (lambda (frame) (setf (frame-last-rest frame) (frame-rest frame)))))

(defun make-key-sum (writer counter)
  (declare (ignore writer counter))

  (make-statement
   :lines (list "total = (total ^ key) +% 1")
   :work (lambda (frame)
           (setf (frame-total frame)
                 (find-grown (logxor (frame-total frame) (frame-key frame)) 1 1)))))

(defun make-leave (writer counter)
  (declare (ignore counter))

  (let ((fixed (draw-below (writer-source writer) 256)))
    (make-statement
     :lines (list (format nil "when (rest & 255) == ~d {" fixed)
                  "    true -> ret total +% 9"
                  "    false -> none"
                  "}")
     :work (lambda (frame)
             (when (= (logand (frame-rest frame) 255) fixed)
               (throw 'leave (find-grown (frame-total frame) 1 9)))))))

(defparameter *extra-makers*
  '(make-store make-sum make-last-keeper make-leave make-long-store make-key-sum))

(defun choose-extras (writer counter)
  (let* ((source (writer-source writer))
         (extra-count (choose-one-of source 0 0 0 1 1 2)))
    (loop for maker in (choose-some source *extra-makers* extra-count)
          collect (funcall maker writer counter))))

(defun make-loop (statements counter rounds)
  (let ((lines (list-lines statements)))
    (make-statement
     :lines (list (format nil "for ~a in 0..~d {"
                          (if (some (lambda (line) (search counter line)) lines) counter "_")
                          (1- rounds))
                  (indent-lines lines 1)
                  "}")
     :work (lambda (frame)
             (dotimes (place rounds)
               (setf (frame-place frame) place)
               (run-statements statements frame))))))

(defun write-loop (writer)
  "A loop whose round turns the value, with other work before or behind that."
  (let* ((source (writer-source writer))
         (rounds (choose-one-of source 8 8 8 8 16 24 32 7 9 12 20 40))
         (turn (make-turn (make-round source (writer-type writer))))
         (counter (take-name (writer-draft writer) "at"))
         (extras (choose-extras writer counter))
         (statements (shuffle source (cons turn extras))))
    (make-loop statements counter rounds)))

(defun put-in-row (source inner-loop)
  "The loop in one row of a when, so that its end meets another way."
  (let* ((mask (choose-one-of source 1 2))
         (restarts (choose-one-of source nil t))
         (rows (list (format nil "0 -> ~a" (if restarts "rest = start" "none"))
                     (format nil "_ -> {~%~a~%}" (indent-lines (statement-lines inner-loop) 1)))))
    (make-statement
     :lines (list (format nil "when key & ~d {" mask)
                  (indent-lines rows 1)
                  "}")
     :work (lambda (frame)
             (cond ((logtest (frame-key frame) mask) (run-statements (list inner-loop) frame))
                   (restarts (setf (frame-rest frame) (frame-start frame))))))))

(defun make-place-use (writer)
  (make-statement
   :lines (list (if (string= (writer-type writer) "u32")
                    "total = (total *% 5) +% seen[wrap(rest, usize) & 7]"
                    "total = (total *% 5) +% seen[rest & 7]"))
   :work (lambda (frame)
           (grow-total (frame-total frame)
                       5
                       (aref (frame-seen frame) (logand (frame-rest frame) 7))))))

(defun make-row-use (writer)
  (let ((fixed (draw-below (writer-source writer) 8)))
    (make-statement
     :lines (list "rest = when rest & 7 {"
                  (format nil "    ~d -> rest ^ start" fixed)
                  "    _ -> rest"
                  "}")
     :work (lambda (frame)
             (when (= (logand (frame-rest frame) 7) fixed)
               (setf (frame-rest frame) (logxor (frame-rest frame) (frame-start frame))))))))

(defun make-held-use (writer)
  (let ((name (take-name (writer-draft writer) "held")))
    (make-statement
     :lines (list (format nil "~a = rest" name)
                  (format nil "total = (total ^ ~a) *% 7" name))
     :work (lambda (frame)
             (setf (frame-total frame)
                   (find-grown (logxor (frame-total frame) (frame-rest frame)) 7 0))))))

(defun make-byte-use (writer)
  (make-statement
   :lines (list (if (string= (writer-type writer) "u8")
                    "total = (total *% 3) +% rest"
                    "total = (total *% 3) +% wrap(rest, u8)"))
   :work (lambda (frame)
           (grow-total (frame-total frame) 3 (logand (frame-rest frame) 255)))))

(defun make-both-use (writer)
  "The value goes into a list, and a row decides whether the next loop starts with it."
  (make-statement
   :lines (list (if (string= (writer-type writer) "u32")
                    "seen[3] = rest"
                    "seen[3] = rest as u32")
                "rest = when key & 1 {"
                "    0 -> rest"
                "    _ -> start"
                "}")
   :work (lambda (frame)
           (setf (aref (frame-seen frame) 3) (frame-rest frame))

           (when (logtest (frame-key frame) 1)
             (setf (frame-rest frame) (frame-start frame))))))

(defparameter *use-makers*
  '(make-place-use make-row-use make-held-use make-byte-use make-both-use))

(defun add-use (writer)
  "Adds what reads the value behind its loop, before the next one."
  (add-statement (writer-draft writer)
                 (funcall (choose (writer-source writer) *use-makers*) writer)))

(defun add-loop (writer)
  (let ((source (writer-source writer))
        (inner-loop (write-loop writer)))
    (add-statement (writer-draft writer)
                   (if (is-chosen source 0.35d0)
                       (put-in-row source inner-loop)
                       inner-loop))

    (add-use writer)))

(defun write-table (source name)
  (let* ((type (choose-one-of source "u8" "u8" "u16" "u32" "u32"))
         (writer (make-writer :source source :type type))
         (draft (writer-draft writer)))
    (add-statement draft (make-opening type))

    (loop repeat (choose-one-of source 1 1 2 3)
          do (add-loop writer))

    (add-statement draft (make-last-sum type))

    (make-table :name name
                :type type
                :statements (list-statements draft)
                :keeps-last (writer-keeps-last writer))))

(defun print-table (table)
  (let* ((type (table-type table))
         (keeps-last (table-keeps-last table))
         (lines (append (list "var total: u64 = key")
                        (when keeps-last
                          (list (format nil "var last: ~a = 0" type)))
                        (list-lines (table-statements table))
                        (list "_ = start")
                        (when keeps-last
                          (list "total = (total *% 11) +% last"))
                        (list "total"))))
    (format nil "~a(change seen: [u32; ~d], start: ~a, key: u32) = u64 {~%~a~%}~%~%"
            (table-name table)
            *seen-size*
            type
            (indent-lines lines 1))))

(defun work-out-table (table seen start key)
  "What a call gives. It writes into seen, which the next call gets as it is."
  (let* ((first-rest (cut-number start (table-type table)))
         (frame (make-frame :seen seen :start first-rest :key key :rest first-rest :total key)))
    (catch 'leave
      (run-statements (table-statements table) frame)

      (when (table-keeps-last table)
        (grow-total (frame-total frame) 11 (frame-last-rest frame)))

      (frame-total frame))))

(defun sum-seen (seen)
  (reduce (lambda (sum item) (find-grown sum 31 item))
          seen
          :initial-value 7))

(defun choose-call (source table)
  "A list of a table, what its value starts with and its key."
  (let* ((start (choose-one-of source 0 1 #x80 #xFFFFFFFF (draw-bits source 32)))
         (key (choose-one-of source 0 1 2 (draw-bits source 32))))
    (list table start key)))

(defun choose-calls (source tables)
  (loop for table in tables
        append (loop repeat *calls-of-each*
                     collect (choose-call source table))))

(defun print-call (index table start key)
  (append (print-logged-call index
                             (table-name table)
                             (format nil "seen, wrap(z +% ~d, ~a), z +% ~d"
                                     start (table-type table) key))
          (list (format nil
                        "sum~d = reduce(seen, 7 as u64, (sum, item) -> (sum *% 31) +% item)"
                        index)
                (format nil "Log::info(\"seen {sum~d}\")" index))))

(defun print-calls (calls)
  (append (list "z = Atomic::read(zero)"
                (format nil "var seen: [u32; ~d] = map(0..~d, (_) -> z)"
                        *seen-size* (1- *seen-size*)))
          (loop for (table start key) in calls
                for index from 0
                append (print-call index table start key))))

(defun list-wanted (calls)
  (let ((seen (make-array *seen-size* :initial-element 0)))
    (loop for (table start key) in calls
          for index from 0
          collect (format nil "~d ~d" index (work-out-table table seen start key))
          collect (format nil "seen ~d" (sum-seen seen)))))

(defun write-program (seed)
  (let* ((source (make-chance (format nil "tables ~d" seed)))
         (proof (choose-proof source))
         (tables (loop for index below *table-count*
                       collect (write-table source (format nil "table~d" index))))
         (calls (choose-calls source tables)))
    (make-program :text (print-whole-program (mapcar #'print-table tables) (print-calls calls))
                  :wanted (list-wanted calls)
                  :proof proof)))
