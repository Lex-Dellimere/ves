;;;; The addresses at which a built program keeps its times, read from its code and its image.

(defpackage :deadlines-image
  (:use :cl :ves-base :ves-base/json)
  (:import-from :ves-base/patterns #:find-match #:find-matches)
  (:export #:find-time-places))

(in-package :deadlines-image)

(defparameter *spare-lines* '(61 62 78 79)
  "The interrupt lines that the timers above the thread use.")

(defparameter *flash-page* 8
  "The first byte of the addresses of the flash.")

;; A \s of this pattern may take a line end, so the line behind one without operands goes into it.
(defparameter *instruction-pattern*
  "(?m)^\\s*([0-9a-f]+):\\t[0-9a-f ]+\\t(\\S+)\\s*(.*)$")

(defstruct instruction
  address
  name
  rest)

(defun read-tool (words)
  (outcome-output (run-program words :seconds 60)))

(defun read-code (program)
  (loop for (nil address name rest) in (find-matches *instruction-pattern*
                                                     (read-tool (list "arm-none-eabi-objdump"
                                                                      "-d" program)))
        collect (make-instruction :address (parse-integer address :radix 16)
                                  :name name
                                  :rest rest)))

(defun read-number (bytes start size)
  "A number of so many bytes, the lowest first."
  (when (> (+ start size) (length bytes))
    (error "the image ends before byte ~d" (+ start size)))

  (loop for index below size
        sum (ash (aref bytes (+ start index)) (* 8 index))))

(defun read-image (program)
  "The bytes of the flash of the image, and the address of the first one."
  (let* ((bytes (read-bytes program))
         (table (read-number bytes 28 4))
         (count (read-number bytes 44 2)))
    (loop for index below count
          for header = (+ table (* 32 index))
          for kind = (read-number bytes header 4)
          for offset = (read-number bytes (+ header 4) 4)
          for load = (read-number bytes (+ header 12) 4)
          for size = (read-number bytes (+ header 16) 4)
          when (and (= kind 1) (= (ash load -24) *flash-page*))
            do (return-from read-image (values (subseq bytes offset (+ offset size)) load)))

    (error "no flash in the image")))

(defun find-entry-address (program)
  (let ((found (find-match "Entry point address:\\s*0x([0-9a-f]+)"
                           (read-tool (list "arm-none-eabi-readelf" "-h" program)))))
    (logandc2 (parse-integer (second found) :radix 16) 1)))

(defun find-function (report name)
  (or (find name (coerce (find-json report "functions") 'list)
            :key (lambda (function) (find-json function "name"))
            :test #'equal)
      (error "the report has no function ~a" name)))

(defun is-call-of (instruction address)
  (and (string= (instruction-name instruction) "bl")
       (= (parse-integer (first (split-words (instruction-rest instruction))) :radix 16)
          address)))

(defun list-schedule-code (program report is-raised)
  "The code of the schedule from the call of the clock behind which it stores its time."
  (let* ((schedule (find-function report "the schedule"))
         (clock (find-function report "Ticks::now"))
         (entry (find-entry-address program))
         (low (+ entry (find-json schedule "start")))
         (end (+ low (find-json schedule "bytes" "value")))
         (inside (remove-if-not (lambda (instruction)
                                  (<= low (instruction-address instruction) (1- end)))
                                (read-code program)))
         (target (+ entry (find-json clock "start")))
         (calls (remove-if-not (lambda (tail) (is-call-of (first tail) target))
                               (loop for tail on inside
                                     collect tail))))
    (or (nth (if is-raised 1 0) calls)
        (error "the schedule does not call the clock that often"))))

(defun note-load (held instruction data base)
  "Keeps what a load from the code, a movw or a movt puts into a register."
  (let* ((name (instruction-name instruction))
         (rest (instruction-rest instruction))
         (load (find-match "^(r\\d+|sl|fp|r12), \\[pc.*@ \\(([0-9a-f]+)" rest))
         (move (find-match "^(\\w+), #(\\d+)" rest)))
    (when (and (starts-with "ldr" name) load)
      (setf (gethash (second load) held)
            (read-number data (- (parse-integer (third load) :radix 16) base) 4)))

    (when (and (string= name "movw") move)
      (setf (gethash (second move) held) (parse-integer (third move))))

    (when (and (string= name "movt") move)
      (setf (gethash (second move) held)
            (logior (gethash (second move) held 0)
                    (ash (parse-integer (third move)) 16))))))

(defun find-kept-place (code data base)
  "The address that the first store of r0 goes to, among those that the code puts together."
  (let ((held (make-hash-table :test #'equal)))
    (dolist (instruction code)
      (note-load held instruction data base)

      (let ((store (find-match "^r0, \\[(\\w+), #0\\]" (instruction-rest instruction))))
        (when (and (starts-with "str" (instruction-name instruction))
                   store
                   (gethash (second store) held))
          (return-from find-kept-place (gethash (second store) held)))))

    (error "the schedule keeps no time")))

(defun read-words (data)
  (let ((words (make-array (floor (length data) 4))))
    (dotimes (index (length words) words)
      (setf (aref words index) (read-number data (* 4 index) 4)))))

(defun is-alarm-table (words index raised)
  "Whether a pair for each raised timer starts here: an address in ram and a spare line."
  (and (loop for one below raised
             for address = (aref words (+ index (* 2 one)))
             for line = (aref words (+ index (* 2 one) 1))
             always (and (= (ash address -16) #x2001) (member line *spare-lines*)))
       (= (aref words (+ index (* 2 raised))) 0)))

(defun find-alarms (data raised)
  "Where each timer above the thread keeps its next time."
  (let ((words (read-words data)))
    (when (plusp raised)
      (loop for index below (- (length words) (* 2 raised))
            when (is-alarm-table words index raised)
              do (return-from find-alarms
                   (loop for one below raised
                         collect (aref words (+ index (* 2 one)))))))

    '()))

(defun find-time-places (program report raised)
  "Where the schedule keeps its time, and where each timer above an interrupt keeps its next one."
  (multiple-value-bind (data base) (read-image program)
    (let ((code (list-schedule-code program report (plusp raised))))
      (cons (find-kept-place code data base)
            (find-alarms data raised)))))
