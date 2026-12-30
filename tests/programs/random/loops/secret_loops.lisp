;;;; Random loops over secret words at public places, with calls and bytes in them, against a model.

(defpackage :secret-loops
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :steps)
  (:export #:*targets* #:write-program))

(in-package :secret-loops)

(defparameter *targets*
  #("LinuxX86_64" "LinuxThumb" "LinuxArm64" "LinuxRISCV32" "LinuxX86_64" "LinuxThumb"
    "LinuxRISCV64"))

(defparameter *function-count* 3)

(defparameter *calls-of-each* 3)

(defparameter *block-size* 8)

(defparameter *deepest-loop* 2)

(defparameter *helpers* "type Place: usize ? 0..31

put_byte(change block: secret [u32; 8], place: Place, byte: secret u8) = none {
    word: secret u32 = byte
    block[place >> 2] = block[place >> 2] ^ (word << ((place & 3) * 8))
}

take_byte(block: secret [u32; 8], place: Place) = secret u8 {
    wrap(block[place >> 2] >> ((place & 3) * 8), u8)
}

add_up(block: secret [u32; 8], first: secret u64) = secret u64 {
    var total: secret u64 = first

    for word in block {
        total = (total *% 31) +% word
    }

    total
}

")

(defstruct writer
  source
  (name-count 0))

(defun make-name (writer start)
  (format nil "~a~d" start (incf (writer-name-count writer))))

(defun make-public (text work)
  (make-expression :text text :work work))

(defun draw-place (source counters limit)
  "A public place below the limit, a power of two. It is fixed or moves with a counter."
  (let ((offset (draw-below source limit))
        (factor (choose-one-of source 1 1 3 4 5)))
    (if (or (null counters) (is-chosen source 0.25d0))
        (make-public (format nil "~d" offset) (constantly offset))
        (let ((counter (choose source counters)))
          (make-public (format nil "(((~a as usize) *% ~d +% ~d) & ~d)"
                               counter factor offset (1- limit))
                       (lambda (state)
                         (mod (+ (* (read-name state counter) factor) offset) limit)))))))

(defun read-item (place)
  (make-expression :text (format nil "block[~a]" (expression-text place))
                   :work (lambda (state)
                           (aref (gethash "block" state) (work-out place state)))))

(defun read-half (name distance)
  (make-expression :text (if (zerop distance)
                             (format nil "wrap(~a, u32)" name)
                             (format nil "wrap(~a >> ~d, u32)" name distance))
                   :work (lambda (state)
                           (ldb (byte 32 distance) (read-name state name)))))

(defun widen (expression)
  (make-expression :text (format nil "(~a as secret u64)" (expression-text expression))
                   :work (expression-work expression)))

(defun join-expressions (sign one two type)
  (make-expression :text (format nil "(~a ~a ~a)" (expression-text one) sign (expression-text two))
                   :work (lambda (state)
                           (calculate sign (work-out one state) (work-out two state) type))))

(defun shift-expression (expression sign distance type)
  "Shifted by a fixed distance, up or down."
  (let ((step (if (string= sign "<<") distance (- distance))))
    (make-expression :text (format nil "(~a ~a ~d)" (expression-text expression) sign distance)
                     :work (lambda (state)
                             (cut-number (ash (work-out expression state) step) type)))))

(defun turn-expression (name type distance)
  "A name turned by a distance, as ciphers do."
  (let ((width (find-width type)))
    (make-expression :text (format nil "((~a << ~d) | (~a >> ~d))"
                                   name distance name (- width distance))
                     :work (lambda (state)
                             (let ((number (read-name state name)))
                               (logior (cut-number (ash number distance) type)
                                       (ash number (- distance width))))))))

(defun draw-fixed (source type)
  (let ((number (choose-one-of source 1 255 #x5A5A5A5A #x9E3779B9
                               (draw-bits source (find-width type)))))
    (make-expression :text (format nil "~d" (cut-number number type))
                     :work (constantly (cut-number number type)))))

(defun draw-operation (source counters type depth)
  (let* ((one (draw-value source counters type (1+ depth)))
         (sign (choose-one-of source "+%" "-%" "^" "^" "&" "|" "*%"))
         (two (if (is-chosen source 0.3d0)
                  (draw-fixed source type)
                  (draw-value source counters type (1+ depth)))))
    (join-expressions sign one two type)))

(defun draw-shift (source counters type depth)
  (shift-expression (draw-value source counters type (1+ depth))
                    (choose-one-of source "<<" ">>")
                    (draw-range source 1 (find-width type))
                    type))

(defun take-byte-of-block (place)
  (make-expression :text (format nil "take_byte(block, ~a)" (expression-text place))
                   :work (lambda (state)
                           (multiple-value-bind (index position) (floor (work-out place state) 4)
                             (ldb (byte 8 (* 8 position))
                                  (aref (gethash "block" state) index))))))

(defun draw-public-word (source counters)
  "The public parameter or a counter, which becomes a secret where it goes into one."
  (if (and counters (is-chosen source 0.5d0))
      (let ((counter (choose source counters)))
        (make-public (format nil "wrap(~a, u32)" counter)
                     (lambda (state) (read-name state counter))))
      (make-public "turn" (lambda (state) (read-name state "turn")))))

(defun draw-word (source counters)
  "A word of 32 bits with no operator in it. Most of them are secret."
  (case (draw-below source 6)
    (5 (draw-public-word source counters))
    (0 (read-half "held" 0))
    (1 (read-half "held" 32))
    (2 (read-half "key" (choose-one-of source 0 32)))
    (t (read-item (draw-place source counters *block-size*)))))

(defun draw-leaf (source counters type)
  (cond
    ((string= type "u32") (draw-word source counters))
    ((is-chosen source 0.5d0) (read-value (make-value :name "held" :type "u64")))
    (t (widen (draw-word source counters)))))

(defun draw-value (source counters type &optional (depth 0))
  "A secret expression of the type u32 or u64."
  (let ((way (draw-fraction source)))
    (cond
      ((or (>= depth 3) (< way 0.35d0)) (draw-leaf source counters type))
      ((< way 0.75d0) (draw-operation source counters type depth))
      ((and (< way 0.85d0) (string= type "u64"))
       (turn-expression "held" "u64" (draw-range source 1 64)))
      (t (draw-shift source counters type depth)))))

(defun make-item-write (writer counters)
  (let* ((source (writer-source writer))
         (place (draw-place source counters *block-size*))
         (value (draw-value source counters "u32")))
    (make-statement
     :lines (list (format nil "block[~a] = ~a" (expression-text place) (expression-text value)))
     :work (lambda (state)
             (let ((number (work-out value state)))
               (setf (aref (gethash "block" state) (work-out place state)) number))))))

(defun make-held-write (writer counters)
  (let ((value (draw-value (writer-source writer) counters "u64")))
    (make-statement :lines (list (format nil "held = ~a" (expression-text value)))
                    :work (lambda (state)
                            (setf (gethash "held" state) (work-out value state))))))

(defun mix-byte-in (state place byte)
  "What put_byte does."
  (multiple-value-bind (index position) (floor place 4)
    (let ((block (gethash "block" state)))
      (setf (aref block index)
            (logxor (aref block index) (ash byte (* 8 position)))))))

(defun print-bit-place (byte-place)
  "Two plain numbers have no type, so a fixed place is worked out here."
  (let ((text (expression-text byte-place)))
    (if (every #'digit-char-p text)
        (format nil "~d" (* 8 (parse-integer text)))
        (format nil "(~a * 8)" text))))

(defun cut-byte (value place)
  (make-expression :text (format nil "wrap(~a >> ~a, u8)"
                                 (expression-text value) (print-bit-place place))
                   :work (lambda (state)
                           (ldb (byte 8 (* 8 (work-out place state)))
                                (work-out value state)))))

(defun draw-byte (source counters)
  "A byte out of the block, out of a secret, or out of the public parameter."
  (let ((way (draw-fraction source)))
    (cond
      ((< way 0.35d0) (take-byte-of-block (draw-place source counters 32)))
      ((< way 0.75d0) (cut-byte (draw-value source counters "u64" 1)
                                (draw-place source counters 8)))
      (t (cut-byte (make-public "turn" (lambda (state) (read-name state "turn")))
                   (draw-place source counters 4))))))

(defun make-byte-write (writer counters)
  (let* ((source (writer-source writer))
         (place (draw-place source counters 32))
         (byte (draw-byte source counters)))
    (make-statement
     :lines (list (format nil "put_byte(block, ~a, ~a)"
                          (expression-text place) (expression-text byte)))
     :work (lambda (state)
             (mix-byte-in state (work-out place state) (work-out byte state))))))

(defun make-bytes-by-lambda (writer counters)
  "Some bytes that each puts into the block, one after the other."
  (let* ((source (writer-source writer))
         (last-index (choose-one-of source 1 3 3 7))
         (name (make-name writer "at"))
         (place (draw-place source (list name) 32))
         (byte (draw-byte source (cons name counters))))
    (make-statement
     :lines (list (format nil "each(0..~d, (~a) -> put_byte(block, ~a, ~a))"
                          last-index name (expression-text place) (expression-text byte)))
     :work (lambda (state)
             (loop for index from 0 to last-index
                   do (setf (gethash name state) index)
                      (mix-byte-in state (work-out place state) (work-out byte state)))))))

(defun make-exchange (writer counters)
  (let* ((source (writer-source writer))
         (name (make-name writer "kept"))
         (one (draw-place source counters *block-size*))
         (two (draw-place source counters *block-size*)))
    (make-statement
     :lines (list (format nil "~a = block[~a]" name (expression-text one))
                  (format nil "block[~a] = block[~a]" (expression-text one) (expression-text two))
                  (format nil "block[~a] = ~a" (expression-text two) name))
     :work (lambda (state)
             (let ((block (gethash "block" state))
                   (first-place (work-out one state))
                   (second-place (work-out two state)))
               (rotatef (aref block first-place) (aref block second-place)))))))

(defun draw-last-round (source)
  "The end of a loop, which is fixed or hangs on the public parameter."
  (let ((most (choose-one-of source 1 2 3 7 7 15)))
    (if (is-chosen source 0.7d0)
        (make-public (format nil "~d" most) (constantly most))
        (let ((mask (choose-one-of source 1 3 7)))
          (make-public (format nil "(turn & ~d)" mask)
                       (lambda (state) (logand (read-name state "turn") mask)))))))

(defun make-loop (writer counters)
  (let* ((source (writer-source writer))
         (name (make-name writer "at"))
         (last-round (draw-last-round source))
         (statements (draw-statements writer
                                      (cons name counters)
                                      (choose-one-of source 1 2 3))))
    (make-statement
     :lines (list (format nil "for ~a in 0..~a {" name (expression-text last-round))
                  (indent-lines (append (list-lines statements) (list (format nil "_ = ~a" name)))
                                1)
                  "}")
     :work (lambda (state)
             (loop for index from 0 to (work-out last-round state)
                   do (setf (gethash name state) index)
                      (run-statements statements state))))))

(defparameter *makers*
  '((make-item-write . 24) (make-held-write . 18) (make-byte-write . 10)
    (make-bytes-by-lambda . 8) (make-exchange . 6)))

(defun draw-statement (writer counters)
  (let ((makers (if (< (length counters) *deepest-loop*)
                    (append *makers* '((make-loop . 26)))
                    *makers*)))
    (funcall (choose-weighted (writer-source writer) makers) writer counters)))

(defun draw-statements (writer counters count)
  (loop repeat count
        collect (draw-statement writer counters)))

(defun print-function (statements index)
  (format nil "stir~d(change block: secret [u32; 8], key: secret u64, turn: u32) = secret u64 {
~a
}

"
          index
          (indent-lines (append (list "var held: secret u64 = key" "_ = turn")
                                (list-lines statements)
                                (list "add_up(block, held)"))
                        1)))

(defun add-up (block first-total)
  "What add_up gives."
  (reduce (lambda (total word) (cut-number (+ (* total 31) word) "u64"))
          block
          :initial-value first-total))

(defstruct secret-call
  index
  key
  turn)

(defun run-function (statements block call)
  (let ((state (make-hash-table :test #'equal)))
    (setf (gethash "block" state) block)
    (setf (gethash "key" state) (secret-call-key call))
    (setf (gethash "held" state) (secret-call-key call))
    (setf (gethash "turn" state) (secret-call-turn call))
    (run-statements statements state)

    (add-up block (read-name state "held"))))

(defun draw-calls (source)
  (loop for index below *function-count*
        append (loop repeat *calls-of-each*
                     collect (make-secret-call :index index
                                               :key (draw-bits source 64)
                                               :turn (draw-bits source 32)))))

(defun print-call (call number)
  (list (format nil "made~d = declassify(stir~d(block, z +% ~d, wrap(z, u32) +% ~d))"
                number (secret-call-index call) (secret-call-key call) (secret-call-turn call))
        (format nil "Log::info(\"~d {made~d}\")" number number)))

(defun find-first-word (index)
  (cut-number (* (1+ index) 2654435761) "u32"))

(defun print-text (functions calls)
  (let ((lines (append (list "z: u64 = Atomic::read(zero)"
                             "var block: secret [u32; 8] = map(
    0..7,
    (at) -> ((wrap(at, u32) +% 1) *% 2654435761) +% wrap(z, u32),
)")
                       (loop for call in calls
                             for number from 0
                             append (print-call call number))
                       (list "sum = declassify(add_up(block, 7))" "Log::info(\"block {sum}\")"))))
    (format nil "zero: atomic u32 = 0~%~%~a~{~a~}~a"
            *helpers*
            (loop for statements in functions
                  for index from 0
                  collect (print-function statements index))
            (print-reactor lines))))

(defun list-wanted-lines (functions calls)
  (let* ((block (coerce (loop for index below *block-size*
                              collect (find-first-word index))
                        'vector))
         (lines (loop for call in calls
                      for number from 0
                      for statements = (nth (secret-call-index call) functions)
                      collect (format nil "~d ~d" number (run-function statements block call)))))
    (append lines (list (format nil "block ~d" (add-up block 7))))))

(defun write-function (source)
  (draw-statements (make-writer :source source) '() (choose-one-of source 3 5 8)))

(defun write-program (seed)
  (let* ((source (make-chance (format nil "secret loops ~d" seed)))
         (functions (loop repeat *function-count*
                          collect (write-function source)))
         (calls (draw-calls source)))
    (make-program :text (print-text functions calls)
                  :wanted (list-wanted-lines functions calls))))
