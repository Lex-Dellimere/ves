;;;; Numbers that are no floats: from names, lists and calls, and conversions between kinds.

(in-package :numbers-made)

(defun is-word-letter (letter)
  (or (char<= #\a letter #\z)
      (char= letter #\_)))

(defun list-numbered-words (text)
  "The words of lower case letters with a number behind them, such as held_5."
  (let ((words '())
        (place 0))
    (loop while (< place (length text))
          do (if (not (char<= #\a (char text place) #\z))
                 (incf place)
                 (let* ((after (or (position-if-not #'is-word-letter text :start place)
                                   (length text)))
                        (end (or (position-if-not #'digit-char-p text :start after)
                                 (length text))))
                   (when (> end after)
                     (push (subseq text place end) words))

                   (setf place end))))

    words))

(defparameter *type-words* '("f32" "f64" "fraction16" "fraction32" "fixed32"))

(defun list-head-of-name (text)
  (subseq text 0 (position #\. text)))

(defun list-known-words (maker)
  "The words that an expression may use now."
  (let ((declared (maker-declared maker)))
    (append (mapcar #'number-kind-name *whole-kinds*)
            *type-words*
            (mapcar #'made-function-name (declared-made declared))
            (declared-fields declared)
            (loop for held across (maker-names maker)
                  collect (list-head-of-name (part-text held)))
            (mapcar #'first (maker-lists maker)))))

(defun is-in-view (maker part)
  (let ((known (list-known-words maker)))
    (every (lambda (word)
             (member word known :test #'string=))
           (list-numbered-words (part-text part)))))

(defun is-of-scale (part may-be-scaled)
  (or may-be-scaled (= (part-scale part) 0)))

(defun is-all-first (maker)
  "Whether every name in sight still stands for all that it may hold."
  (every (lambda (held)
           (eq (gethash (part-text held) (maker-first-parts maker)) held))
         (maker-names maker)))

(defun choose-past (maker may-be-scaled)
  "An expression from before that may stand here, or NIL."
  (let ((past (maker-past maker)))
    (when (and (plusp (length past)) (is-likely maker 0.12d0))
      (let ((made (pick maker past)))
        (when (and (is-in-view maker made) (is-of-scale made may-be-scaled))
          made)))))

(defun make-value (maker depth &optional (may-be-scaled t))
  "A number with a type or without one, now and then one from before."
  (if (maker-override maker)
      (funcall (maker-override maker) maker depth)
      (or (choose-past maker may-be-scaled)
          (let ((made (make-new-value maker depth may-be-scaled)))
            (when (and (not (part-is-bare made)) (is-all-first maker))
              (vector-push-extend made (maker-past maker)))

            made))))

(defun find-whole-name (maker may-be-scaled)
  (find-named maker (lambda (held)
                      (and (not (is-float-kind (part-kind held)))
                           (is-of-scale held may-be-scaled)))))

(defparameter *ways*
  '(make-sum make-sum make-product make-divide make-divide make-keep make-keep make-keep
    make-bitwise make-bitwise make-shift make-shift make-converted make-converted make-end
    make-mixed-end make-negative make-wide make-from-float make-same make-chosen))

(defun try-new-value (maker depth may-be-scaled)
  (or (when (or (<= depth 0) (is-likely maker 0.12d0))
        (find-whole-name maker may-be-scaled))
      (let ((made (funcall (pick maker *ways*) maker (max depth 1))))
        (when (and made (is-of-scale made may-be-scaled))
          made))))

(defun choose-item-or-call (maker depth may-be-scaled)
  "An item of a list or a call of an earlier function, or NIL."
  (or (when (and (maker-lists maker) (is-likely maker 0.2d0))
        (let ((made (write-item-of-list maker nil)))
          (when (and (not (is-float-kind (part-kind made))) (is-of-scale made may-be-scaled))
            made)))
      (when (and (declared-made (maker-declared maker)) (> depth 1) (is-likely maker 0.12d0))
        (make-called maker depth))))

(defun make-new-value (maker depth may-be-scaled)
  (or (choose-item-or-call maker depth may-be-scaled)
      (loop repeat 6
            thereis (try-new-value maker depth may-be-scaled))
      (let* ((kind (pick maker *whole-kinds*))
             (found (find-whole-name maker may-be-scaled)))
        (or found (make-typed maker kind 0)))))

(defun limit-whole (value kind)
  "A whole number or an infinity, held in the kind."
  (cond
    ((not (is-infinite value)) (limit-to-kind value kind))
    ((is-minus value) (number-kind-low kind))
    (t (number-kind-high kind))))

(defun make-call-text (name parts)
  (format nil "~a(~{~a~^, ~})" name (mapcar #'part-text parts)))

(defun make-called (maker depth)
  "A call of an earlier function, whose result becomes a number."
  (let* ((held (pick maker (declared-made (maker-declared maker))))
         (gives (made-function-gives held))
         (work (made-function-work held))
         (given (loop for kind in (made-function-takes held)
                      collect (settle-part maker kind (min (1- depth) 1))))
         (call (make-part (make-call-text (made-function-name held) given)
                          (lambda (names)
                            (funcall work (mapcar (lambda (part) (run-part part names)) given)))
                          (number-kind-low gives)
                          (number-kind-high gives)
                          :kind gives)))
    (setf (part-float-bits call) (number-kind-bits gives))

    (if (is-float-kind gives)
        (make-whole-of-float maker call)
        call)))

(defun make-whole-of-float (maker call)
  (let ((kind (pick maker *whole-kinds*)))
    (make-part (format nil "clamp(~a, ~a)" (part-text call) (number-kind-name kind))
               (lambda (names)
                 (limit-whole (scale-to-whole (run-part call names) 0) kind))
               (number-kind-low kind)
               (number-kind-high kind)
               :kind kind)))

(defun make-literal-part (value kind)
  "The value with its type written behind it."
  (make-part (format nil "(~a as ~a)" (print-literal value kind) (number-kind-name kind))
             (constantly value)
             value
             value
             :kind kind))

(defun make-number-part (value &optional kind text)
  "A literal without a type."
  (make-part (or text (print-literal value (or kind (find-whole-kind "i64"))))
             (constantly value)
             value
             value
             :scale (if kind (number-kind-scale kind) 0)
             :is-bare t))

(defun make-typed (maker kind depth)
  "A number of exactly this kind."
  (or (when (and (maker-lists maker) (is-likely maker 0.3d0))
        (write-item-of-list maker kind))
      (when (or (is-likely maker 0.4d0) (<= depth 0))
        (find-named maker (lambda (held) (eq (part-kind held) kind))))
      (if (<= depth 0)
          (let ((found (find-named maker (lambda (held)
                                           (not (is-float-kind (part-kind held)))))))
            (if found
                (convert-part maker found kind)
                (make-literal-part (sample-value maker kind) kind)))
          (convert-part maker (make-value maker (1- depth)) kind))))

(defun make-with-type (maker depth &optional (good (constantly t)))
  (let ((found (find-named maker (lambda (held)
                                   (and (not (is-float-kind (part-kind held)))
                                        (funcall good (part-kind held)))))))
    (if (and found (is-likely maker (if (> depth 0) 0.6d0 1d0)))
        found
        (make-typed maker
                    (pick maker (remove-if-not good (list-ruled-and-plain maker)))
                    (1- depth)))))

(defparameter *suffixes*
  '(("ms" . 1000000) ("us" . 1000) ("s" . 1000000000) ("KiB" . 1024) ("MiB" . 1048576)))

(defun make-suffixed (maker low high)
  "A literal with a unit, or NIL."
  (destructuring-bind (suffix . size) (pick maker *suffixes*)
    (let ((times (draw-from maker 0 100)))
      (when (<= low (* times size) high)
        (make-number-part (* times size) nil (format nil "~d~a" times suffix))))))

(defun make-decimal-part (maker kind low high)
  "A literal with a point for a scaled kind, or NIL."
  (let* ((digits (pick maker '(1 2 5 12 25)))
         (after (draw-below (maker-source maker) (expt 10 digits)))
         (whole (draw-from maker 0 2))
         (exact (+ whole (/ after (expt 10 digits))))
         (near (round (* exact (ash 1 (number-kind-scale kind))))))
    (when (<= low near high)
      (make-number-part near kind (format nil "~d.~v,'0d" whole digits after)))))

(defun make-bare-beside (maker kind low high)
  (let ((value (edge maker low high))
        (scale (number-kind-scale kind)))
    (or (when (and (is-likely maker 0.12d0) (= scale 0) (>= value 0))
          (make-suffixed maker low high))
        (when (and (> scale 0) (is-likely maker 0.4d0))
          (make-decimal-part maker kind low high))
        (make-number-part value kind))))

(defun make-beside (maker kind depth)
  "An operand for a side whose other side has the kind, or a literal."
  (if (is-likely maker 0.45d0)
      (make-bare-beside maker kind (number-kind-low kind) (number-kind-high kind))
      (make-typed maker (find-base-kind kind) (1- depth))))

(defun make-bits (part text kind)
  (make-part (format nil "bits(~a, ~a)" text (number-kind-name kind))
             (lambda (names)
               (cut-bits (run-part part names)
                         (number-kind-bits kind)
                         (number-kind-is-signed kind)))
             (number-kind-low kind)
             (number-kind-high kind)
             :kind kind))

(defun make-wrapped (part text kind lost low high)
  (make-part (format nil "wrap(~a, ~a)" text (number-kind-name kind))
             (lambda (names)
               (wrap-to-kind (shift-to-nearest (run-part part names) lost) kind))
             low
             high
             :kind kind))

(defun make-clamped (part text kind lost low high)
  (make-part (format nil "clamp(~a, ~a)" text (number-kind-name kind))
             (lambda (names)
               (limit-to-kind (shift-to-nearest (run-part part names) lost) kind))
             (limit-to-kind low kind)
             (limit-to-kind high kind)
             :kind kind))

(defun is-same-size (part kind)
  "Whether bits may carry the part over to the kind, which no rule may cut."
  (let ((given (part-kind part)))
    (and given
         (= (number-kind-bits given) (number-kind-bits kind))
         (<= (number-kind-low kind) (number-kind-low (find-base-kind kind)))
         (>= (number-kind-high kind) (number-kind-high (find-base-kind kind))))))

(defun find-shifted-range (part lost)
  "What the part gives in a kind that drops so many bits of the fraction."
  (if (> lost 0)
      (values (ash (part-low part) (- lost)) (1+ (ash (part-high part) (- lost))))
      (values (shift-to-nearest (part-low part) lost)
              (shift-to-nearest (part-high part) lost))))

(defun convert-in-range (maker part kind lost)
  (multiple-value-bind (low high) (find-shifted-range part lost)
    (let* ((inside (<= (number-kind-low kind) low high (number-kind-high kind)))
           (text (string-trim '(#\Space #\Tab #\Newline #\Return) (part-text part)))
           (same (is-same-size part kind))
           (roll (draw-roll maker)))
      (cond
        ((and same (< roll 0.3d0)) (make-bits part text kind))
        ((and inside (< roll 0.55d0))
         (make-part (format nil "(~a as ~a)" text (number-kind-name kind))
                    (lambda (names)
                      (shift-to-nearest (run-part part names) lost))
                    low
                    high
                    :kind kind))
        ((< roll 0.75d0) (make-wrapped part text kind lost
                                       (if inside low (number-kind-low kind))
                                       (if inside high (number-kind-high kind))))
        (t (make-clamped part text kind lost low high))))))

(defun convert-part (maker part kind)
  "The part in the kind, by wrap, clamp, as or bits."
  (if (part-is-bare part)
      (make-literal-part (sample-value maker kind) kind)
      (let ((lost (- (part-scale part) (number-kind-scale kind))))
        (if (and (< lost 0)
                 (not (fits-word (ash (part-low part) (- lost))
                                 (ash (part-high part) (- lost)))))
            (let ((narrow (find-whole-kind (pick maker '("i16" "u8" "i8")))))
              (convert-part maker (convert-part maker part narrow) kind))
            (convert-in-range maker part kind lost)))))

(defun make-converted (maker depth)
  (let ((kinds (list-ruled-and-plain maker))
        (value (make-value maker (1- depth))))
    (convert-part maker value (pick maker kinds))))
