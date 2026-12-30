;;;; Values handed to parameters of every mode, and kept in every way, against a model.

(defpackage :modes
  (:use :cl :ves-base/seeded-random :more-random :routines)
  (:import-from :ves-base/texts #:replace-text #:split-lines)
  (:export #:write-program))

(in-package :modes)

(defstruct kind
  "A type with two values, a write and a read. The numbers are what the read gives for the first
value, after the write and for the other value."
  type
  value
  other
  write
  read
  numbers)

(defparameter *kinds*
  (list (make-kind :type "Bounded<u32, 4>"
                   :value "filled()"
                   :other "Bounded()"
                   :write "Bounded::clear(value)"
                   :read "wrap(length(value), u32)"
                   :numbers '(1 0 0))
        (make-kind :type "Maybe<Pair>"
                   :value "Some(Pair { one = 5, two = 6 })"
                   :other "Nothing"
                   :write "value = Nothing"
                   :read "is_some(value)"
                   :numbers '(1 0 0))
        (make-kind :type "Pair"
                   :value "Pair { one = 5, two = 6 }"
                   :other "Pair { one = 9, two = 9 }"
                   :write "value.one = 77"
                   :read "value.one"
                   :numbers '(5 77 9))
        (make-kind :type "Way"
                   :value "Along([5, 6])"
                   :other "Halt"
                   :write "value = Halt"
                   :read "is_along(value)"
                   :numbers '(1 0 0))
        (make-kind :type "[u32; 2]"
                   :value "[5, 6]"
                   :other "[9, 9]"
                   :write "value[0] = 77"
                   :read "value[0]"
                   :numbers '(5 77 9))
        (make-kind :type "u32"
                   :value "5"
                   :other "9"
                   :write "value = 77"
                   :read "value"
                   :numbers '(5 77 9))
        (make-kind :type "(u32, u32)"
                   :value "(5, 6)"
                   :other "(9, 9)"
                   :write "value = (77, 78)"
                   :read "first_of(value)"
                   :numbers '(5 77 9))))

(defparameter *head* "type Pair: record {
    one: u32
    two: u32
}

type Way: choice -> u8 {
    Along: [u32; 2]
    Halt
}

type Holder: record {
    number: usize
    held: KIND
    list: [KIND; 3]
}

type Kept: choice -> u8 {
    Full: KIND
    Bare
}

filled() = Bounded<u32, 4> {
    var list: Bounded<u32, 4> = Bounded()
    Bounded::append(list, 5)
    list
}

is_some(value: Maybe<Pair>) = u32 {
    when value {
        Some(_) -> 1
        Nothing -> 0
    }
}

is_along(value: Way) = u32 {
    when value {
        Along(_) -> 1
        Halt -> 0
    }
}

first_of(value: (u32, u32)) = u32 {
    (one, _) = value
    one
}

start() = KIND {
    var value: KIND = VALUE
    value = VALUE
    value
}

begin() = Holder {
    Holder { number = 1, held = start(), list = [start(), start(), start()] }
}

see(value: KIND) = u32 {
    READ
}

alter(change value: KIND) = none {
    WRITE
}

show(number: u32) = none {
    Log::info(\"{number}\")
}

idle() = none {
    none
}

same(value: T) = T -> value

through(give: () -> KIND) = KIND {
    give()
}

")

(defstruct form
  "A function that writes its parameter, and a call of it with VALUE in the place of the value."
  function
  call
  is-generic)

(defparameter *forms*
  (list (make-form :function "write_it(MODE value: KIND, act: () -> none) = u32 {
    act()
    WRITE
    1
}
"
                   :call "write_it(VALUE, () -> idle())")
        (make-form :function "write_it(MODE value: T, next: T) = u32 {
    value = next
    1
}
"
                   :call "write_it(VALUE, other)"
                   :is-generic t)
        (make-form :function "write_it(MODE value: KIND) = u32 {
    WRITE
    1
}

hand(act: (KIND) -> u32, LENT value: KIND) = u32 {
    act(value)
}
"
                   :call "hand(write_it, VALUE)")
        (make-form :function "write_it(MODE value: KIND) = u32 {
    WRITE
    1
}
"
                   :call "write_it(VALUE)")))

(defstruct place
  "Where a value lies: lines before the call, the value, what reads it again and lines around."
  before
  value
  again
  around
  is-fixed)

(defparameter *places-to-change*
  (list (make-place :value "holder.held" :again "holder.held")
        (make-place :value "holder.list[1]" :again "holder.list[1]")
        (make-place :before '("at: usize = holder.number % 3")
                    :value "holder.list[at]"
                    :again "holder.list[1]")))

(defparameter *places*
  (list (make-place :value "holder.held" :again "holder.held")
        (make-place :value "fixed" :again "fixed" :is-fixed t)
        (make-place :value "holder.list[1]" :again "holder.list[1]")
        (make-place :before '("at: usize = holder.number % 3")
                    :value "holder.list[at]"
                    :again "holder.list[1]")
        (make-place :value "held"
                    :again "holder.held"
                    :around '("when holder {" "    Holder { held } -> CALL" "}"))
        (make-place :value "item"
                    :again "holder.list[1]"
                    :around '("for item in holder.list {" "    CALL" "}"))))

(defstruct supply
  "An expression that gives a value, and the place that owns it."
  text
  owner)

(defparameter *supplies*
  (list (make-supply :text "holder.held" :owner "holder.held")
        (make-supply :text "(holder.held)" :owner "holder.held")
        (make-supply :text "holder.list[1]" :owner "holder.list[1]")
        (make-supply :text "through(() -> holder.held)" :owner "holder.held")
        (make-supply :text "local" :owner "local")
        (make-supply :text "same(holder.held)" :owner "holder.held")
        (make-supply :text "when holder.number {
    1 -> holder.held
    _ -> holder.list[0]
}"
                     :owner "holder.held")))

(defstruct keeper
  "Lines that keep SOURCE, the place that holds it then, and whether a program may change it. A
case in place of the place is that of the choice named second, and the other one is empty."
  lines
  place
  may-change
  case-name
  empty-case)

(defparameter *keepers*
  (list (make-keeper :lines '("var second: Bounded<KIND, 2> = Bounded()"
                              "Bounded::append(second, SOURCE)")
                     :place "second[0]"
                     :may-change t)
        (make-keeper :lines '("second: Maybe<KIND> = Some(SOURCE)")
                     :case-name "Some"
                     :empty-case "Nothing")
        (make-keeper :lines '("var kept: KIND = start()" "alter(kept)" "kept = SOURCE")
                     :place "kept"
                     :may-change t)
        (make-keeper :lines '("second: Kept = Full(SOURCE)")
                     :case-name "Full"
                     :empty-case "Bare")
        (make-keeper :lines '("second: [KIND; 2] = for _ in 0..1, collect {" "    SOURCE" "}")
                     :place "second[1]")
        (make-keeper :lines '("var second: Holder = begin()" "second.held = SOURCE")
                     :place "second.held"
                     :may-change t)
        (make-keeper :lines '("var second: [KIND; 2] = [start(), start()]" "second[1] = SOURCE")
                     :place "second[1]"
                     :may-change t)
        (make-keeper :lines '("var second: [KIND; 2] = [start(), SOURCE]")
                     :place "second[1]"
                     :may-change t)
        (make-keeper :lines '("second: [KIND; 2] = map(0..1, (_) -> SOURCE)")
                     :place "second[1]")
        (make-keeper :lines '("kept = SOURCE") :place "kept")
        (make-keeper :lines '("kept = for _ in 0..0, reduce total: KIND = SOURCE {"
                              "    total"
                              "}")
                     :place "kept")
        (make-keeper :lines '("(kept, _) = (SOURCE, start())") :place "kept")
        (make-keeper :lines '("kept: KIND = SOURCE") :place "kept")
        (make-keeper :lines '("var kept: KIND = SOURCE") :place "kept" :may-change t)
        (make-keeper :lines '("var kept = SOURCE") :place "kept" :may-change t)))

(defun replace-words (text &rest pairs)
  (loop for (word new-word) on pairs by #'cddr
        do (setf text (replace-text text word new-word)))

  text)

(defun fill-in (text kind &optional (mode ""))
  "The text with the words of the kind and the mode in the place of those in capitals."
  (replace-words text
                 "MODE value" (format nil "~a value" mode)
                 "LENT value" (if (string= mode "change") "change value" "value")
                 "WRITE" (kind-write kind)
                 "READ" (kind-read kind)
                 "KIND" (kind-type kind)
                 "VALUE" (kind-value kind)))

(defun print-text (functions body &optional (fixed-value ""))
  (let ((lines (append (list "var holder: Holder = begin()" "holder.number = 1")
                       body
                       (list "Linux::exit(0)"))))
    (format nil "~a~a~%reactor Main {~%    var state: u8 = 0~%~%~
                 ~4@Ton start {~%        state = 1~%~a~%    }~%}~%"
            functions
            fixed-value
            (indent-lines lines 2))))

(defun print-show (place)
  (format nil "show(see(~a))" place))

(defun call-in-place (place call)
  (if (place-around place)
      (loop for line in (place-around place)
            collect (replace-text line "CALL" call))
      (list call)))

(defun hand-over-lines (kind form place)
  "Declares what the call needs, calls, and shows what the place holds after it."
  (let ((call (format nil "done = ~a"
                      (replace-text (form-call form) "VALUE" (place-value place)))))
    (append (when (form-is-generic form)
              (list (format nil "other: ~a = ~a" (kind-type kind) (kind-other kind))))
            (place-before place)
            (list "var done: u32 = 0")
            (call-in-place place call)
            (list (print-show (place-again place)) "show(done)"))))

(defun find-number-after (kind form place mode)
  "What the place holds after the call. Only a change parameter reaches it."
  (destructuring-bind (old written other) (kind-numbers kind)
    (cond
      ((place-is-fixed place) other)
      ((string/= mode "change") old)
      ((form-is-generic form) other)
      (t written))))

(defun print-fixed-value (kind place)
  (if (place-is-fixed place)
      (format nil "~%fixed: ~a = ~a~%" (kind-type kind) (kind-other kind))
      ""))

(defun write-handed-value (source kind)
  "A value handed to a parameter that the function writes."
  (let* ((mode (choose-one-of source "change" "copy" "take"))
         (form (choose source *forms*))
         (place (choose source (if (string= mode "change") *places-to-change* *places*)))
         (functions (fill-in (concatenate 'string *head* (form-function form)) kind mode)))
    (make-program :text (print-text functions
                                    (hand-over-lines kind form place)
                                    (print-fixed-value kind place))
                  :wanted (list (princ-to-string (find-number-after kind form place mode))
                                "1"))))

(defun keep-supply (line supply kind)
  "The line with the source in it, whose further lines move in as far as this one."
  (let* ((margin (subseq line 0 (position #\Space line :test #'char/=)))
         (line-end (string #\Newline))
         (text (replace-text (supply-text supply)
                             line-end
                             (concatenate 'string line-end margin))))
    (split-lines (replace-words line "SOURCE" text "KIND" (kind-type kind)))))

(defun show-kept-value (keeper)
  (if (keeper-case-name keeper)
      (list "when second {"
            (format nil "    ~a(value) -> show(see(value))" (keeper-case-name keeper))
            (format nil "    ~a -> none" (keeper-empty-case keeper))
            "}")
      (list (print-show (keeper-place keeper)))))

(defun change-kept-value (keeper)
  (let ((place (keeper-place keeper)))
    (when (keeper-may-change keeper)
      (list (format nil "alter(~a)" place) (print-show place)))))

(defun write-kept-value (source kind)
  "A value kept in some way, while its source and the kept value change."
  (let* ((supply (choose source *supplies*))
         (keeper (choose source *keepers*))
         (owner (supply-owner supply))
         (body (append (when (string= owner "local")
                         (list (format nil "var local: ~a = start()" (kind-type kind))))
                       (loop for line in (keeper-lines keeper)
                             append (keep-supply line supply kind))
                       (list (format nil "alter(~a)" owner))
                       (show-kept-value keeper)
                       (list (print-show owner))
                       (change-kept-value keeper))))
    (destructuring-bind (old written other) (kind-numbers kind)
      (declare (ignore other))

      (make-program :text (print-text (fill-in *head* kind) body)
                    :wanted (mapcar #'princ-to-string
                                    (append (list old written)
                                            (when (keeper-may-change keeper)
                                              (list written))))))))

(defun write-program (seed)
  (let* ((source (make-chance seed))
         (kind (choose source *kinds*)))
    (funcall (choose-one-of source #'write-handed-value #'write-kept-value) source kind)))
