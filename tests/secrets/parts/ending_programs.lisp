;;;; Random programs with code behind an exit, an endless call or a ret, some of it on secrets.

(defpackage :ending-programs
  (:use :cl :ves-base :ves-base/seeded-random :more-random)
  (:import-from :routines #:join-lines #:indent-lines)
  (:export #:write-ending-program))

(in-package :ending-programs)

(defparameter *most-functions* 4)

(defparameter *deepest-choice* 2)

(defparameter *helpers* "use Show

type Pair: record {
    one: u64
    rest: [u8; SIZE]
}

grown(left: u32, pair: Pair) = Pair {
    when left {
        0 -> ret pair
        _ -> none
    }

    var next: Pair = pair
    next.one = pair.one +% 1
    grown(left - 1, next)
} $ {
    decreases left
}

hidden(left: u8, key: secret u32, other: secret u32) = secret u32 {
    when left {
        0 -> key ^ other
        _ -> hidden(left - 1, (key *% 31) +% other, key)
    }
} $ {
    decreases left
}

stirred(key: secret u32) = secret u32 {
    var words: secret [u32; COUNT] = map(0..LAST, (index) -> key +% (index as u32))
    for index in 0..LAST {
        words[index] = words[index] *% 0x0100_0193
    }

    for word in words, reduce sum: secret u32 = 0 {
        sum ^ word
    }
}

totalled(start: u32) = u32 {
    words: [u32; COUNT] = map(0..LAST, (index) -> start *% (index as u32))
    for word in words, reduce sum: u32 = 0 {
        sum +% word
    }
}

ended(out: Stdout, code: u8) = never {
    _ = out
    Linux::exit(code)
}

endless(out: Stdout, n: u32) = never {
    Show::unsigned(out, n)
    when n % 5 {
        0 -> Linux::exit(4)
        _ -> endless(out, n +% 1)
    }
} $ {
    depth 9
}

totalled_of(out: Stdout, n: u32) = u32 {
    _ = out
    totalled(n)
}

")

(defparameter *reactor-head* "reactor Main {
    owns out: Stdout = stdout
    owns given: Arguments = arguments

    on start {
        n = wrap(Show::argument(given, 1), u32)
")

(defstruct writer
  "The functions are the texts of those that the program has so far."
  source
  (name-count 0)
  (functions (make-array *most-functions* :fill-pointer 0)))

(defun make-name (writer)
  (format nil "v~d" (incf (writer-name-count writer))))

(defun draw-secret (source)
  "A call that gives a secret word."
  (let ((form (draw-below source 4))
        (number (draw-range source 1 900)))
    (ecase form
      (0 (format nil "hidden(~d, n, ~d)" (draw-below source 9) number))
      (1 (format nil "stirred(n +% ~d)" number))
      (2 (format nil "stirred(hidden(~d, ~d, n))" (draw-below source 5) number))
      (3 (format nil "hidden(3, stirred(~d), n)" number)))))

(defun print-growth (name rounds)
  (list (format nil "~a = grown(n % ~d, Pair { one = 2, rest = ~a })"
                name rounds "map(0..EDGE, (index) -> index as u8)")
        (format nil "Show::unsigned(out, ~a.one)" name)
        (format nil "Show::unsigned(out, sum(~a.rest))" name)))

(defun draw-statement (writer)
  "The lines of a statement that prints something."
  (let* ((source (writer-source writer))
         (form (draw-below source 6))
         (name (make-name writer)))
    (ecase form
      (0 (list (format nil "Show::unsigned(out, declassify(~a))" (draw-secret source))))
      (1 (list (format nil "Show::unsigned(out, totalled(n +% ~d))" (draw-below source 99))))
      (2 (print-growth name (draw-range source 2 9)))
      (3 (list (format nil "~a: u32 = declassify(~a) % 7" name (draw-secret source))
               (format nil "Show::unsigned(out, ~a)" name)))
      (4 (list (format nil "Show::unsigned(out, (n *% ~d) as u64)" (draw-range source 1 99))))
      (5 (list (format nil "Show::unsigned(out, ~a(out, n))" (choose-function writer)))))))

(defun draw-end (source is-in-function)
  "A line behind which nothing runs. In a function it is a ret half of the time."
  (let* ((ends (list "Linux::exit(CODE)" "ended(out, CODE)" "endless(out, n)"))
         (ret (when is-in-function
                (format nil "ret n +% ~d" (draw-below source 50))))
         (chosen (choose source (if ret (append ends (list ret ret ret)) ends))))
    (replace-text chosen "CODE" (format nil "~d" (draw-below source 3)))))

(defun draw-choice (writer is-in-function depth)
  "Lines that run for some of the numbers only."
  (let ((divisor (draw-range (writer-source writer) 2 5)))
    (append (list (format nil "when n % ~d {" divisor)
                  "    0 -> {")
            (split-text (indent-lines (draw-lines writer is-in-function (1+ depth)) 2)
                        (string #\Newline))
            (list "    }" "    _ -> none" "}"))))

(defun draw-lines (writer is-in-function &optional (depth 0))
  (let ((source (writer-source writer)))
    (loop repeat (draw-range source 1 4)
          append (if (and (< depth *deepest-choice*) (is-chosen source 0.3d0))
                     (draw-choice writer is-in-function depth)
                     (draw-statement writer))
          when (is-chosen source 0.3d0)
            collect (draw-end source is-in-function))))

(defun choose-function (writer)
  "The name of a new function, or of a fixed one when there are enough."
  (let ((functions (writer-functions writer)))
    (if (= (length functions) *most-functions*)
        "totalled_of"
        (let* ((place (vector-push "" functions))
               (name (format nil "part_~d" place))
               (lines (draw-lines writer t)))
          (setf (aref functions place)
                (format nil "~a(out: Stdout, n: u32) = u32 {~%~a~%    n +% 1~%}~%~%"
                        name (indent-lines lines 1)))

          name))))

(defun draw-reactor-lines (writer)
  "Most programs have lines behind their last exit too."
  (append (draw-lines writer nil)
          (list "Linux::exit(0)")
          (when (is-chosen (writer-source writer) 0.6d0)
            (draw-lines writer nil))))

(defun fill-sizes (text count size)
  "Puts numbers in the place of the words for the lengths of the two lists."
  (loop for (word number) in (list (list "COUNT" count)
                                   (list "LAST" (1- count))
                                   (list "SIZE" size)
                                   (list "EDGE" (1- size)))
        do (setf text (replace-text text word (format nil "~d" number)))
        finally (return text)))

(defun write-ending-program (seed)
  (let* ((source (make-chance seed))
         (writer (make-writer :source source))
         (lines (draw-reactor-lines writer))
         (count (choose-one-of source 4 7 16 33))
         (size (choose-one-of source 3 8 20 40)))
    (fill-sizes (format nil "~a~a~a~a~%    }~%}~%"
                        *helpers*
                        (join-texts (coerce (writer-functions writer) 'list))
                        *reactor-head*
                        (indent-lines lines 2))
                count
                size)))
