;;;; The instructions for lanes that are compared, each with the Ves value that makes it.

(in-package :arm64-encodings)

(defun list-widths (kind)
  (if (eq kind :all)
      *all-widths*
      *short-widths*))

(defun name-letter (width)
  (rest (assoc width *lane-letters*)))

(defun name-lanes (width &optional (is-whole t))
  "Such as 16b, or 4h for the half of a register."
  (format nil "~D~A" (floor (if is-whole 16 8) width) (name-letter width)))

(defun spell-code (code to first &optional (second 0))
  (format nil "Encoder::registers(LaneCodes::~A, ~D, ~D, ~D)" code to first second))

(defun add-same-width-cases (name word width is-whole)
  (let ((form (name-lanes width is-whole))
        (code (format nil "~A(~A, ~D)" (if is-whole "whole" "half") name width)))
    (loop for (to first second) in '((0 1 2) (31 30 29) (7 16 23))
          do (add-case (format nil "~A v~D.~A, v~D.~A, v~D.~A" word to form first form second form)
                       (spell-code code to first second)))))

(defun add-cases-of-two-sources ()
  (loop for (name word kind) in *codes-of-two*
        do (dolist (width (list-widths kind))
             (add-same-width-cases name word width t)

             (when (< width 8)
               (add-same-width-cases name word width nil))))

  (loop for (name word) in *logic-codes*
        do (add-case (format nil "~A v3.16b, v17.16b, v30.16b" word)
                     (spell-code (format nil "logic(~A)" name) 3 17 30))))

(defun add-cases-of-one-source ()
  (loop for (text code to first) in *single-codes*
        do (add-case text (spell-code code to first)))

  (loop for (name word kind end) in *codes-of-one*
        do (dolist (width (list-widths kind))
             (let ((form (name-lanes width)))
               (add-case (format nil "~A v9.~A, v22.~A~A" word form form end)
                         (spell-code (format nil "whole(~A, ~D)" name width) 9 22))))))

(defun add-narrowing-cases (width is-high)
  (let ((narrow (name-lanes width is-high))
        (wide (name-lanes (* width 2)))
        (end (if is-high "2" "")))
    (loop for (name word) in *narrowing-codes*
          do (add-case (format nil "~A~A v9.~A, v22.~A" word end narrow wide)
                       (spell-code (format nil "of_half(~A, ~D, ~A)"
                                           name width (spell-truth is-high))
                                   9 22)))))

(defun add-widening-cases (width is-high)
  "Products, sums with one half and the widening of one."
  (let ((narrow (name-lanes width is-high))
        (wide (name-lanes (* width 2)))
        (end (if is-high "2" ""))
        (high (spell-truth is-high)))
    (loop for (name word) in *product-codes*
          do (add-case (format nil "~A~A v9.~A, v22.~A, v5.~A" word end wide narrow narrow)
                       (spell-code (format nil "of_half(~A, ~D, ~A)" name width high) 9 22 5)))

    (loop for (name word) in *sums-with-half*
          do (add-case (format nil "~A~A v9.~A, v22.~A, v5.~A" word end wide wide narrow)
                       (spell-code (format nil "of_half(~A, ~D, ~A)" name width high) 9 22 5)))

    (loop for (is-signed word) in '((t "sxtl") (nil "uxtl"))
          do (add-case (format nil "~A~A v9.~A, v22.~A" word end wide narrow)
                       (spell-code (format nil "widen(~D, ~A, ~A)"
                                           width (spell-truth is-signed) high)
                                   9 22)))))

(defun add-narrowing-by-number-cases (width is-high)
  (let ((narrow (name-lanes width is-high))
        (wide (name-lanes (* width 2)))
        (end (if is-high "2" "")))
    (dolist (by (list 1 (* width 4) (* width 8)))
      (loop for (name word) in *narrowing-by-number-codes*
            do (add-case (format nil "~A~A v9.~A, v22.~A, #~D" word end narrow wide by)
                         (spell-code (format nil "shift_of_half(~A, ~D, ~D, ~A)"
                                             name width by (spell-truth is-high))
                                     9 22))))))

(defun add-cases-of-two-widths ()
  (dolist (width *short-widths*)
    (loop for (name word) in *codes-of-pairs*
          do (add-case (format nil "~A v9.~A, v22.~A"
                               word (name-lanes (* width 2)) (name-lanes width))
                       (spell-code (format nil "whole(~A, ~D)" name width) 9 22)))

    (dolist (is-high '(nil t))
      (add-narrowing-cases width is-high)
      (add-widening-cases width is-high)
      (add-narrowing-by-number-cases width is-high))))

(defun add-cases-by-number ()
  (dolist (width *all-widths*)
    (let ((form (name-lanes width)))
      (dolist (by (list 1 (* width 4) (1- (* width 8))))
        (loop for (name word) in *codes-by-number*
              do (add-case (format nil "~A v9.~A, v22.~A, #~D" word form form by)
                           (spell-code (format nil "shift(~A, ~D, ~D)" name width by) 9 22)))))))

(defun add-cases-across ()
  (loop for (width is-whole) in '((1 t) (1 nil) (2 t) (2 nil) (4 t))
        do (loop for (name word) in *codes-across*
                 do (add-case (format nil "~A ~A3, v28.~A"
                                      word (name-letter width) (name-lanes width is-whole))
                              (spell-code (format nil "of_half(~A, ~D, ~A)"
                                                  name width (spell-truth is-whole))
                                          3 28)))))

(defun add-cases-beside-general-registers ()
  (loop for (width . letter) in *lane-letters*
        for general = (if (= width 8) "x" "w")
        for signed-word = (if (= width 8) "umov" "smov")
        do (add-case (format nil "mov v5.~A[0], ~A29" letter general)
                     (spell-code (format nil "put_first(~D)" width) 5 29))
           (add-case (format nil "dup v5.~A, ~A29" (name-lanes width) general)
                     (spell-code (format nil "spread_general(~D)" width) 5 29))
           (add-case (format nil "mov ~A5, v29.~A[0]" letter letter)
                     (spell-code (format nil "only_first(~D)" width) 5 29))
           (add-case (format nil "umov ~A29, v5.~A[0]" general letter)
                     (spell-code (format nil "take_first(~D, false)" width) 29 5))
           (add-case (format nil "~A x29, v5.~A[0]" signed-word letter)
                     (spell-code (format nil "take_first(~D, true)" width) 29 5))))

(defun spread-over-register (value width)
  "The value in every lane of so many bytes."
  (loop for start from 0 below 64 by (* width 8)
        sum (ash value start)))

(defun spell-pattern (value)
  (format nil "LanePatterns::fixed_code(~A) | 6" (spell-hex value)))

(defun add-moved-pattern (word end value width)
  (add-case (format nil "~A ~A" word end)
            (spell-pattern (spread-over-register value width))))

(defun add-moved-patterns (byte)
  (loop for (width places) in '((2 (0 8)) (4 (0 8 16 24)))
        do (dolist (place places)
             (let ((value (ash byte place))
                   (ones (1- (ash 1 (* width 8))))
                   (end (format nil "v6.~A, #~D, lsl #~D" (name-lanes width) byte place)))
               (add-moved-pattern "movi" end value width)
               (add-moved-pattern "mvni" end (logxor value ones) width))))

  (dolist (place '(8 16))
    (let ((value (logior (ash byte place) (1- (ash 1 place))))
          (end (format nil "v6.4s, #~D, msl #~D" byte place)))
      (add-moved-pattern "movi" end value 4)
      (add-moved-pattern "mvni" end (logxor value #xFFFFFFFF) 4))))

(defun add-pattern-cases ()
  (dolist (byte '(0 1 #x64 #x80 #xFE #xFF))
    (add-case (format nil "movi v6.16b, #~D" byte)
              (spell-pattern (spread-over-register byte 1))))

  (dolist (byte '(1 #x64 #x80 #xFE))
    (add-moved-patterns byte))

  (dolist (value '(#xFF #xFF00FF0000FFFFFF #xFFFFFFFF00000000))
    (add-case (format nil "movi v6.2d, #~A" (spell-hex value))
              (spell-pattern value)))

  ;; No single instruction makes these.
  (dolist (value (list #x1234 #x0102030405060708 (spread-over-register #x0123 2)
                       (spread-over-register #x10002 4) (ash 1 63)))
    (add-case ".word 0" (format nil "LanePatterns::fixed_code(~A)" (spell-hex value)))))

(defun spell-way (size is-load)
  (format nil "LaneAccess::Way { bytes = ~D, is_load = ~A }" size (spell-truth is-load)))

(defun spell-access (code to first)
  (format nil "Encoder::registers(LaneAccess::~A, ~D, ~D, 0)" code to first))

(defun add-accesses-of-size (size letter is-load word near-word)
  (let ((way (spell-way size is-load)))
    (dolist (distance (list 0 size (* 4095 size)))
      (add-case (format nil "~A ~A11, [x12, #~D]" word letter distance)
                (spell-access (format nil "at(~A, ~D)" way distance) 11 12)))

    (dolist (distance '(-256 -1))
      (add-case (format nil "~A ~A11, [x12, #~D]" near-word letter distance)
                (spell-access (format nil "at(~A, ~A)" way (spell-hex (take-low-word distance)))
                              11 12)))

    (add-case (format nil "~A ~A11, [x12], #~D" word letter size)
              (spell-access (format nil "stepping(~A, ~D)" way size) 11 12))))

(defun add-single-access-cases ()
  (loop for (size . letter) in (append *lane-letters* '((16 . "q")))
        do (loop for (is-load word near-word) in '((t "ldr" "ldur") (nil "str" "stur"))
                 do (add-accesses-of-size size letter is-load word near-word))))

(defun add-pair-access-cases ()
  (loop for (is-load word) in '((t "ldp") (nil "stp"))
        for way = (spell-way 16 is-load)
        do (dolist (distance '(-1024 -16 0 32 1008))
             (let ((low (spell-hex (take-low-word distance))))
               (add-case (format nil "~A q4, q21, [x16, #~D]" word distance)
                         (spell-access (format nil "pair_at(~A, 21, ~A)" way low) 4 16))
               (add-case (format nil "~A q4, q21, [x16], #~D" word distance)
                         (spell-access (format nil "pair_stepping(~A, 21, ~A)" way low) 4 16))))))

(defun add-reach-cases ()
  "Whether an access reaches a distance. The answer is the word itself."
  (loop for (size distance holds) in '((16 65520 1) (16 65536 0) (16 8 1) (16 264 0) (1 4095 1)
                                       (1 4096 0) (8 -256 1) (8 -257 0))
        do (add-case (format nil ".word ~D" holds)
                     (format nil "told(LaneAccess::reaches(~D, ~A))"
                             size (spell-hex (take-low-word distance)))))

  (loop for (distance holds) in '((1008 1) (1024 0) (8 0) (-1024 1) (-1040 0))
        do (add-case (format nil ".word ~D" holds)
                     (format nil "told(LaneAccess::pair_reaches(~A))"
                             (spell-hex (take-low-word distance))))))

(defun add-lane-cases ()
  (add-cases-of-two-sources)
  (add-cases-of-one-source)
  (add-cases-of-two-widths)
  (add-cases-by-number)
  (add-cases-across)
  (add-cases-beside-general-registers)
  (add-pattern-cases)
  (add-single-access-cases)
  (add-pair-access-cases)
  (add-reach-cases))
