;;;; Cases of loads and stores, one register and two.

(in-package :arm64-encodings)

(defun add-distance-cases (word wide-name access distance)
  "The three forms with a distance of 9 bits."
  (let ((low (spell-hex (take-low-word distance)))
        (rest-part "Encoder::registers(~A, 11, 12, 0)"))
    (add-case (format nil "~A ~A, [x12, #~D]"
                      (replace-text (replace-text word "ldr" "ldur") "str" "stur")
                      wide-name
                      distance)
              (format nil rest-part
                      (format nil "Encoder::unscaled_access(~A, ~A)" access low)))
    (add-case (format nil "~A ~A, [x12, #~D]!" word wide-name distance)
              (format nil rest-part
                      (format nil "Encoder::stepped_access(~A, ~A, true)" access low)))
    (add-case (format nil "~A ~A, [x12], #~D" word wide-name distance)
              (format nil rest-part
                      (format nil "Encoder::stepped_access(~A, ~A, false)" access low)))))

(defun add-indexed-cases (word wide-name access size is-scaled)
  (let ((places (if is-scaled (format nil " #~D" size) ""))
        (text (format nil "~A ~A, [x12, " word wide-name)))
    (flet ((add-form (end extend)
             (add-case (format nil "~A~A" text end)
                       (format nil "Encoder::registers(Encoder::indexed_access(~A, ~A, ~A), ~
                                    11, 12, 13)"
                               access extend (spell-truth is-scaled)))))
      (add-form (format nil "x13~A]" (if is-scaled (format nil ", lsl~A" places) ""))
                "LongExtend")
      (add-form (format nil "w13, uxtw~A]" places) "WordExtend")
      (add-form (format nil "w13, sxtw~A]" places) "SignedWordExtend"))))

(defun add-single-cases (word size is-load is-signed)
  (let ((wide-name (name-register 11 (or (= size 3) is-signed)))
        (access (format nil "access(~D, ~A, ~A)"
                        size (spell-truth is-load) (spell-truth is-signed))))
    (dolist (units '(0 1 4095))
      (add-case (format nil "~A ~A, [x12, #~D]" word wide-name (ash units size))
                (format nil "Encoder::registers(Encoder::near_access(~A, ~D), 11, 12, 0)"
                        access units)))

    (dolist (distance '(-256 -1 255))
      (add-distance-cases word wide-name access distance))

    (dolist (is-scaled *widths*)
      (unless (and (= size 0) is-scaled)
        (add-indexed-cases word wide-name access size is-scaled)))))

(defun add-pair-cases (size is-load is-signed word)
  (let ((is-wide (or (= size 3) is-signed))
        (access (format nil "access(~D, ~A, ~A)"
                        size (spell-truth is-load) (spell-truth is-signed))))
    (dolist (units '(-64 -1 0 63))
      (let ((low (spell-hex (take-low-word units)))
            (far (ash units size)))
        (loop for (place text) in (list (list "AtDistance" (format nil "[x3, #~D]" far))
                                        (list "BeforeStep" (format nil "[x3, #~D]!" far))
                                        (list "AfterStep" (format nil "[x3], #~D" far)))
              do (add-case (format nil "~A ~A, ~A, ~A"
                                   word
                                   (name-register 1 is-wide)
                                   (name-register 2 is-wide)
                                   text)
                           (format nil "Encoder::registers(Encoder::pair_access(~A, ~A, ~A, 2), ~
                                        1, 3, 0)"
                                   access place low)))))))

(defun add-memory-cases ()
  (loop for size below 4
        for store-word in '("strb" "strh" "str" "str")
        for load-word in '("ldrb" "ldrh" "ldr" "ldr")
        for signed-word in '("ldrsb" "ldrsh" "ldrsw" nil)
        do (add-single-cases store-word size nil nil)
           (add-single-cases load-word size t nil)

           (when signed-word
             (add-single-cases signed-word size t t)))

  (loop for (size is-load is-signed word) in '((2 nil nil "stp") (2 t nil "ldp")
                                               (2 t t "ldpsw") (3 nil nil "stp")
                                               (3 t nil "ldp"))
        do (add-pair-cases size is-load is-signed word)))
