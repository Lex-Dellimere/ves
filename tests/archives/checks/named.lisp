;;;; Functions of C that have another name in Ves, and the names that are refused.

(in-package :ves-archives)

(defparameter *named*
  "extern c \"libvendor.a\" {
    hal_delay(value: u32) = u32 $ {
        name \"HAL_Delay\"
        stack 128
    }

    start_vendor(value: u32) = u32 $ {
        name \"vendorInit\"
        stack 128
    }

    take_one(value: u32) = u32 $ {
        name \"take\"
        stack 128
    }
}

reactor Main {
    owns out: Stdout = stdout

    on start {
        Show::unsigned(out, validate(hal_delay(5)))
        Show::unsigned(out, validate(start_vendor(6)))
        Show::unsigned(out, validate(take_one(7)))
        Show::line(out)
        Linux::exit(0)
    }
}
")

(defparameter *named-in-c*
  (glue "unsigned HAL_Delay(unsigned v) { return v * 3; }"
        " unsigned vendorInit(unsigned v) { return HAL_Delay(v) + 1; }"
        " unsigned take(unsigned v) { return v + 100; }"))

(defun list-misnamed ()
  "Each change of that program, with the code and message that it gives."
  (let ((line-end (format nil "~%        ")))
    (list
     (list "named_not_at_all" (format nil "name \"HAL_Delay\"~A" line-end) ""
           "V0807" "no function hal_delay")
     (list "named_as_no_other" "\"HAL_Delay\"" "\"HAL_Wait\"" "V0807" "no function HAL_Wait")
     (list "named_with_a_space" "\"HAL_Delay\"" "\"HAL Delay\"" "V0423"
           "the name that the function has")
     (list "named_with_a_number" "\"HAL_Delay\"" "5" "V0423" "the name that the function has")
     (list "named_with_nothing" "\"HAL_Delay\"" "\"\"" "V0423" "the name that the function has")
     (list "named_twice" "name \"HAL_Delay\""
           (format nil "name \"HAL_Delay\"~Aname \"HAL_Wait\"" line-end)
           "V0422" "name stands twice")
     (list "named_with_a_capital" "hal_delay(value" "HAL_Delay(value" "V0112"
           "name tells the one in C")
     (list "named_by_a_keyword" "take_one(value" "take(value" "V0111" "name tells the one in C")
     (list "named_beside_a_wrong_entry" "name \"HAL_Delay\""
           (format nil "name \"HAL_Delay\"~Acycles 9" line-end)
           "V0423" "cycles has no meaning"))))

(defun prepare-named-folder (name)
  (let ((folder (prepare-folder name)))
    (write-archive folder (compile-sources folder (list (list "a.c" *named-in-c*)) *plain*))
    (write-main folder *named*)
    (replace-listed folder "hal_delay, start_vendor, take_one")

    folder))

(defun check-names-in-c ()
  (when (is-wanted "named_in_c")
    (expect-output "named_in_c"
                   (prepare-named-folder "named_in_c")
                   (format nil "15 19 107 ~%")))

  (loop for (name part other code message) in (list-misnamed)
        do (when (is-wanted name)
             (let ((folder (prepare-named-folder name)))
               (write-main folder (replace-first *named* part other))
               (expect-refusal name folder message code)))))
