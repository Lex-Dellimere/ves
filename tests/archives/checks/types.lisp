;;;; The types that may pass to C, and numbers that go through C and come back.

(in-package :ves-archives)

(defparameter *passed*
  '(("a_ranged_change" "(change value: Part) = none" "is no parameter this compiler hands to C")
    ("a_bool_change" "(change value: bool) = none" "is no parameter this compiler hands to C")
    ("a_record_with_a_rule" "(change value: Pair) = none" "is no parameter")
    ("a_float" "(value: f32) = none" "is no parameter this compiler hands to C")
    ("a_secret" "(value: secret u32) = none" "holds a secret")
    ("a_ranged_result" "(value: u32) = Part" "is no type this compiler takes back from C")
    ("a_float_result" "(value: u32) = f32" "is no type this compiler takes back from C")
    ("a_record_result" "(value: u32) = Plain" "is no type this compiler takes back from C")))

(defparameter *values*
  '(("Part" . "5") ("bool" . "true") ("f32" . "1.5") ("u32" . "5")
    ("Pair" . "Pair { first = 1, is_second = true }")))

(defparameter *passing-types*
  "type Part: u32 ? 0..9

type Plain: record {
    first: u32
    second: u16
}

type Pair: record {
    first: u32
    is_second: bool
}

")

(defun write-passing (types shape body)
  "A program that calls vendor_first of a shape with a body."
  (format nil "~Aextern c \"libvendor.a\" {
    vendor_first~A $ {
        stack 128
    }
}

reactor Main {
    on start {
        ~A
        Linux::exit(0)
    }
}
"
          types shape body))

(defun write-passed-body (shape)
  "The lines that hand a value of the shape's parameter to C."
  (let* ((closing (position #\) shape))
         (kind (second (split-text (subseq shape 1 closing) ": ")))
         (word (first (last (split-words kind))))
         (call (if (contains "none" shape)
                   "vendor_first(held)"
                   "_ = vendor_first(held)"))
         (start (if (contains "change" shape) "var held: " "held: ")))
    (format nil "~A~A = ~A~%        ~A"
            start kind (cdr (assoc word *values* :test #'string=)) call)))

(defun check-refused-types ()
  (loop for (name shape message) in *passed*
        do (when (is-wanted name)
             (let ((folder (prepare-two name)))
               (write-main folder (write-passing *passing-types* shape (write-passed-body shape)))
               (drop-second folder)
               (expect-refusal name folder message)))))

(defparameter *keys* (format nil "type Keys: record {~%    a: u32~%    b: secret u32~%}~%"))

(defparameter *seen* (format nil "type Seen: record {~%    a: u32~%    b: untrusted u32~%}~%"))

(defparameter *token*
  "type Token: record {
    number: u32
} $ {
    linear
}

type Holder: record {
    count: u32
    token: Token
}
")

(defparameter *sealed*
  "module Making {
    type Made: record {
        a: u32
    } $ {
        public
        sealed
    }

    make() = Made {
        Made { a = 1 }
    } $ {
        public
    }
}
")

(defun list-inside-secrets ()
  "Each row holds a name, the types, the parameter, the value handed over and the message."
  (list
   (list "inside_a_view" "" "value: [secret u8; ..4]"
         "held: [secret u8; 4] = [1, 2, 3, 4]" "holds a secret")
   (list "inside_a_record" *keys* "value: Keys" "held: Keys = Keys { a = 1, b = 2 }"
         "holds a secret")
   (list "inside_a_list_in_a_record"
         (format nil "~A~%type Deep: record {~%    keys: [Keys; 1]~%}~%" *keys*)
         "value: [Deep; ..1]"
         "held: [Deep; 1] = [Deep { keys = [Keys { a = 1, b = 2 }] }]"
         "holds a secret")
   (list "inside_a_changed_record" *keys* "change value: Keys"
         "var held: Keys = Keys { a = 1, b = 2 }" "holds a secret")))

(defun list-inside-others ()
  (list
   (list "inside_with_one_owner" *token* "take value: Holder"
         "held: Holder = Holder { count = 1, token = Token { number = 2 } }"
         "is a capability, and C never holds one")
   (list "inside_from_outside" *seen* "value: Seen" "held: Seen = Seen { a = 1, b = 2 }"
         "holds a value from outside")
   (list "inside_from_outside_in_part" *seen* "change value: Seen"
         "var held: Seen = Seen { a = 1, b = 2 }" "holds values from outside beside others")
   (list "inside_a_sealed_one" *sealed* "change value: Making::Made"
         "var held: Making::Made = Making::make()" "is sealed")
   (list "inside_all_from_outside" "" "change value: [untrusted u8; ..4]"
         "var held: [untrusted u8; 4] = [1, 2, 3, 4]" nil)))

(defun check-part-of-type (name types parameter start message)
  (let ((folder (prepare-two name)))
    (when (starts-with "module" types)
      (write-text (path-in folder "src/making.ves") types)
      (setf types ""))

    (write-main folder (write-passing (format nil "~A~%" types)
                                      (format nil "(~A) = none" parameter)
                                      (format nil "~A~%        vendor_first(held)" start)))
    (drop-second folder)

    (if message
        (expect-refusal name folder message (if (contains "capability" message) "V0510" "V0807"))
        (let ((made (build-project folder)))
          (count-result name (has-succeeded made) (outcome-errors made))))))

(defun check-parts-of-types ()
  (loop for (name types parameter start message)
          in (append (list-inside-secrets) (list-inside-others))
        do (when (is-wanted name)
             (check-part-of-type name types parameter start message))))

;; A name, the shape in Ves, the body in C, the lines that call it and whether the build must stop.
(defparameter *kept*
  (list
   (list "an_old_number_through_c" "(value: u32) = u32" "return v + 1;"
         "
        kept = validate(vendor_first(Atomic::read(hits)))" t)
   (list "an_old_number_put_in_by_c" "(value: u32, change place: u32) = none" "*w = v + 1;"
         "
        vendor_first(Atomic::read(hits), kept)" t)
   (list "another_number_through_c" "(value: u32) = u32" "return v + 1;"
         "
        turns = turns +% 1
        kept = validate(vendor_first(turns))" nil)))

(defun write-keeping (shape lines)
  (format nil "hits: atomic u32 = 0

extern c \"libvendor.a\" {
    vendor_first~A $ {
        stack 128
    }
}

reactor Main {
    var kept: u32 = 0
    var turns: u32 = 0

    on every 1ms {~A
        turns = turns +% 1
    }

    on every 2ms {
        Atomic::write(hits, kept)
        turns = 0
    }
}

reactor Other {
    on every 3ms {
        Atomic::add(hits, 1)
    }
}
"
          shape lines))

(defun check-kept-number (name shape body lines must-stop)
  (let ((folder (prepare-folder name))
        (shape-in-c (if (contains "place" shape)
                        "void vendor_first(unsigned v, unsigned *w)"
                        "unsigned vendor_first(unsigned v)")))
    (write-archive folder (compile-sources folder
                                           (list (list "a.c" (format nil "~A { ~A }"
                                                                     shape-in-c body)))
                                           *plain*))
    (write-main folder (write-keeping shape lines))
    (drop-second folder)

    (let* ((made (build-project folder))
           (text (join-outputs made)))
      (count-result name
                    (if must-stop
                        (contains "error[V1513]" text)
                        (has-succeeded made))
                    (format nil "exit ~D ~A" (read-code made) text)))))

(defun check-numbers-through-c ()
  (loop for (name shape body lines must-stop) in *kept*
        do (when (is-wanted name)
             (check-kept-number name shape body lines must-stop))))
