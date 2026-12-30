;;;; Programs at the limits of the compiler: run_limits.lisp [part of a name] [--show].

(load (merge-pathnames "lisp/load.lisp" *load-truename*))

(defpackage :run-limits
  (:use :cl :ves-base :ves-base/patterns :ves-tests))

(in-package :run-limits)

;;; What a program is made of.

(defstruct limit
  name
  maker
  size
  want
  (level "Errors")
  (target "LinuxX86_64")
  (seconds 60))

(defun join-lines (&rest parts)
  "The texts and lists of texts as one text, each on a line of its own."
  (with-output-to-string (stream)
    (labels ((add (part)
               (if (listp part)
                   (mapc #'add part)
                   (format stream "~A~%" part))))
      (mapc #'add parts))))

(defun repeat-lines (count maker &key (from 0))
  "The lines that the function gives for each number."
  (loop for index from from below (+ from count)
        collect (funcall maker index)))

(defun make-start (&rest lines)
  "A program that runs these lines once and ends."
  (join-lines "reactor Main {"
              "    on start {"
              (mapcar (lambda (line) (format nil "        ~A" line)) lines)
              "        Linux::exit(0)"
              "    }"
              "}"))

(defun make-log (expression &optional (type "u32"))
  "A program that logs the value of the expression."
  (make-start (format nil "outcome: ~A = ~A" type expression)
              "Log::info(\"{outcome}\")"))

;;; Many things of one kind.

(defun make-functions (size)
  (join-lines (repeat-lines size
                            (lambda (index)
                              (format nil "add_~D(value: u32) = u32 -> value +% ~D" index index)))
              "add_all(value: u32) = u32 {"
              "    var total: u32 = value"
              (repeat-lines size (lambda (index)
                                   (format nil "    total = add_~D(total)" index)))
              "    total"
              "}"
              (make-log "add_all(0)")))

(defun make-names (size)
  (join-lines "add_all(value: u32) = u32 {"
              "    name_0: u32 = value"
              (repeat-lines (1- size)
                            (lambda (index)
                              (format nil "    name_~D: u32 = name_~D +% ~D"
                                      index (1- index) index))
                            :from 1)
              (format nil "    name_~D" (1- size))
              "}"
              (make-log "add_all(0)")))

(defun make-long-function (size)
  (join-lines "add_all(value: u32) = u32 {"
              "    var total: u32 = value"
              (repeat-lines size (lambda (index)
                                   (format nil "    total = (total *% 3) +% ~D" index)))
              "    total"
              "}"
              (make-log "add_all(1)")))

(defun make-list-of-numbers (size)
  (join-lines (format nil "table: [u8; ~D] = [" size)
              (repeat-lines size (lambda (index)
                                   (format nil "    ~D," (mod index 251))))
              "]"
              (make-log (format nil "table[~D] as u32" (1- size)))))

(defun make-zeroed-list (size)
  (join-lines (format nil "table: [u8; ~D] $ {" size)
              "    zeroed"
              "}"
              "reactor Main {"
              (format nil "    owns held: [u8; ~D] = table" size)
              ""
              "    on start {"
              (format nil "        held[~D] = 7" (1- size))
              (format nil "        outcome: u8 = held[~D]" (1- size))
              "        Log::info(\"{outcome}\")"
              "        Linux::exit(0)"
              "    }"
              "}"))

(defun make-cases (size)
  (join-lines "type Kind: choice -> u16 {"
              (repeat-lines size (lambda (index) (format nil "    Case~D" index)))
              "}"
              "number_of(kind: Kind) = u32 {"
              "    when kind {"
              (repeat-lines size (lambda (index)
                                   (format nil "        Case~D -> ~D" index (* 3 index))))
              "    }"
              "}"
              (make-start (format nil "kind: Kind = Case~D" (1- size))
                          "outcome: u32 = number_of(kind)"
                          "Log::info(\"{outcome}\")")))

(defun make-only-cases (size)
  (join-lines "type Kind: choice -> u32 {"
              (repeat-lines size (lambda (index) (format nil "    Case~D" index)))
              "}"
              (make-start (format nil "kind: Kind = Case~D" (1- size))
                          "outcome: u32 = bits(kind, u32)"
                          "Log::info(\"{outcome}\")")))

(defun make-parameters (size)
  (join-lines "add_all("
              (repeat-lines size (lambda (index) (format nil "    value_~D: u32," index)))
              ") = u32 {"
              "    var total: u32 = 0"
              (repeat-lines size (lambda (index)
                                   (format nil "    total = total +% value_~D" index)))
              "    total"
              "}"
              "reactor Main {"
              "    on start {"
              "        outcome = add_all("
              (repeat-lines size (lambda (index) (format nil "            ~D," index)))
              "        )"
              "        Log::info(\"{outcome}\")"
              "        Linux::exit(0)"
              "    }"
              "}"))

(defun make-rows (size)
  (join-lines "number_of(value: u32) = u32 {"
              "    when value {"
              (repeat-lines (1- size) (lambda (index)
                                        (format nil "        ~D -> ~D" index (* 7 index))))
              "        _ -> 1"
              "    }"
              "}"
              (make-log (format nil "number_of(~D)" (- size 2)))))

(defun make-fields (size)
  (join-lines "type Many: record of u32 {"
              (repeat-lines size (lambda (index) (format nil "    field_~D" index)))
              "}"
              "many: Many = Many {"
              (repeat-lines size (lambda (index) (format nil "    field_~D = ~D," index index)))
              "}"
              (make-log (format nil "many.field_~D" (1- size)))))

(defun make-nested-rows (size)
  (let ((indent (lambda (depth) (make-string (* 4 (1+ depth)) :initial-element #\Space))))
    (join-lines "count_down(value: u32) = u32 {"
                (repeat-lines size (lambda (index)
                                     (format nil "~Awhen value {~%~A    ~D -> ~D~%~A    _ -> {"
                                             (funcall indent (* 2 index))
                                             (funcall indent (* 2 index))
                                             index
                                             (* 2 index)
                                             (funcall indent (* 2 index)))))
                "    1"
                (repeat-lines size (lambda (index)
                                     (declare (ignore index))
                                     (format nil "}~%}")))
                "}"
                (make-log (format nil "count_down(~D)" (1- size))))))

(defun make-parentheses (size)
  (join-lines (format nil "nested(value: u32) = u32 {~%    ~A~%}"
                      (with-output-to-string (stream)
                        (loop repeat size do (write-string "(1 +% (" stream))
                        (write-string "value" stream)
                        (loop repeat size do (write-string "))" stream))))
              (make-log "nested(1)")))

(defun make-long-line (size)
  (join-lines (format nil "line: text = \"~A\"" (make-string size :initial-element #\a))
              (make-log "length(line) as u32")))

(defun make-long-name (size)
  (let ((name (make-string size :initial-element #\a)))
    (join-lines (format nil "~A(value: u32) = u32 -> value +% 1" name)
                (make-log (format nil "~A(1)" name)))))

(defun make-long-sum (size)
  (join-lines "add_all(value: u32) = u32 {"
              (format nil "    ~{~A~^ +% ~}"
                      (cons "value" (loop for index from 1 below size collect index)))
              "}"
              (make-log "add_all(0)")))

(defun make-files (size)
  (cons (cons "src/main.ves"
              (join-lines (repeat-lines size (lambda (index) (format nil "use Part~D" index)))
                          "add_all(value: u32) = u32 {"
                          "    var total: u32 = value"
                          (repeat-lines size
                                        (lambda (index)
                                          (format nil "    total = Part~D::add(total)" index)))
                          "    total"
                          "}"
                          (make-log "add_all(0)")))
        (loop for index below size
              collect (cons (format nil "src/part~D.ves" index)
                            (join-lines (format nil "module Part~D {" index)
                                        (format nil "    add(value: u32) = u32 {~%~
        value +% ~D" index)
                                        "    } $ {"
                                        "        public"
                                        "    }"
                                        "}")))))

(defun sum-below (count)
  (/ (* count (1- count)) 2))

(defun list-size-limits ()
  (list
   (list "functions" #'make-functions 2000 #'sum-below)
   (list "names_in_a_function" #'make-names 5000 #'sum-below)
   (list "long_function" #'make-long-function 20000 #'expect-long-function)
   (list "list_of_numbers" #'make-list-of-numbers 100000 (format nil "logs ~D" (mod 99999 251)))
   (list "zeroed_list" #'make-zeroed-list 1000000 "logs 7")
   (list "cases_with_rows" #'make-cases 500 "logs 1497")
   (list "cases" #'make-only-cases 16000 "logs 15999")
   (list "parameters" #'make-parameters 200 #'sum-below)
   (list "rows" #'make-rows 4000 (format nil "logs ~D" (* 7 3998)))
   (list "fields" #'make-fields 1000 "logs 999")
   (list "nested_rows" #'make-nested-rows 64 "logs 126")
   (list "parentheses" #'make-parentheses 64 "logs 65")
   (list "long_line" #'make-long-line 60000 "logs 60000")
   (list "long_name" #'make-long-name 100000 "logs 2")
   (list "long_sum" #'make-long-sum 200 #'sum-below)
   (list "files" #'make-files 300 #'sum-below)))

;;; What the programs log, worked out here.

(defun wrap-word (number)
  (ldb (byte 32 0) number))

(defun fold-steps (count start step)
  "The number after so many steps, each of which gets the number and its index."
  (loop with total = start
        for index below count
        do (setf total (wrap-word (funcall step total index)))
        finally (return total)))

(defun expect-long-function (size)
  (fold-steps size 1 (lambda (total index) (+ (* 3 total) index))))

(defun expect-secret-steps (size)
  (fold-steps size 0 (lambda (state index) (* 3 (logxor state index)))))

(defun expect-call-chain (size)
  (wrap-word (* size (expt 3 (1- size)))))

(defun expect-many-loops (size)
  (fold-steps size 0 (lambda (total index)
                       (loop for step from 1 to (+ 2 (mod index 5))
                             do (setf total (wrap-word (+ (* 3 total) step)))
                             finally (return total)))))

(defun mix-parts (parts step)
  "One round of the loop over the vars that all live."
  (let ((size (length parts)))
    (dotimes (index size)
      (setf (aref parts index)
            (wrap-word (+ (aref parts index) (aref parts (mod (1+ index) size))))))

    (setf (aref parts 0) (wrap-word (+ (aref parts 0) step)))))

(defun expect-live-vars (size)
  (let ((parts (coerce (loop for index below size collect index) 'vector)))
    (loop for step from 1 to 3
          do (mix-parts parts step))

    (wrap-word (reduce #'+ parts))))

(defun expect-rows-over-names (size)
  (fold-steps size 0 (lambda (total index)
                       (let ((name (wrap-word (+ total index))))
                         (if (zerop (mod name 3))
                             (+ total name)
                             (1+ total))))))

(defun expect-loops-over-names (size)
  (fold-steps size 0 (lambda (total index)
                       (loop with name = (wrap-word (+ total index))
                             for step from 1 to 3
                             do (setf name (wrap-word (+ name step))
                                      total (wrap-word (+ total name)))
                             finally (return total)))))

(defun expect-items-under-tests (size)
  (fold-steps size 0 (lambda (total index)
                       (if (= (mod total 5) (mod index 5))
                           (+ total (mod index 64))
                           (+ total (mod (* 7 index) 64))))))
;;; Checks whose tables or rounds may run out.

(defparameter *atomic-head*
  "hits: atomic u32 = 0

interrupt usart3 {
    Atomic::add(hits, 1)
} $ {
    priority 0
}")

(defun make-kept-reader (before next)
  "A reaction that writes from the number of its former run, and then reads again."
  (join-lines "reactor Main {"
              "    var old: u32 = 0"
              ""
              "    on every 5ms {"
              before
              (format nil "        old = ~A" next)
              "    }"
              "}"))

(defun make-old-parameter (size)
  "The old number is the last of the parameters."
  (join-lines *atomic-head*
              "put("
              (repeat-lines (1- size) (lambda (index) (format nil "    value_~D: u32," index)))
              "    next: u32,"
              ") = none {"
              "    var total: u32 = 0"
              (repeat-lines (1- size)
                            (lambda (index) (format nil "    total = total +% value_~D" index)))
              "    Log::info(\"{total}\")"
              "    Atomic::write(hits, next)"
              "}"
              (make-kept-reader (list "        put("
                                      (repeat-lines (1- size)
                                                    (lambda (index)
                                                      (format nil "            ~D," index)))
                                      "            old,"
                                      "        )")
                                "Atomic::read(hits)")))

(defun make-old-through-returns (size)
  "The old number comes back through a chain of functions, the caller before the called."
  (join-lines *atomic-head*
              (make-kept-reader "        Atomic::write(hits, old)" "look_0()")
              (repeat-lines (1- size)
                            (lambda (index)
                              (format nil "look_~D() = u32 -> look_~D() +% 1" index (1+ index))))
              (format nil "look_~D() = u32 -> Atomic::read(hits)" (1- size))))

(defun make-old-through-returns-below (size)
  "The same chain, the called before the caller."
  (join-lines *atomic-head*
              "look_0() = u32 -> Atomic::read(hits)"
              (repeat-lines (1- size)
                            (lambda (index)
                              (format nil "look_~D() = u32 -> look_~D() +% 1" index (1- index)))
                            :from 1)
              (make-kept-reader "        Atomic::write(hits, old)"
                                (format nil "look_~D()" (1- size)))))

(defun make-old-through-parameters (size)
  "The old number goes down through a chain of functions."
  (join-lines *atomic-head*
              (make-kept-reader "        put_0(old)" "Atomic::read(hits)")
              (repeat-lines (1- size)
                            (lambda (index)
                              (format nil "put_~D(next: u32) = none -> put_~D(next +% 1)"
                                      index (1+ index))))
              (format nil "put_~D(next: u32) = none -> Atomic::write(hits, next)" (1- size))))

(defun make-old-through-vars (size)
  "The old number moves on by one var in each run."
  (join-lines *atomic-head*
              "reactor Main {"
              (repeat-lines size (lambda (index) (format nil "    var old_~D: u32 = 0" index)))
              ""
              "    on every 5ms {"
              (format nil "        Atomic::write(hits, old_~D)" (1- size))
              (repeat-lines (1- size)
                            (lambda (index)
                              (format nil "        old_~D = old_~D"
                                      (- size index 1) (- size index 2))))
              "        old_0 = Atomic::read(hits)"
              "    }"
              "}"))

(defun make-old-that-picks (size)
  "The old number picks the next one, and much code lies in one of the two rows."
  (join-lines *atomic-head*
              "other: atomic u32 = 0"
              (make-kept-reader
               (list "        next: u32 = when old > 5 {"
                     "            true -> 1"
                     "            false -> {"
                     "                var total: u32 = Atomic::read(other)"
                     (repeat-lines size
                                   (lambda (index)
                                     (format nil "                when total > ~D {~%~
                    true -> total = total / ~D~%                    ~
false -> total = total +% 1~%                }" (+ 3 index) (+ 2 index))))
                     "                Log::info(\"{total}\")"
                     "                2"
                     "            }"
                     "        }"
                     "        Atomic::write(hits, next)")
               "Atomic::read(hits)")))

(defun make-old-that-decides (size)
  "Many early ends decide many writes, and an old number decides the last one."
  (join-lines *atomic-head*
              "other: atomic u32 = 0"
              (make-kept-reader
               (list "        given = Atomic::read(other)"
                     (repeat-lines size
                                   (lambda (index)
                                     (format nil "        when given == ~D {~%            ~
true -> ret~%            false -> none~%        }" (1+ index))))
                     (repeat-lines size
                                   (lambda (index)
                                     (format nil "        Atomic::write(hits, ~D)" index)))
                     "        when old > 5 {"
                     "            true -> Atomic::write(hits, 0)"
                     "            false -> none"
                     "        }")
               "Atomic::read(hits)")))

(defun make-commit-chain (size)
  "Each run of the reaction commits, through a chain of functions."
  (join-lines "use Journal"
              ""
              "type Kept: journal in flash version 1 {"
              "    count: u32 = 0"
              "} $ {"
              "    period 20s"
              "}"
              "keep_0(value: Kept, change place: Region) = none {"
              "    _ = Kept::commit(value, place)"
              "}"
              (repeat-lines (1- size)
                            (lambda (index)
                              (format nil "keep_~D(value: Kept, change place: Region) = none {~%~
    keep_~D(value, place)~%}" index (1- index)))
                            :from 1)
              "reactor Main {"
              "    owns place: Region = flash"
              "    var kept: Kept = Kept { count = 0 }"
              ""
              "    on start {"
              "        kept = Kept::recover(place)"
              "    }"
              ""
              "    on every 1s {"
              "        kept.count = kept.count +% 1"
              (format nil "        keep_~D(kept, place)" (1- size))
              "    }"
              "}"))

(defun make-torn-pair (size)
  "An interrupt changes both numbers, through a chain of functions."
  (join-lines "parts: atomic u32 = 0"
              "seconds: atomic u32 = 0"
              "step_0() = none {"
              "    Atomic::add(parts, 1)"
              "    Atomic::add(seconds, 1)"
              "}"
              (repeat-lines (1- size)
                            (lambda (index)
                              (format nil "step_~D() = none -> step_~D()" index (1- index)))
                            :from 1)
              "interrupt usart3 {"
              (format nil "    step_~D()" (1- size))
              "} $ {"
              "    priority 0"
              "}"
              "reactor Main {"
              "    var time: u32 = 0"
              ""
              "    on every 5ms {"
              "        time = (Atomic::read(seconds) *% 1000) +% Atomic::read(parts)"
              "        Log::info(\"{time}\")"
              "    }"
              "}"))

(defun make-joined-below (size)
  "Two numbers come together at the end of a chain of functions."
  (join-lines "parts: atomic u32 = 0"
              "seconds: atomic u32 = 0"
              "interrupt usart3 {"
              "    Atomic::add(parts, 1)"
              "    Atomic::add(seconds, 1)"
              "} $ {"
              "    priority 0"
              "}"
              "join_0(one: u32, two: u32) = u32 -> (one *% 1000) +% two"
              (repeat-lines (1- size)
                            (lambda (index)
                              (format nil "join_~D(one: u32, two: u32) = u32 -> join_~D(one, two)"
                                      index (1- index)))
                            :from 1)
              "reactor Main {"
              "    on every 5ms {"
              "        one = Atomic::read(seconds)"
              "        two = Atomic::read(parts)"
              (format nil "        whole = join_~D(one, two)" (1- size))
              "        Log::info(\"{whole}\")"
              "    }"
              "}"))

(defun make-built-types (size)
  "Types built one on another, with the rule at the first."
  (join-lines "type Kind0: u32 ? value % 2 == 0"
              (repeat-lines (1- size)
                            (lambda (index)
                              (format nil "type Kind~D: Kind~D" index (1- index)))
                            :from 1)
              "reactor Main {"
              "    owns given: Arguments = arguments"
              ""
              "    on start {"
              "        many: u32 = (wrap(Linux::argument_count(given), u32) / 100) +% 1"
              (format nil "        even: Kind~D = many as Kind~D" (1- size) (1- size))
              "        Log::info(\"{even}\")"
              "        Linux::exit(0)"
              "    }"
              "}"))

(defun make-built-lists (size)
  "The same with a list."
  (join-lines "type Kind0: [u8; 2] ? value[0] < value[1]"
              (repeat-lines (1- size)
                            (lambda (index)
                              (format nil "type Kind~D: Kind~D" index (1- index)))
                            :from 1)
              "reactor Main {"
              "    owns given: Arguments = arguments"
              ""
              "    on start {"
              "        many: u8 = wrap(Linux::argument_count(given), u8)"
              (format nil "        rising: Kind~D = [many +% 5, many]" (1- size))
              "        first = rising[0]"
              "        Log::info(\"{first}\")"
              "        Linux::exit(0)"
              "    }"
              "}"))

(defparameter *feather-build*
  "flash: Region = Region { start = 0x0800_0000, size = 1MiB }
sram: Region = Region { start = 0x2000_0000, size = 112KiB }

build: Project = Project {
    entry = \"src/main.ves\",
    board = FeatherF405,
    regions = [flash, sram],
    image = Image { format = ELF, region = flash },
    proof = Errors,
    faults = Restart { limit = 3, within = 1s, then = ResetBoard },
    watchdog = Watchdog { period = 500ms, requires = [~A] },
}
")

(defun make-watched-reactors (size)
  (list (cons "src/main.ves"
              (join-lines
               (repeat-lines size
                             (lambda (index)
                               (join-lines (format nil "reactor Part~D {" index)
                                           "    var count: u32 = 0"
                                           ""
                                           "    on every 100ms {"
                                           "        count = count +% 1"
                                           "    }"
                                           "}")))))
        (cons "build.ves"
              (format nil *feather-build*
                      (format nil "~{Part~D~^, ~}" (loop for index below size collect index))))))

(defun make-counters (size)
  "Functions that count their depth."
  (join-lines (repeat-lines size
                            (lambda (index)
                              (format nil "down_~D(value: u32) = u32 {~%    when value {~%~
        0 -> 0~%        _ -> 1 +% down_~D(value - 1)~%    }~%} $ {~%    depth 5~%}" index index)))
              "add_all(value: u32) = u32 {"
              "    var total: u32 = value"
              (repeat-lines size (lambda (index)
                                   (format nil "    total = total +% down_~D(3)" index)))
              "    total"
              "}"
              (make-log "add_all(0)")))

(defun make-errors (size)
  "A program with this many mistakes."
  (join-lines (repeat-lines size
                            (lambda (index)
                              (format nil "add_~D(value: u32) = u8 -> value" index)))
              (make-log "1")))

(defun list-check-limits ()
  (list
   (list "old_parameter" #'make-old-parameter 33 "stops V1513" :target "FeatherF405")
   (list "old_through_returns" #'make-old-through-returns 70 "stops V1513" :target "FeatherF405")
   (list "old_through_returns_below" #'make-old-through-returns-below 70 "stops V1513"
         :target "FeatherF405")
   (list "old_through_parameters" #'make-old-through-parameters 70 "stops V1513"
         :target "FeatherF405")
   (list "old_through_vars" #'make-old-through-vars 130 "stops V1513"
         :target "FeatherF405")
   (list "old_that_picks" #'make-old-that-picks 1000 "stops V1513" :target "FeatherF405")
   (list "old_that_decides" #'make-old-that-decides 450 "stops V1513" :target "FeatherF405")
   (list "commit_chain" #'make-commit-chain 17 "stops V0429" :target "FeatherF405")
   (list "torn_pair" #'make-torn-pair 9 "warns V1516" :target "FeatherF405")
   (list "joined_below" #'make-joined-below 9 "warns V1516" :target "FeatherF405")
   (list "built_types" #'make-built-types 33 "faults V0417" :level "Flow")
   (list "built_lists" #'make-built-lists 33 "faults V0417" :level "Flow")
   (list "watched_reactors" #'make-watched-reactors 32 "builds" :target "FeatherF405")
   (list "too_many_watched" #'make-watched-reactors 33 "stops V0117" :target "FeatherF405")
   (list "counters" #'make-counters 4097 "logs 12291")
   (list "errors" #'make-errors 5000 "stops V0501")))

;;; Programs that fill tables of the compiler.

(defun make-moving-lists (size)
  "A layout with this many lists whose length varies, one behind another."
  (join-lines "type Many: layout {"
              (repeat-lines size
                            (lambda (index)
                              (format nil "    count_~D: u8 length items_~D~%~
    items_~D: [u8; ..2]" index index index)))
              "}"
              "reactor Main {"
              "    on start {"
              "        made = Many {"
              (repeat-lines size
                            (lambda (index)
                              (format nil "            items_~D = [~D]," index index)))
              "        }"
              "        bytes = Many::pack(made)"
              "        size = length(bytes)"
              "        total: u32 = sum(bytes)"
              "        Log::info(\"{size}:{total}\")"
              "        Linux::exit(0)"
              "    }"
              "}"))

(defun make-held-values (size)
  "Linear values held over as many checks."
  (join-lines "type Ticket: record {"
              "    number: u32"
              "} $ {"
              "    linear"
              "}"
              "open(number: u32) = Ticket -> Ticket { number = number }"
              "close(take ticket: Ticket) = u32 {"
              "    Ticket { number } = ticket"
              "    number"
              "}"
              "add_all(value: u32) = u32 {"
              "    var total: u32 = value"
              (repeat-lines size (lambda (index)
                                   (format nil "    ticket_~D = open(~D)" index index)))
              (repeat-lines size (lambda (index)
                                   (format nil "    total = total +% ((total / 100_~3,'0D) as u8)"
                                           index)))
              (repeat-lines size (lambda (index)
                                   (format nil "    total = total +% close(ticket_~D)" index)))
              "    total"
              "}"
              (make-log "add_all(0)")))

(defun make-secret-sum (size)
  "A long sum of a secret."
  (join-lines "mix(key: secret u32) = secret u32 {"
              (format nil "    ~{~A~^ +% ~}"
                      (cons "key" (loop for index from 1 below size collect index)))
              "}"
              (make-log "declassify(mix(0))")))

(defun make-secret-steps (size)
  "A secret changed many times."
  (join-lines "mix(key: secret u32) = secret u32 {"
              "    var state: secret u32 = key"
              (repeat-lines size (lambda (index)
                                   (format nil "    state = (state ^ ~D) *% 3" index)))
              "    state"
              "}"
              (make-log "declassify(mix(0))")))

(defun make-joined-tests (size word)
  (join-lines "number_of(value: u32) = u32 {"
              (format nil "    is_met = ~{~A~}"
                      (loop for index below size
                            collect (format nil "~A(value *% ~D) % 7 ~A 3"
                                            (if (zerop index) "" (format nil " ~A " word))
                                            (1+ (* 2 index))
                                            (if (string= word "and") "!=" "=="))))
              ""
              "    when is_met {"
              "        true -> 1"
              "        false -> 2"
              "    }"
              "}"
              (make-log "number_of(0)")))

(defun make-and-tests (size)
  (make-joined-tests size "and"))

(defun make-or-tests (size)
  (make-joined-tests size "or"))

(defun make-checks (size)
  (join-lines (repeat-lines size (lambda (index) (format nil "check ~D < ~D" index (1+ index))))
              (make-log "1")))

(defun make-reactions (size)
  (join-lines (repeat-lines size
                            (lambda (index)
                              (format nil "reactor Part~D {~%    on start {~%        ~
Log::info(\"started\")~%    }~%}" index)))
              (make-log "1")))

(defun make-call-chain (size)
  (join-lines "step_0(value: u32) = u32 -> value"
              (repeat-lines (1- size)
                            (lambda (index)
                              (format nil "step_~D(value: u32) = u32 -> step_~D(value +% 1) *% 3"
                                      index (1- index)))
                            :from 1)
              (make-log (format nil "step_~D(1)" (1- size)))))

(defun make-nested-calls (size)
  "Calls that stand in one another as arguments."
  (join-lines "step(value: u32) = u32 -> value +% 1"
              (make-log (format nil "~A0~A"
                                (format nil "~V@{~A~:*~}" size "step(")
                                (make-string size :initial-element #\))))))

(defun make-log-places (size)
  "One line of the log with many numbers."
  (make-start (format nil "one: u32 = 7")
              (format nil "Log::info(\"~V@{~A~:*~}\")" size "{one}")))

(defun make-statics (size)
  (join-lines (repeat-lines size (lambda (index) (format nil "value_~D: u32 = ~D" index index)))
              "reactor Main {"
              (repeat-lines size (lambda (index)
                                   (format nil "    var held_~D: u32 = value_~D" index index)))
              ""
              "    on start {"
              (repeat-lines (1- size)
                            (lambda (index)
                              (format nil "        held_~D = held_~D +% held_~D"
                                      index index (1- index)))
                            :from 1)
              (format nil "        outcome = held_~D" (1- size))
              "        Log::info(\"{outcome}\")"
              "        Linux::exit(0)"
              "    }"
              "}"))

(defun make-types (size)
  (join-lines "type Kind0: record {"
              "    number: u32"
              "}"
              (repeat-lines (1- size)
                            (lambda (index)
                              (format nil "type Kind~D: record {~%    first: u8~%    ~
number: u32~%}" index))
                            :from 1)
              "add_all(value: u32) = u32 {"
              "    var total: u32 = value"
              (repeat-lines (1- size)
                            (lambda (index)
                              (format nil "    made_~D = Kind~D { first = 1, number = total }~%    ~
total = made_~D.number +% ~D" index index index index))
                            :from 1)
              "    total"
              "}"
              (make-log "add_all(0)")))

(defun make-nested-records (size)
  "Records that hold one another, each 8 bytes longer."
  (join-lines "type Kind0: record {"
              "    number: u32"
              "}"
              (repeat-lines (1- size)
                            (lambda (index)
                              (format nil "type Kind~D: record {~%    before: u32~%    ~
inner: Kind~D~%}" index (1- index)))
                            :from 1)
              (repeat-lines 1 (lambda (index) (declare (ignore index))
                                "make_0(value: u32) = Kind0 -> Kind0 { number = value }"))
              (repeat-lines (1- size)
                            (lambda (index)
                              (format nil "make_~D(value: u32) = Kind~D -> Kind~D { ~
before = value, inner = make_~D(value +% 1) }" index index index (1- index)))
                            :from 1)
              "reactor Main {"
              "    on start {"
              (format nil "        whole = make_~D(5)" (1- size))
              (format nil "        outcome = whole~V@{~A~:*~}.number" (1- size) ".inner")
              "        Log::info(\"{outcome}\")"
              "        Linux::exit(0)"
              "    }"
              "}"))

(defun make-nested-loops (size)
  (let ((indent (lambda (depth) (make-string (* 4 (1+ depth)) :initial-element #\Space))))
    (join-lines "count_all(value: u32) = u32 {"
                "    var total: u32 = value"
                (repeat-lines size (lambda (index)
                                     (format nil "~Afor step_~D in 1..~D {"
                                             (funcall indent index) index
                                             (if (< index 10) 2 1))))
                (format nil "~Atotal = total +% step_~D" (funcall indent size) (1- size))
                (loop for index from (1- size) downto 1
                      collect (format nil "~A    total = total +% step_~D~%~A}"
                                      (funcall indent index) (1- index) (funcall indent index)))
                "    }"
                "    total"
                "}"
                (make-log "count_all(0)"))))

(defun make-many-loops (size)
  (join-lines "count_all(value: u32) = u32 {"
              "    var total: u32 = value"
              (repeat-lines size
                            (lambda (index)
                              (format nil "    for step in 1..~D {~%        ~
total = (total *% 3) +% (step as u32)~%    }" (+ 2 (mod index 5)))))
              "    total"
              "}"
              (make-log "count_all(0)")))

(defun make-live-vars (size)
  "Vars that all live over a loop."
  (join-lines "mix_all(value: u32) = u32 {"
              (repeat-lines size (lambda (index)
                                   (format nil "    var part_~D: u32 = value +% ~D" index index)))
              "    for step in 1..3 {"
              (repeat-lines size (lambda (index)
                                   (format nil "        part_~D = part_~D +% part_~D"
                                           index index (mod (1+ index) size))))
              "        part_0 = part_0 +% (step as u32)"
              "    }"
              "    var total: u32 = 0"
              (repeat-lines size (lambda (index)
                                   (format nil "    total = total +% part_~D" index)))
              "    total"
              "}"
              (make-log "mix_all(0)")))

(defun make-large-frame (size)
  "A list on the stack, with a value behind and in front of it."
  (join-lines "fill(change list: [u8; ..2_000_000], value: u8) = none {"
              "    for (index, _) in enumerate(list) {"
              "        list[index] = value"
              "    }"
              "}"
              "add_all(value: u32) = u32 {"
              (format nil "    var first: [u8; ~D] = map(0..~D, (index) -> wrap(index *% 0, u8))"
                      size (1- size))
              (format nil "    var second: [u8; ~D] = map(0..~D, (index) -> wrap(index *% 0, u8))"
                      size (1- size))
              "    fill(first, 1)"
              "    fill(second, 2)"
              (format nil "    value +% (first[~D] as u32) +% (second[~D] as u32)"
                      (1- size) (1- size))
              "}"
              (make-log "add_all(4)")))

(defun make-tuple-rows (size)
  "Rows over a tuple of bools, one for each column."
  (join-lines (format nil "number_of(~{value_~D: bool~^, ~}) = u32 {"
                      (loop for index below size collect index))
              (format nil "    when (~{value_~D~^, ~}) {" (loop for index below size collect index))
              (repeat-lines size
                            (lambda (row)
                              (format nil "        (~{~A~^, ~}) -> ~D"
                                      (loop for index below size
                                            collect (cond ((< index row) "false")
                                                          ((= index row) "true")
                                                          (t "_")))
                                      row)))
              (format nil "        (~{~A~^, ~}) -> ~D"
                      (loop repeat size collect "false") size)
              "    }"
              "}"
              (make-log (format nil "number_of(~{~A~^, ~})" (loop repeat size collect "false")))))

(defun make-raw-text (size)
  "The same line many times, for the texts of the program."
  (make-start (join-lines (repeat-lines size
                                        (lambda (index)
                                          (format nil "Log::info(\"line ~D\")" index))))
              "Log::info(\"1\")"))

(defun make-arms-of-maybe (size)
  "Maybes in one another."
  (join-lines (format nil "wrapped(value: u32) = ~V@{~A~:*~}u32~A -> ~V@{~A~:*~}value~A"
                      size "Maybe<" (make-string size :initial-element #\>)
                      size "Some(" (make-string size :initial-element #\))))
  )

(defun make-local-functions (size)
  "Functions given to functions, in one another."
  (join-lines "apply(value: u32, change_it: (u32) -> u32) = u32 -> change_it(value) +% 1"
              (make-log (with-output-to-string (stream)
                          (loop for index below size
                                do (format stream "apply(~D, (given_~D) -> given_~D +% "
                                           index index index))
                          (write-string "1" stream)
                          (loop repeat size do (write-string ")" stream))))))

(defun make-rows-over-names (size)
  "As many whens as names, with a var that each one changes."
  (join-lines "count_all(value: u32) = u32 {"
              "    var total: u32 = value"
              (repeat-lines size
                            (lambda (index)
                              (format nil "    name_~D: u32 = total +% ~D~%    when name_~D % 3 {~%~
        0 -> total = total +% name_~D~%        _ -> total = total +% 1~%    }"
                                      index index index index)))
              "    total"
              "}"
              (make-log "count_all(0)")))

(defun make-loops-over-names (size)
  "As many loops as names."
  (join-lines "count_all(value: u32) = u32 {"
              "    var total: u32 = value"
              (repeat-lines size
                            (lambda (index)
                              (format nil "    var name_~D: u32 = total +% ~D~%    ~
for step in 1..3 {~%        name_~D = name_~D +% (step as u32)~%        ~
total = total +% name_~D~%    }" index index index index index)))
              "    total"
              "}"
              (make-log "count_all(0)")))

(defun make-early-ends (size)
  "A test with an early end after each name."
  (join-lines "count_all(value: u32) = u32 {"
              (repeat-lines size
                            (lambda (index)
                              (format nil "    name_~D: u32 = value +% ~D~%~%    ~
when name_~D == 7000000 {~%~
        true -> ret ~D~%        false -> none~%    }" index index index index)))
              (format nil "    name_~D" (1- size))
              "}"
              (make-log "count_all(0)")))

(defun make-items-of-lists (size)
  "Items of a list that are read again and again under tests."
  (join-lines "count_all(items: [u32; 64], start: u32) = u32 {"
              "    var total: u32 = start"
              (repeat-lines size
                            (lambda (index)
                              (format nil "    when total % 5 == ~D {~%        ~
true -> total = total +% items[~D]~%        false -> total = total +% items[~D]~%    }"
                                      (mod index 5) (mod index 64) (mod (* 7 index) 64))))
              "    total"
              "}"
              (format nil "table: [u32; 64] = [~{~D~^, ~}]" (loop for index below 64 collect index))
              (make-log "count_all(table, 0)")))

(defun make-stack-limit (size)
  "The function needs a stack of some size, and this is its limit."
  (join-lines "fill(first: u8) = u32 {"
              "    var bytes: [u8; 512] = map(0..511, (index) -> wrap(index, u8))"
              "    bytes[first] = 3"
              "    sum(bytes)"
              "} $ {"
              (format nil "    stack ~D" size)
              "}"
              (make-log "fill(7)")))

(defun make-bytes-limit (size)
  (join-lines "mix(value: u32) = u32 {"
              "    ((value *% 7) ^ (value >> 3)) +% 9"
              "} $ {"
              (format nil "    bytes ~D" size)
              "}"
              (make-log "mix(7)")))

(defun list-table-limits ()
  (list
   (list "moving_lists" #'make-moving-lists 40 "logs 80:820")
   (list "held_values" #'make-held-values 400 #'sum-below :level "Flow")
   (list "too_many_held" #'make-held-values 800 "stops V0117" :level "Flow" :seconds 180)
   (list "secret_sum" #'make-secret-sum 200 #'sum-below)
   (list "secret_steps" #'make-secret-steps 2000 #'expect-secret-steps)
   (list "and_tests" #'make-and-tests 200 "logs 1")
   (list "or_tests" #'make-or-tests 200 "logs 2")
   (list "checks" #'make-checks 5000 "logs 1")
   (list "reactions" #'make-reactions 511 "logs *")
   (list "call_chain" #'make-call-chain 3000 #'expect-call-chain)
   (list "nested_calls" #'make-nested-calls 200 "logs 200")
   (list "log_places" #'make-log-places 300 "logs *")
   (list "statics" #'make-statics 5000 #'sum-below)
   (list "types" #'make-types 5000 #'sum-below)
   (list "nested_records" #'make-nested-records 59 "logs 63")
   (list "nested_loops" #'make-nested-loops 32 "logs *")
   (list "many_loops" #'make-many-loops 2000 #'expect-many-loops)
   (list "too_many_loops" #'make-many-loops 3000 "stops V0117")
   (list "rows_over_names" #'make-rows-over-names 1500 #'expect-rows-over-names)
   (list "loops_over_names" #'make-loops-over-names 700 #'expect-loops-over-names)
   (list "early_ends" #'make-early-ends 1500 "logs 1499")
   (list "items_under_tests" #'make-items-of-lists 1500 #'expect-items-under-tests)
   (list "stack_limit" #'make-stack-limit 4096 "logs *")
   (list "bytes_limit" #'make-bytes-limit 4096 "logs *")
   (list "live_vars" #'make-live-vars 500 #'expect-live-vars)
   (list "large_frame" #'make-large-frame 100000 "logs 7")
   (list "tuple_rows" #'make-tuple-rows 16 "logs 16")
   (list "log_lines" #'make-raw-text 3000 "logs *")
   (list "local_functions" #'make-local-functions 20 "logs *")))

;;; The driver.

(defun read-limit (row)
  (destructuring-bind (name maker size want &rest options) row
    (apply #'make-limit :name name :maker maker :size size :want want options)))

(defun list-limits ()
  (mapcar #'read-limit (append (list-size-limits) (list-table-limits) (list-check-limits))))

(defun list-sources (limit size)
  (let ((made (funcall (limit-maker limit) size)))
    (if (stringp made)
        (list (cons "src/main.ves" made))
        made)))

(defun write-limit (limit size folder)
  (let ((sources (list-sources limit size)))
    (loop for (path . text) in sources
          do (write-text (join-path folder path) text))

    (unless (assoc "build.ves" sources :test #'string=)
      (write-text (join-path folder "build.ves")
                  (make-case-build (limit-target limit) (limit-level limit) (project-path ""))))

    (make-folder (join-path folder "build"))))

(defun list-cap-words ()
  "The words that hold the compiler to the memory in MEMORY_CAP, such as 3G."
  (let ((cap (environment-text "MEMORY_CAP")))
    (when cap
      (list "systemd-run" "--user" "--scope" "-q"
            "-p" (format nil "MemoryMax=~A" cap)
            "-p" "MemorySwapMax=0" "--"))))

(defun run-compiler (limit folder)
  (run-program (append (list-cap-words) (list (find-compiler) folder))
               :join-errors t
               :seconds (limit-seconds limit)))

(defun run-made-program (limit folder)
  (run-program (append (find-emulator (limit-target limit))
                       (list (join-path folder "build/program")))
               :join-errors t
               :seconds 20))

(defun find-error (said)
  (find "error" (read-messages said) :key #'message-kind :test #'string=))

(defun judge-stop (wanted outcome)
  (let* ((said (outcome-output outcome))
         (found (find-error said)))
    (unless (and found
                 (eql (outcome-code outcome) 1)
                 (string= (message-code found) wanted))
      (format nil "stops with ~A" (join-first-lines said 3)))))

(defun judge-logged (kind wanted limit folder)
  (let* ((outcome (run-made-program limit folder))
         (said (string-trim '(#\Space #\Newline) (outcome-output outcome)))
         (is-right (if (string= kind "logs")
                       (and (has-succeeded outcome)
                            (or (string= wanted "*") (string= said wanted)))
                       (and (not (has-succeeded outcome)) (contains wanted said)))))
    (unless is-right
      (format nil "the program gives ~A, exit ~D" (cut-text said 200) (find-shell-code outcome)))))

(defun judge-limit (limit folder outcome)
  "NIL, or what is wrong."
  (destructuring-bind (kind &optional (wanted "")) (split-words (limit-want limit))
    (cond ((outcome-timed-out outcome)
           (format nil "no end in ~D s" (limit-seconds limit)))
          ((not (member (outcome-code outcome) '(0 1)))
           (format nil "the compiler ends with ~A: ~A"
                   (find-shell-code outcome)
                   (join-first-lines (outcome-output outcome) 4)))
          ((string= kind "stops")
           (judge-stop wanted outcome))
          ((string= kind "warns")
           (unless (contains (format nil "warning[~A]" wanted) (outcome-output outcome))
             (format nil "does not warn: ~A" (join-first-lines (outcome-output outcome) 3))))
          ((not (has-succeeded outcome))
           (format nil "does not build: ~A" (join-first-lines (outcome-output outcome) 4)))
          ((member kind '("logs" "faults") :test #'string=)
           (judge-logged kind wanted limit folder)))))

(defun settle-want (limit size)
  "The limit with the text that its program logs at this size."
  (let ((want (limit-want limit)))
    (if (stringp want)
        limit
        (let ((settled (copy-limit limit)))
          (setf (limit-want settled) (format nil "logs ~A" (funcall want size)))

          settled))))

(defun check-limit (given size work)
  (let* ((limit (settle-want given size))
         (folder (join-path work (limit-name limit))))
    (write-limit limit size folder)

    (let* ((start (get-internal-real-time))
           (outcome (run-compiler limit folder))
           (seconds (/ (- (get-internal-real-time) start)
                       (float internal-time-units-per-second)))
           (wrong (judge-limit limit folder outcome)))
      (values wrong seconds outcome))))

(defun show-limit (limit size)
  "Builds one program in a folder that stays, and prints all that is said."
  (let ((folder (join-path (environment-text "KEEP" "/tmp") (limit-name limit))))
    (delete-folder-if-there folder)
    (multiple-value-bind (wrong seconds outcome) (check-limit limit size (folder-of folder))
      (print-line "~A of ~D: ~A, ~,2F s" (limit-name limit) size (or wrong "right") seconds)
      (print-line (cut-text (outcome-output outcome) 1500)))))

(defun delete-folder-if-there (folder)
  (when (is-folder folder)
    (delete-folder folder)))

(defun read-sizes (sizes limit)
  (if sizes
      (mapcar #'parse-integer (split-text sizes ","))
      (list (limit-size limit))))

(defun main (&key words sizes show target level)
  (let ((limits (remove-if-not (lambda (limit) (is-chosen (limit-name limit) (first words)))
                               (list-limits))))
    (when target
      (dolist (limit limits)
        (setf (limit-target limit) target)))

    (when level
      (dolist (limit limits)
        (setf (limit-level limit) level)))

    (cond (show
           (dolist (limit limits)
             (dolist (size (read-sizes sizes limit))
               (show-limit limit size)))

           0)
          (t
           (with-work-folder (work)
             (report-tally (check-all (lambda (limit)
                                        (values (check-limit limit (limit-size limit) work)))
                                      limits
                                      :name #'limit-name)
                           "limits hold"))))))

(run-driver #'main
            :about "Builds and runs programs at the limits of the compiler."
            :options '(("--sizes N,N" :text nil "other sizes than that of the table")
                       ("--target NAME" :text nil "another target")
                       ("--level NAME" :text nil "another level")
                       ("--show" :flag nil "keeps the folder in KEEP and prints what is said"))
            :words "[pattern of a name]")
