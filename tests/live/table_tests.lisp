;;;; The table of names, types, lines and places in a program, by itself and with GDB.

(defpackage :table-tests
  (:use :cl :ves-base :ves-base/json :checks :debug-tables :parts :projects :service :sockets))

(in-package :table-tests)

(defun build-with-tables (name &rest names-and-values)
  "The path of a program that was built with its values kept."
  (let ((folder (copy-project name)))
    (with-service (service)
      (check-that (format nil "the build of ~A" name)
                  (read-field (apply #'ask service "build" "path" folder "keeps_values" t
                                     names-and-values)
                              "succeeded")))

    (join-path folder "build/program")))

(defun find-source (tables)
  "The number of the main file of the project."
  (position "src/main.ves" (find-table tables :files)
            :key (lambda (row) (getf row :name))
            :test #'string=))

(defun collect-values (row &rest names)
  (loop for name in names
        collect (getf row name)))

(defun find-type (tables value)
  (nth (getf value :type) (find-table tables :types)))

(defun list-locals (tables function)
  (list-rows (find-table tables :locals) :function (getf function :number)))

(defun check-values (tables)
  (let ((round (find-row (find-table tables :values) :name "Main.round"))
        (readings (find-row (find-table tables :values) :name "readings")))
    (check-same "the place of a state"
                (collect-values round :file :line :column)
                (list (find-source tables) 12 4))
    (check-same "the type of a state"
                (collect-values (find-type tables round) :name :form :size)
                '("usize" 2 8))
    (check-same "the type of a list"
                (collect-values (find-type tables readings) :name :count)
                '("[u32; 3]" 3))))

(defun check-locals (tables)
  (let ((function (find-row (find-table tables :functions) :name "sum_to")))
    (check-same "where locals are known"
                (loop for row in (list-locals tables function)
                      collect (collect-values row :name :line :end-line))
                '(("count" 2 9) ("total" 3 9) ("index" 4 6)))))

(defun check-plain-build (folder)
  (with-service (service)
    (check-that "a plain build" (read-field (ask service "build" "path" folder) "succeeded")))

  (check-same "the table of a plain build" (read-tables (join-path folder "build/program")) nil))

(defun test-table ()
  (check-plain-build (copy-project "fault"))

  (let ((tables (read-tables (build-with-tables "fault"))))
    (check-values tables)
    (check-same "the reactions"
                (loop for row in (find-table tables :reactions)
                      collect (getf row :name))
                '("Main on every 10ms"))
    (check-locals tables)
    (check-that "the addresses of the lines rise"
                (apply #'< (loop for row in (find-table tables :lines)
                                 collect (getf row :address))))))

;;; GDB stops the program at the third item of the third sum, and reads what the table points to.

(defstruct debugger
  "How GDB reaches the program: what it has to be told first, and the word that starts it."
  command
  first-line
  start-line)

(defun find-stop (tables)
  "The first address of the line that adds an item."
  (reduce #'min (list-rows (find-table tables :lines) :file (find-source tables) :line 5)
          :key (lambda (row) (getf row :address))))

(defun list-reads (tables)
  "The commands that read, each with the numbers that have to come."
  (let* ((function (find-row (find-table tables :functions) :name "sum_to"))
         (locals (list-locals tables function))
         (values (find-table tables :values))
         (width (getf (find-type tables (find-row locals :name "index")) :size))
         (letter (ecase width
                   (4 "w")
                   (8 "g")))
         (return-place (- (getf function :frame) (if (= width 8) 0 4))))
    (flet ((find-distance (name)
             (getf (find-row locals :name name) :distance))
           (find-address (name)
             (getf (find-row values :name name) :address)))
      (list (list (format nil "x/1dw $sp+~D" (find-distance "total")) 8)
            (list (format nil "x/1d~A $sp+~D" letter (find-distance "index")) 2)
            (list (format nil "x/1d~A $sp+~D" letter (find-distance "count")) 2)
            (list (format nil "x/1u~A ~D" letter (find-address "Main.round")) 2)
            (list (format nil "x/3dw ~D" (find-address "readings")) 3 5 8)
            (list (format nil "x/1u~A $sp+~D" letter return-place))))))

(defun ask-gdb (debugger program lines)
  "What GDB prints for these lines, and what it says about errors."
  (let ((outcome (run-program (append (list (debugger-command debugger) "-nx" "-batch")
                                      (loop for line in lines
                                            append (list "-ex" line))
                                      (list program))
                              :seconds 30)))
    (values (outcome-output outcome) (outcome-errors outcome))))

(defun read-numbers (printed)
  "The numbers behind the address and the colon in each line that has one."
  (loop for line in (split-lines printed)
        for colon = (position #\: line)
        when (and colon (starts-with "0x" line))
          collect (mapcar #'parse-integer (split-words (substitute #\Space #\Tab
                                                                   (subseq line (1+ colon)))))))

(defun check-return-address (tables address)
  "The lowest bit of an address on Thumb says the kind of its instructions."
  (let* ((caller (find-row (find-table tables :functions) :name "Main on every 10ms"))
         (start (getf caller :address)))
    (check-that (format nil "the return address ~X lies in the reaction" address)
                (< (1- start) (logandc2 address 1) (+ start (getf caller :size))))))

(defun check-with-gdb (debugger program)
  (let* ((tables (read-tables program))
         (reads (list-reads tables)))
    (multiple-value-bind (printed errors)
        (ask-gdb debugger
                 program
                 (append (list "set pagination off"
                               "set confirm off"
                               (debugger-first-line debugger)
                               (format nil "break *~D" (find-stop tables))
                               "ignore 1 5"
                               (debugger-start-line debugger))
                         (mapcar #'first reads)
                         (list "kill")))
      (let ((found (read-numbers printed)))
        (unless (= (length found) (length reads))
          (error "GDB read too little: ~A ~A" printed errors))

        (loop for (command . wanted) in (butlast reads)
              for numbers in found
              do (check-same command numbers wanted))

        (check-return-address tables (first (first (last found))))))))

(defun demand-program (name)
  (unless (has-succeeded (run-program (list "which" name)))
    (skip-part (format nil "~A is not installed" name))))

(defun test-places ()
  (demand-program "gdb")
  (check-with-gdb (make-debugger :command "gdb"
                                 :first-line "set startup-with-shell off"
                                 :start-line "run")
                  (build-with-tables "fault")))

(defun test-places-on-thumb ()
  (demand-program "gdb-multiarch")
  (demand-program "qemu-arm")

  (let ((program (build-with-tables "fault" "board" "LinuxThumb"))
        (socket (join-path *work-folder* "gdb.socket")))
    (with-program (emulator (list "qemu-arm" "-g" socket program) :input "" :seconds 60)
      (declare (ignore emulator))

      (await-socket socket)
      (check-with-gdb (make-debugger :command "gdb-multiarch"
                                     :first-line (format nil "target remote ~A" socket)
                                     :start-line "continue")
                      program))))
