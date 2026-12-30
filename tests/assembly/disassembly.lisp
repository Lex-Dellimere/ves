;;;; Reads the machine code of a program and finds each use of a reserved register.

(in-package :assembly-reserved)

(defstruct instruction
  function-name
  address
  name
  operands)

(defun list-disassembler-words (processor program)
  (let ((kind (processor-kind processor)))
    (append (list (processor-objdump processor) "-d" "-w" "--no-show-raw-insn")
            (cond ((string= kind "x86") '("-M" "intel"))
                  ((is-thumb processor) '("-M" "force-thumb")))
            (list program))))

(defun find-data-places (text)
  "The addresses that a load reads as data, two halves each."
  (let ((data (make-hash-table)))
    (loop for (nil place) in (find-matches
                              (format nil "ldr\\S*\\s+\\S+ \\[pc(?:, #-?\\d+)?\\]\\s+~
                                           @ \\(?(?:0x)?([0-9a-f]+)()")
                              text)
          do (let ((address (parse-integer place :radix 16)))
               (setf (gethash address data) t)
               (setf (gethash (+ address 2) data) t)))

    data))

(defun parse-instruction (line function-name data processor)
  "The instruction of a line, or NIL if it holds none that counts."
  (let ((found (find-match "^\\s*([0-9a-f]+):\\s+(\\S+)\\s*(.*)$" line)))
    (when found
      (destructuring-bind (whole address name operands) found
        (declare (ignore whole))

        (unless (or (gethash (parse-integer address :radix 16) data)
                    (and (string= (processor-kind processor) "thumb")
                         (contains "-0x" function-name))
                    (string= name "udf"))
          (make-instruction :function-name function-name
                            :address address
                            :name name
                            :operands (replace-matches "<.*?>|[@#;].*$" operands "")))))))

(defun read-instructions (processor text)
  (let ((data (find-data-places text))
        (function-name "")
        (instructions nil))
    (dolist (line (split-lines text))
      (let ((found (find-match "^[0-9a-f]+ <(.*)>:$" line)))
        (if found
            (setf function-name (second found))
            (let ((instruction (parse-instruction line function-name data processor)))
              (when instruction
                (push instruction instructions))))))

    (coerce (reverse instructions) 'vector)))

(defun is-written (instruction name operands)
  (and (string= (instruction-name instruction) name)
       (string= (instruction-operands instruction) operands)))

(defun find-system-call-end (code index)
  "The pop that ends the kept registers of a system call that starts at index, or NIL."
  (let ((end (loop for place from index below (min (+ index 40) (length code))
                   when (is-written (aref code place) "pop" "{r4, r5, r6, r7}")
                     return place)))
    (and (is-written (aref code index) "push" "{r4, r5, r6, r7}")
         end
         (plusp end)
         (loop for place from index below end
               thereis (string= (instruction-name (aref code place)) "svc"))
         end)))

(defun is-number-of-a-call (code index)
  (and (< (1+ index) (length code))
       (string= (instruction-name (aref code (1+ index))) "svc")
       (member (instruction-name (aref code index)) '("movs" "mov.w") :test #'string=)
       (starts-with "r7," (instruction-operands (aref code index)))))

(defun drop-system-calls (code)
  "Linux wants the number of a system call in r7, so that call keeps r4 to r7 around itself or never
comes back."
  (let ((left nil)
        (index 0))
    (loop while (< index (length code))
          do (let ((end (find-system-call-end code index)))
               (cond (end (setf index (1+ end)))
                     ((is-number-of-a-call code index) (incf index 2))
                     (t (push (aref code index) left)
                        (incf index)))))

    (coerce (reverse left) 'vector)))

(defun moves-all (names every)
  "Whether the names hold one spelling of every register."
  (every (lambda (spellings) (names-any names spellings)) every))

(defun is-list-move (instruction every)
  "A load or store of a list of Thumb that moves every kept register."
  (and (match-whole "(stm|ldm)\\S*" (instruction-name instruction))
       (find-match "\\A(r[0-2]!?, |sp!, )" (instruction-operands instruction))
       (moves-all (list-named (instruction-operands instruction)) every)))

(defun find-touched (instruction ours)
  "The registers of a move to or from memory that holds a kept register, or NIL."
  (when (and (match-whole "stp|ldp|sw|sd|lw|ld|mov" (instruction-name instruction))
             (find-match "[(\\[](?!r?sp)" (instruction-operands instruction)))
    (let ((names (list-named (instruction-operands instruction))))
      (when (names-any names (append ours '("sp" "rsp")))
        names))))

(defun find-kept-runs (processor code)
  "The places of loads and stores in a row that move every kept register to or from one address."
  (let* ((registers (processor-registers processor))
         (every (mapcar (lambda (register) (list-spellings processor register)) registers))
         (ours (list-all-spellings processor registers))
         (apart (make-hash-table))
         (index 0))
    (loop while (< index (length code))
          do (cond ((is-thumb processor)
                    (when (is-list-move (aref code index) every)
                      (setf (gethash index apart) t))

                    (incf index))
                   (t
                    (let ((end index)
                          (touched nil))
                      (loop for names = (and (< end (length code))
                                             (find-touched (aref code end) ours))
                            while names
                            do (setf touched (append names touched))
                               (incf end))

                      (when (moves-all touched every)
                        (loop for place from index below end
                              do (setf (gethash place apart) t)))

                      (setf index (max end (1+ index)))))))

    apart))

(defun find-uses (processor program reserved)
  "Each instruction with a reserved register, apart from a run that keeps or gives back every kept
register. Returns the uses and the count of instructions."
  (let* ((outcome (run-program (list-disassembler-words processor program)))
         (all (read-instructions processor (outcome-output outcome)))
         (has-calls (member (processor-kind processor) '("thumb" "thumb0") :test #'string=))
         (code (if has-calls (drop-system-calls all) all))
         (names (list-all-spellings processor reserved))
         (apart (find-kept-runs processor code)))
    (values (loop for instruction across code
                  for index from 0
                  when (and (not (gethash index apart))
                            (names-any (list-named (instruction-operands instruction)) names))
                    collect (format nil "~A at ~A: ~A ~A"
                                    (instruction-function-name instruction)
                                    (instruction-address instruction)
                                    (instruction-name instruction)
                                    (string-trim " " (instruction-operands instruction))))
            (length code))))
