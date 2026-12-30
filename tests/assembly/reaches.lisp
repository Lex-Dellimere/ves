;;;; The jumps and addresses of each processor, and the lines that put a label so far away.

(in-package :assembly-places)

(defconstant kibi 1024)

(defstruct reach
  text
  low
  high
  step)

(defun list-reach-rows (kind)
  "Rows of an instruction, the lowest and highest distance from its own start, and the step."
  (let ((mebi (* kibi kibi)))
    (cond ((string= kind "thumb")
           (list (list "beq.n ~A" -252 258 2) (list "b.n ~A" -2044 2050 2)
                 (list "beq.w ~A" (+ (- mebi) 4) (+ mebi 2) 2) (list "cbz r3, ~A" 4 130 2)
                 (list "adr r1, ~A" 4 1024 4) (list "ldr.n r1, ~A" 4 1024 4)
                 (list "ldr.w r9, ~A" -4088 4096 4) (list "b ~A" -2044 2050 2)
                 (list "bne ~A" -252 258 2) (list "ldr r1, ~A" 4 1024 4)))
          ((string= kind "thumb0")
           (list (list "beq ~A" -252 258 2) (list "b ~A" -2044 2050 2)
                 (list "bne.n ~A" -252 258 2) (list "b.n ~A" -2044 2050 2)
                 (list "adr r1, ~A" 4 1024 4) (list "ldr r1, ~A" 4 1024 4)))
          ((starts-with "riscv" kind)
           (list (list "beq a0, a1, ~A" -4096 4094 2) (list "bnez a0, ~A" -4096 4094 2)
                 (list "j ~A" (- mebi) (- mebi 2) 2) (list "jal ra, ~A" (- mebi) (- mebi 2) 2)))
          ((string= kind "arm64")
           (list (list "b.eq ~A" (- mebi) (- mebi 4) 4) (list "cbz x3, ~A" (- mebi) (- mebi 4) 4)
                 (list "tbz x3, #40, ~A" -32768 32764 4) (list "ldr x3, ~A" (- mebi) (- mebi 4) 4)
                 (list "adr x3, ~A" (- mebi) (- mebi 1) 1)))
          ((string= kind "x86")
           (list (list "jmp ~A" -126 129 1) (list "je ~A" -126 129 1)
                 (list "jmp ~A" -500000 500000 1) (list "je ~A" -500000 500000 1))))))

(defun list-reaches (kind)
  (loop for (text low high step) in (list-reach-rows kind)
        collect (make-reach :text text :low low :high high :step step)))

(defun write-zeros (name count)
  (format nil "~A ~{~A~^, ~}" name (make-list count :initial-element 0)))

(defun list-filling (size)
  "Bytes that no jump runs into: steps of 4 KiB, then words, halves and bytes."
  (let ((lines nil))
    (loop while (>= size 4096)
          do (push (write-zeros ".quad" 512) lines)
             (decf size 4096))

    (loop for (name unit) in '((".quad" 8) (".long" 4) (".hword" 2) (".byte" 1))
          do (loop while (>= size unit)
                   do (let ((count (min (floor size unit) 256)))
                        (push (write-zeros name count) lines)
                        (decf size (* count unit)))))

    (reverse lines)))

(defun list-stop-lines (setup size)
  "An instruction that leaves, then the rest of the way."
  (if (>= size (setup-end-size setup))
      (cons (setup-end setup) (list-filling (- size (setup-end-size setup))))
      (make-list (max 0 (floor size 2)) :initial-element "nop")))

(defun find-length (kind text is-long)
  "The bytes of the instruction itself."
  (cond ((string= kind "x86")
         (cond ((not is-long) 2)
               ((starts-with "jmp" text) 5)
               (t 6)))
        ((string= kind "thumb") (if (contains ".w" text) 4 2))
        ((string= kind "thumb0") 2)
        (t 4)))

(defun list-case-lines (kind setup text distance is-long)
  (let ((jump (format nil text "there"))
        (away (setup-end setup)))
    (if (plusp distance)
        (let* ((chosen (parse-integer (environment-text "SIZE" "0")))
               (size (if (zerop chosen) (find-length kind text is-long) chosen)))
          (append (list jump) (list-stop-lines setup (- distance size)) (list "there:" away)))
        (append (list "there:" away)
                (list-filling (- (- distance) (setup-end-size setup)))
                (list jump away)))))
