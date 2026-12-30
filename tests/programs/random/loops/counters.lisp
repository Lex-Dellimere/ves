;;;; Random loops whose counters reach the end of their type, against a model.

(defpackage :counters
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :loop-steps)
  (:export #:*targets* #:write-program))

(in-package :counters)

(defparameter *targets*
  #("LinuxX86_64" "LinuxThumb" "LinuxArm64" "LinuxThumb" "LinuxRISCV32" "LinuxThumb"
    "LinuxRISCV64"))

(defparameter *function-count* 5)

(defparameter *calls-of-each* 3)

(defparameter *list-size* 256)

(defstruct writer
  source
  type
  (draft (make-draft)))

(defstruct counting
  "A function of loops that count."
  name
  statements)

(defstruct frame
  "What the names of a function hold while the model runs it."
  items
  total
  (counters (make-hash-table :test #'equal)))

(defstruct counter
  "A counter that its loop steps itself."
  name
  stride
  first-value
  rounds)

(defstruct ending
  "The test of a counter, and what happens when it holds."
  last-value
  is-late
  gives
  leaves)

(defun read-counter (frame name)
  (gethash name (frame-counters frame)))

(defun set-counter (frame name number)
  (setf (gethash name (frame-counters frame)) number))

(defun make-sum-use (name factor)
  (make-statement
   :lines (list (format nil "total = (total *% ~d) +% wrap(~a, u64)" factor name))
   :work (lambda (frame) (grow-total (frame-total frame) factor (read-counter frame name)))))

(defun make-lookup-use (name)
  (make-statement
   :lines (list (format nil "total = (total *% 3) +% list[wrap(~a, usize) & 255]" name))
   :work (lambda (frame)
           (let ((place (logand (read-counter frame name) 255)))
             (grow-total (frame-total frame) 3 (aref (frame-items frame) place))))))

(defun make-test-use (source name)
  (let ((low (choose-one-of source 0 1 2 250)))
    (make-statement
     :lines (list (format nil "total = when ~a {" name)
                  (format nil "    ~d -> total ^ 77" low)
                  "    _ -> total"
                  "}")
     :work (lambda (frame)
             (when (= (read-counter frame name) low)
               (setf (frame-total frame) (logxor (frame-total frame) 77)))))))

(defun make-half-use (name)
  (make-statement
   :lines (list (format nil "total = total +% wrap(~a >> 1, u64)" name))
   :work (lambda (frame)
           (grow-total (frame-total frame) 1 (ash (read-counter frame name) -1)))))

(defun make-next-use (name type)
  (make-statement
   :lines (list (format nil "total = (total *% 7) +% wrap((~a +% 1) as ~a, u64)" name type))
   :work (lambda (frame)
           (let ((next-number (cut-number (1+ (read-counter frame name)) type)))
             (grow-total (frame-total frame) 7 next-number)))))

(defun make-use (writer name)
  "Something that reads a counter in its loop."
  (let* ((source (writer-source writer))
         (way (draw-below source 5))
         (factor (choose-one-of source 3 5 31)))
    (case way
      (0 (make-sum-use name factor))
      (1 (make-lookup-use name))
      (2 (make-test-use source name))
      (3 (make-half-use name))
      (t (make-next-use name (writer-type writer))))))

(defun choose-uses (writer name use-count)
  (loop repeat use-count
        collect (make-use writer name)))

(defun choose-first-value (writer)
  "Where the counter starts, so that a loop of 16 bits has some hundred rounds at most."
  (let* ((type (writer-type writer))
         (most-less (if (string= type "u16") 200 255)))
    (- (find-most type) (choose-one-of (writer-source writer) 0 1 2 7 40 most-less))))

(defun make-range-loop (type head name lowest last-value uses)
  (make-statement
   :lines (list (format nil "~a: ~a = wrap(start *% 0, ~a) +% ~d" head type type lowest)
                (format nil "for ~a in ~a..~d {" name head last-value)
                (indent-lines (list-lines uses) 1)
                "}")
   :work (lambda (frame)
           (loop for number from lowest to last-value
                 do (set-counter frame name number)
                    (run-statements uses frame)))))

(defun add-range-loop (writer)
  "A range that ends at the last value of the type, or one before it."
  (let* ((draft (writer-draft writer))
         (type (writer-type writer))
         (name (take-name draft "at"))
         (first-value (choose-first-value writer))
         (last-value (- (find-most type) (choose-one-of (writer-source writer) 0 0 0 1)))
         (uses (choose-uses writer name (choose-one-of (writer-source writer) 1 2)))
         (head (take-name draft "from")))
    (add-statement draft
                   (make-range-loop type head name (min first-value last-value) last-value uses))))

(defun choose-counter (writer name)
  (let* ((source (writer-source writer))
         (stride (choose-one-of source 1 1 1 2 3 5 16))
         (first-value (choose-first-value writer))
         (rounds (choose-one-of source 3 40 260 600)))
    (make-counter :name name :stride stride :first-value first-value :rounds rounds)))

(defun choose-ending (writer)
  (let* ((source (writer-source writer))
         (most (find-most (writer-type writer)))
         (last-value (choose-one-of source most most (1- most) 0 1))
         (is-late (is-chosen source 0.7d0))
         (gives (draw-below source 100))
         (leaves (is-chosen source 0.5d0)))
    (make-ending :last-value last-value :is-late is-late :gives gives :leaves leaves)))

(defun print-test-row (ending)
  (format nil
          (if (ending-leaves ending) "ret total +% ~d" "total = (total *% 9) +% ~d")
          (ending-gives ending)))

(defun print-test (counter ending)
  (list (format nil "when ~a == ~d {"
                (if (ending-is-late ending) "old" (counter-name counter))
                (ending-last-value ending))
        (format nil "    true -> ~a" (print-test-row ending))
        "    false -> none"
        "}"))

(defun print-round (counter ending uses reads-next)
  (let* ((name (counter-name counter))
         (use-lines (list-lines uses))
         (test-lines (print-test counter ending))
         (move-line (format nil "~a = ~a +% ~d" name name (counter-stride counter)))
         (lines (if (ending-is-late ending)
                    (append (list (format nil "old = ~a" name))
                            use-lines
                            (list move-line)
                            test-lines)
                    (append use-lines test-lines (list move-line)))))
    (if reads-next
        (append lines (list (format nil "total = total ^ wrap(~a, u64)" name)))
        lines)))

(defun test-counter (frame ending number)
  (when (= number (ending-last-value ending))
    (if (ending-leaves ending)
        (throw 'leave (find-grown (frame-total frame) 1 (ending-gives ending)))
        (grow-total (frame-total frame) 9 (ending-gives ending)))))

(defun run-own-round (frame type counter ending uses reads-next)
  (let* ((name (counter-name counter))
         (old (read-counter frame name))
         (moved (cut-number (+ old (counter-stride counter)) type)))
    (run-statements uses frame)

    (when (ending-is-late ending)
      (set-counter frame name moved))

    (test-counter frame ending old)

    (unless (ending-is-late ending)
      (set-counter frame name moved))

    (when reads-next
      (setf (frame-total frame) (logxor (frame-total frame) (read-counter frame name))))))

(defun make-own-loop (type counter ending uses reads-next)
  (make-statement
   :lines (list (format nil "var ~a: ~a = ~d"
                        (counter-name counter)
                        type
                        (counter-first-value counter))
                (format nil "for _ in 0..~d {" (counter-rounds counter))
                (indent-lines (print-round counter ending uses reads-next) 1)
                "}")
   :work (lambda (frame)
           (set-counter frame (counter-name counter) (counter-first-value counter))

           (loop repeat (1+ (counter-rounds counter))
                 do (run-own-round frame type counter ending uses reads-next)))))

(defun add-own-loop (writer)
  "A counter that the loop steps itself, and a test that leaves the function or goes on."
  (let* ((source (writer-source writer))
         (draft (writer-draft writer))
         (name (take-name draft "own"))
         (counter (choose-counter writer name))
         (ending (choose-ending writer))
         (reads-next (is-chosen source 0.15d0))
         (uses (choose-uses writer name (choose-one-of source 0 1 1))))
    (add-statement draft (make-own-loop (writer-type writer) counter ending uses reads-next))

    (when (is-chosen source 0.5d0)
      (add-statement draft (make-sum-use name 5)))))

(defun write-counting (source name)
  (let* ((type (choose-one-of source "u8" "u8" "u16"))
         (writer (make-writer :source source :type type)))
    (loop repeat (choose-one-of source 1 1 2)
          do (funcall (choose-one-of source 'add-range-loop 'add-own-loop 'add-own-loop) writer))

    (make-counting :name name :statements (list-statements (writer-draft writer)))))

(defun print-counting (counting)
  (let ((lines (append (list "var total: u64 = start")
                       (list-lines (counting-statements counting))
                       (list "_ = list[0]" "total"))))
    (format nil "~a(list: [u32; ~d], start: u32) = u64 {~%~a~%}~%~%"
            (counting-name counting)
            *list-size*
            (indent-lines lines 1))))

(defun work-out-counting (counting items start)
  (let ((frame (make-frame :items items :total start)))
    (catch 'leave
      (run-statements (counting-statements counting) frame)

      (frame-total frame))))

(defun make-items ()
  "The numbers of the list that every function reads."
  (coerce (loop for i below *list-size*
                collect (cut-number (* i 2654435761) "u32"))
          'vector))

(defun choose-calls (source countings)
  "Pairs of a function and the total that it starts with."
  (loop for counting in countings
        append (loop repeat *calls-of-each*
                     collect (cons counting (choose-one-of source 0 1 77 #xFFFFFFFF)))))

(defun print-calls (calls)
  (append (list "z = Atomic::read(zero)"
                (format nil "list: [u32; ~d] = map(0..~d, (at) -> ~
                             (wrap(at, u32) *% 2654435761) +% z)"
                        *list-size* (1- *list-size*)))
          (loop for (counting . start) in calls
                for index from 0
                append (print-logged-call index
                                          (counting-name counting)
                                          (format nil "list, z +% ~d" start)))))

(defun list-wanted (calls items)
  (loop for (counting . start) in calls
        for index from 0
        collect (format nil "~d ~d" index (work-out-counting counting items start))))

(defun write-program (seed)
  (let* ((source (make-chance (format nil "counters ~d" seed)))
         (proof (choose-proof source))
         (countings (loop for index below *function-count*
                          collect (write-counting source (format nil "count~d" index))))
         (calls (choose-calls source countings)))
    (make-program :text (print-whole-program (mapcar #'print-counting countings)
                                             (print-calls calls))
                  :wanted (list-wanted calls (make-items))
                  :proof proof)))
