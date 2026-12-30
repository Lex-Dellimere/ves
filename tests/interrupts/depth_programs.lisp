;;;; Programs in which each level is interrupted at its deepest point by the next more urgent one,
;;;; so that a run needs nearly all of the stack that the build works out.

(defpackage :interrupts-depth-programs
  (:use :cl :ves-base/seeded-random)
  (:export #:draw-levels #:print-depth-program))

(in-package :interrupts-depth-programs)

(defstruct level
  "The code of one reaction. The schedule has no line and no priority. Each step is a list of its
kind and its size, and calls the next one."
  number
  line-name
  line-number
  priority
  ;; A line that never comes, for a second reaction at this level that needs little.
  idle-line
  steps)

(defparameter *rounds-of-a-leaf* 200)

(defparameter *urgent-priorities* '(1 2 3 5 6 7 9 10 11 13 14))

(defun draw-step (source)
  "An array of words, values that live over a call, or a function that calls itself."
  (ecase (draw-below source 5)
    ((0 1) (list :array (choose source '(4 8 16 32 64))))
    ((2 3) (list :values (draw-inclusive source 3 18)))
    (4 (list :climb (draw-inclusive source 2 12)))))

(defun draw-steps (source)
  (loop repeat (draw-inclusive source 1 4)
        collect (draw-step source)))

(defun draw-levels (source all-lines most-levels)
  "The schedule first and the most urgent interrupt last. A line is a cons of its name and number."
  (let* ((count (draw-inclusive source 1 most-levels))
         (lines (choose-some source all-lines count))
         (idle-lines (set-difference all-lines lines))
         (priorities (sort (choose-some source *urgent-priorities* count) #'>)))
    (cons (make-level :number 0 :steps (draw-steps source))
          (loop for number from 1
                for (line-name . line-number) in lines
                for priority in priorities
                collect (make-level :number number
                                    :line-name line-name
                                    :line-number line-number
                                    :priority priority
                                    :idle-line (when (and idle-lines (zerop (draw-below source 2)))
                                                 (car (pop idle-lines)))
                                    :steps (draw-steps source))))))

(defun name-step (level index)
  "The step behind the last one is the leaf."
  (if (< index (length (level-steps level)))
      (format nil "down_~d_~d" (level-number level) index)
      (format nil "leaf_~d" (level-number level))))

(defun print-array-step (name inner size)
  (format nil "~a(seed: u32) = u32 {
    var held: [u32; ~d] = map(0..~d, (at) -> (seed *% 31) +% wrap(at, u32))
    place = wrap(seed, usize) & ~d
    held[place] = seed ^ 0x5A5A
    inner = ~a(held[(place + 3) & ~d])

    held[wrap(inner, usize) & ~d] +% held[place] +% inner
}
"
          name size (1- size) (1- size) inner (1- size) (1- size)))

(defun print-values-step (name inner count)
  "Each value is made from the one before it, and all are read behind the call."
  (format nil "~a(seed: u32) = u32 {
    value0 = seed +% 77
~{    ~a~%~}    inner = ~a(value~d)
    var total: u32 = inner
~{    ~a~%~}
    total
}
"
          name
          (loop for index from 1 below count
                collect (format nil "value~d = (value~d *% ~d) ^ (value~d >> ~d)"
                                index (1- index) (+ 3 (* 2 index)) (1- index)
                                (1+ (mod index 9))))
          inner (1- count)
          (loop for index from (1- count) downto 0
                collect (format nil "total = (total *% 5) ^ value~d" index))))

(defun print-climb-step (name inner depth)
  (format nil "climb_~a(left: u32, seed: u32) = u32 {
    when left {
        0 -> ~a(seed)
        _ -> (climb_~a(left - 1, seed *% 3) *% 7) +% seed
    }
} $ {
    depth ~d
}

~a(seed: u32) = u32 -> climb_~a(~d, seed)
"
          name inner name (1+ depth) name name depth))

(defun print-step (name inner step)
  (destructuring-bind (kind size) step
    (ecase kind
      (:array (print-array-step name inner size))
      (:values (print-values-step name inner size))
      (:climb (print-climb-step name inner size)))))

(defun print-leaf (level next)
  "The next level comes here, while all callers wait, and the leaf stays until it has come."
  (format nil "~a(seed: u32) = u32 {
~@[    Pending::set(~d)~%~]
    for at in 1..~d, reduce mixed: u32 = seed {
        (mixed *% 31) ^ (mixed >> 7) ^ at
    }
}
"
          (name-step level (length (level-steps level)))
          (when next (level-line-number next))
          *rounds-of-a-leaf*))

(defun print-functions (level next)
  "The leaf first, though the order means nothing."
  (cons (print-leaf level next)
        (loop for step in (level-steps level)
              for index from 0
              collect (print-step (name-step level index) (name-step level (1+ index)) step))))

(defun print-idle-reactor (level)
  (format nil "
reactor Idle~d {
    on interrupt ~a {
        Atomic::add(result, 1)
    } $ {
        priority ~d
    }
}
"
          (level-number level) (level-idle-line level) (level-priority level)))

(defun print-reaction (level)
  (format nil "reactor Level~d {
    on ~a {
        Atomic::add(result, ~a(Atomic::read(zero)))
    }~@[ $ {
        priority ~d
    }~]
}
~@[~a~]"
          (level-number level)
          (if (level-line-name level)
              (format nil "interrupt ~a" (level-line-name level))
              "every 2ms")
          (name-step level 0)
          (level-priority level)
          (when (level-idle-line level)
            (print-idle-reactor level))))

(defparameter *ending* "reactor Ending {
    on every 5ms {
        Bare::exit(wrap(Atomic::read(result) & 0, u8))
    }
}
")

(defun print-depth-program (levels)
  (format nil "zero: atomic u32 = 0

result: atomic u32 = 0

~{~a~%~}~a"
          (loop for (level next) on levels
                append (print-functions level next)
                collect (print-reaction level))
          *ending*))
