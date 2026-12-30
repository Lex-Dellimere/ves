;;;; The text in Ves of a program with interrupts.

(defpackage :levels-text
  (:use :cl :ves-base :levels-program)
  (:import-from :shared-choices #:make-namer)
  (:export #:print-plan #:print-title))

(in-package :levels-text)

(defparameter *head* "type Count: u32 $ {
    kept
}

shared: atomic u32 = 0
asked: atomic u32 = 0

ask(line: usize) = none {
    when Atomic::read_and_add(asked, 1) {
        0..~d -> Pending::set(line)
        _ -> none
    }
}

climb(left: u32) = u32 {
    when left {
        0 -> 1
        _ -> climb(left - 1) +% 1
    }
} $ {
    depth ~d
}

")

(defparameter *ending* "reactor Ending {
    var rounds: u32 = 0

    on every 1ms {
        rounds = rounds +% 1
        when rounds {
            ~d -> {
                sum = Atomic::read(shared)
                Log::info(\"shared {sum}\")
                Bare::exit(0)
            }
            _ -> none
        }
    }
}

")

(defun print-expression (expression)
  (ecase (first expression)
    (:value "value")
    (:state (second expression))
    (:number (format nil "~d" (second expression)))
    (:do (destructuring-bind (sign left right) (rest expression)
           (format nil "(~a ~a ~a)" (print-typed left) sign (print-expression right))))))

(defun print-typed (expression)
  "A number alone gets its type."
  (if (eq (first expression) :number)
      (format nil "(~d as u32)" (second expression))
      (print-expression expression)))

(defun print-send (line pad namer)
  (let ((port (send-line-port line))
        (given (print-expression (send-line-value line)))
        (times (send-line-times line)))
    (if (= times 1)
        (format nil "~asend(~a, ~a)~%" pad port given)
        (let ((name (funcall namer "sent")))
          (format nil "~a~a: u32 = ~a~%~afor step in 1..~d {~%~a    send(~a, ~a +% (step as u32))
~a}~%"
                  pad name given pad times pad port name pad)))))

(defun print-send-until (line pad namer)
  (let ((name (funcall namer "sent"))
        (port (send-line-port line)))
    (format nil "~{~a~%~}"
            (list (format nil "~a~a: u32 = ~a" pad name (print-expression (send-line-value line)))
                  (format nil "~afor step in 1..~d {" pad (send-line-times line))
                  (format nil "~a    when step {" pad)
                  (format nil "~a        ~d -> {" pad (send-line-leaves line))
                  (format nil "~a            when ~a % ~d {" pad name (send-line-divisor line))
                  (format nil "~a                0 -> ret" pad)
                  (format nil "~a                _ -> none" pad)
                  (format nil "~a            }" pad)
                  (format nil "~a        }" pad)
                  (format nil "~a        _ -> send(~a, ~a +% (step as u32))" pad port name)
                  (format nil "~a    }" pad)
                  (format nil "~a}" pad)))))

(defun print-leave (line pad)
  (format nil "~awhen ~a % ~d {~%~a    ~d -> ret~%~a    _ -> none~%~a}~%"
          pad (print-typed (leave-line-value line)) (leave-line-divisor line)
          pad (leave-line-remainder line) pad pad))

(defun print-climb (line pad namer)
  (let ((name (funcall namer "height")))
    (format nil "~a~a = climb(~a % ~d)~%~aLog::info(\"height {~a}\")~%"
            pad name (print-typed (climb-line-value line)) (climb-line-divisor line) pad name)))

(defun print-say (line pad namer)
  (let ((name (funcall namer "told")))
    (format nil "~a~a: u32 = ~a~%~aLog::info(\"says {~a}\")~%"
            pad name (print-expression (say-line-value line)) pad name)))

(defun print-when-line (line pad namer board-lines)
  (let* ((inner (concatenate 'string pad "        "))
         (head (format nil "~awhen ~a % ~d {~%~a    ~d -> {~%"
                       pad (print-typed (when-line-value line)) (when-line-divisor line)
                       pad (when-line-remainder line)))
         (yes (print-lines (when-line-yes line) inner namer board-lines))
         (no (print-lines (when-line-no line) inner namer board-lines)))
    (format nil "~a~a~a        none~%~a    }~%~a    _ -> {~%~a~a        none~%~a    }~%~a}~%"
            head yes pad pad pad no pad pad pad)))

(defun print-line-text (line pad namer board-lines)
  (etypecase line
    (set-line (format nil "~a~a = ~a~%"
                      pad (set-line-name line) (print-expression (set-line-value line))))
    (send-line (if (send-line-leaves line)
                   (print-send-until line pad namer)
                   (print-send line pad namer)))
    (leave-line (print-leave line pad))
    (pend-line (let ((entry (assoc (pend-line-line line) board-lines :test #'string=)))
                 (format nil "~aask(~d)~%" pad (cdr entry))))
    (share-line (format nil "~aAtomic::add(shared, ~a)~%"
                        pad (print-expression (share-line-value line))))
    (divide-line (format nil "~a~a = 1000 / (~a % ~d)~%"
                         pad (divide-line-name line)
                         (print-typed (divide-line-value line)) (divide-line-divisor line)))
    (climb-line (print-climb line pad namer))
    (say-line (print-say line pad namer))
    (when-line (print-when-line line pad namer board-lines))))

(defun print-lines (lines pad namer board-lines)
  "The names that the lines declare count on through the rows of each when."
  (format nil "~{~a~}"
          (loop for line in lines
                collect (print-line-text line pad namer board-lines))))

(defun print-title (reaction)
  "The line that a reaction logs first."
  (if (eq (reaction-trigger reaction) :raw)
      (format nil "raw ~a" (reaction-detail reaction))
      (format nil "~a ~(~a~)~@[ ~a~]"
              (reactor-name (reaction-owner reaction))
              (reaction-trigger reaction)
              (reaction-detail reaction))))

(defun print-head-of-reaction (reaction)
  (let ((detail (reaction-detail reaction)))
    (ecase (reaction-trigger reaction)
      (:start "on start")
      (:every (format nil "on every ~dms" detail))
      (:interrupt (format nil "on interrupt ~a" detail))
      (:input (format nil "on input ~a(value)" detail))
      (:raw (format nil "interrupt ~a" detail)))))

(defun print-claims (reaction pad)
  (let* ((level (reaction-level reaction))
         (overrun (reaction-overrun reaction))
         (claims (append (when level
                           (list (format nil "priority ~d" level)))
                         (when overrun
                           (list (format nil "overrun ~a" overrun))))))
    (if claims
        (format nil " $ {~%~{~a    ~a~%~}~a}"
                (loop for claim in claims
                      append (list pad claim))
                pad)
        "")))

(defun list-state-rows (reaction pad)
  "The lines that log each state of the owner when the reaction ends."
  (let ((owner (reaction-owner reaction)))
    (when owner
      (loop for (name) in (reactor-states owner)
            for index from 0
            collect (format nil "~akept~d = ~a~%~aLog::info(\"  ~a {kept~d}\")~%"
                            pad index name pad (subseq name 0 (min 4 (length name))) index)))))

(defun print-reaction (reaction pad board-lines)
  (let ((inner (concatenate 'string pad "    "))
        (owner (reaction-owner reaction)))
    (format nil "~%~a~a {~%~@[~a    _ = value~%~]~aLog::info(\"~a\")~%~{~a~}~a~{~a~}~a}~a~%"
            pad
            (print-head-of-reaction reaction)
            (when (eq (reaction-trigger reaction) :input) pad)
            inner
            (print-title reaction)
            (when owner
              (loop for (name) in (reactor-states owner)
                    collect (format nil "~a_ = ~a~%" inner name)))
            (print-lines (reaction-lines reaction) inner (make-namer) board-lines)
            (list-state-rows reaction inner)
            pad
            (print-claims reaction pad))))

(defun print-states (states)
  "The three items of the list stand as one declaration, at the first of them."
  (flet ((find-value (name)
           (cdr (assoc name states :test #'string=))))
    (format nil "~{~a~}"
            (loop for (name . value) in states
                  collect (cond ((string= name "count")
                                 (format nil "    var count: Count = ~d~%" value))
                                ((string= name "list[0]")
                                 (format nil "    var list: [u32; 3] = [~d, ~d, ~d]~%"
                                         value (find-value "list[1]") (find-value "list[2]")))
                                ((starts-with "list" name) "")
                                (t (format nil "    var ~a: u32 = ~d~%" name value)))))))

(defun print-reactor-block (reactor board-lines)
  (format nil "reactor ~a {~%~a~{    input ~a: u32~%~}~{    output ~a: u32~%~}~{~a~}}~%~%"
          (reactor-name reactor)
          (print-states (reactor-states reactor))
          (reactor-inputs reactor)
          (reactor-outputs reactor)
          (loop for reaction in (reactor-reactions reactor)
                collect (print-reaction reaction "    " board-lines))))

(defun print-connection (link)
  (format nil "connect ~a.~a -> ~a.~a~%"
          (link-source link) (link-output link) (link-target link) (link-input link)))

(defun print-plan (plan board-lines)
  "The whole program, for a board with these interrupt lines."
  (format nil "~a~{~a~}~a~{~a~%~}~{~a~}"
          (format nil *head* (1- *most-asked*) *deepest-climb*)
          (loop for reactor in (plan-reactors plan)
                collect (print-reactor-block reactor board-lines))
          (format nil *ending* (plan-rounds plan))
          (loop for reaction in (plan-raws plan)
                collect (print-reaction reaction "" board-lines))
          (mapcar #'print-connection (plan-links plan))))
