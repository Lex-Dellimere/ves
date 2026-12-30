;;;; The source text of a program of several reactors.

(defpackage :reactors-print
  (:use :cl :ves-base :reactors-parts :reactors-lines)
  (:export #:print-network))

(in-package :reactors-print)

(defparameter *head* "type Parcel: record {
    kind: u8
    words: [u32; 3]
}

type Count: u32 $ {
    kept
}

type Pair: record {
    first: u32
    second: u32
} $ {
    kept
}

row: [u32; 8] = [3, 1, 4, 1, 5, 9, 2, 6]

")

(defun name-port-type (port)
  (if (is-wide port) "Parcel" "u32"))

(defun print-trigger (reaction)
  (let ((detail (reaction-detail reaction)))
    (ecase (reaction-trigger reaction)
      (:start "on start")
      (:every (format nil "on every ~dms" detail))
      (:input (format nil "on input ~a(~a)" detail (if (is-wide detail) "parcel" "value"))))))

(defun print-log-body (reaction network)
  (format nil "        Show::unsigned(out, ~d)
        Show::unsigned(out, value)
        Show::line(out)
        seen = seen +% 1
        when seen == ~d {
            true -> Linux::exit(0)
            false -> none
        }
"
          (position (reaction-detail reaction)
                    (reactor-inputs (network-log network))
                    :test #'string=)
          (network-value-count network)))

(defun print-body (reaction)
  (let ((reactor (reaction-reactor reaction))
        (is-input (eq (reaction-trigger reaction) :input)))
    (format nil "~:[~;        value = parcel.words[1]~%~]~
                 ~:[~;        _ = value~%~]~
                 ~{        _ = ~a~%~}~
                 ~:[~;        turns = turns +% 1~%        seen = seen +% 1~%~]~a"
            (and is-input (is-wide (reaction-detail reaction)))
            is-input
            (list-state-names reactor)
            (reactor-has-ghost reactor)
            (print-statements (reaction-lines reaction) "        "))))

(defun print-claims (reaction)
  (let ((claims (append (when (reaction-priority reaction)
                          (list (format nil "priority ~d" (reaction-priority reaction))))
                        (when (reaction-overrun reaction)
                          (list (format nil "overrun ~a" (reaction-overrun reaction)))))))
    (if claims
        (format nil " $ {~%~{        ~a~%~}    }" claims)
        "")))

(defun print-reaction (reaction network)
  (format nil "~%    ~a {~%~a    }~a~%"
          (print-trigger reaction)
          (if (eq (reaction-reactor reaction) (network-log network))
              (print-log-body reaction network)
              (print-body reaction))
          (print-claims reaction)))

(defun print-state (reactor name value)
  "Nothing for the second field of the pair and the later items of the list."
  (cond
    ((string= name "count")
     (format nil "    var count: Count = ~d~%" value))
    ((string= name "pair.first")
     (format nil "    var pair: Pair = Pair { first = ~d, second = ~d }~%"
             value
             (find-state-value reactor "pair.second")))
    ((string= name "list[0]")
     (format nil "    var list: [u32; 3] = [~{~d~^, ~}]~%"
             (loop for place below 3
                   collect (find-state-value reactor (format nil "list[~d]" place)))))
    ((or (starts-with "pair" name) (starts-with "list" name)) "")
    (t (format nil "    var ~a: u32 = ~d~%" name value))))

(defun print-states (reactor)
  (format nil "~{~a~}~:[~;    var turns: u32 = 0~%    ghost var seen: u32 = 0~%~
               ~4t? seen == turns~%~]"
          (loop for (name . value) in (reactor-states reactor)
                collect (print-state reactor name value))
          (reactor-has-ghost reactor)))

(defun print-ports (direction ports)
  (format nil "~{~a~}"
          (loop for port in ports
                collect (format nil "    ~a ~a: ~a~%" direction port (name-port-type port)))))

(defun print-reactor-block (reactor network)
  (format nil "reactor ~a {~%~:[~;    owns out: Stdout = stdout~%~]~a~a~a~{~a~}}~%~%"
          (reactor-name reactor)
          (eq reactor (network-log network))
          (print-states reactor)
          (print-ports "input" (reactor-inputs reactor))
          (print-ports "output" (reactor-outputs reactor))
          (loop for reaction in (reactor-reactions reactor)
                collect (print-reaction reaction network))))

(defun print-wire (wire)
  (format nil "connect ~a.~a -> ~a.~a~%"
          (wire-source wire) (wire-port wire) (wire-target wire) (wire-input wire)))

(defun print-network (network)
  (format nil "~a~{~a~}~{~a~}"
          *head*
          (loop for reactor in (network-order network)
                collect (print-reactor-block reactor network))
          (mapcar #'print-wire (network-wires network))))
