;;;; Runs a program in QEMU and keeps its registers and its stack where a secret must be gone.

(require :base (merge-pathnames "../base.lisp" *load-truename*))
(require :questions (merge-pathnames "../questions.lisp" *load-truename*))
(require :targets (merge-pathnames "targets.lisp" *load-truename*))
(require :symbols (merge-pathnames "symbols.lisp" *load-truename*))
(require :debugger (merge-pathnames "debugger.lisp" *load-truename*))

(defpackage :stops
  (:use :cl :questions :targets :symbols :debugger)
  (:import-from :ves-base #:with-program #:send-input #:close-input #:with-work-folder #:join-path
                #:contains #:project-path)
  (:export #:*stopped-targets* #:machine #:find-machine #:machine-width #:machine-names
           #:stop #:stop-moment #:stop-registers #:stop-stack #:stop-low #:stop-pointer
           #:list-stops))

(in-package :stops)

(defconstant +reach+ (* 128 1024)
  "The bytes below the stack pointer that are kept.")

(defconstant +reach-above+ (* 64 +reach+)
  "The bytes above the stack pointer that are kept at the end, as far as there is a stack.")

(defconstant +piece+ 1024)
(defconstant +pipe-size+ 65536)

(defstruct machine
  "The numbers of the stack pointer, of the counter, of the register that holds the way back, which
x86-64 lacks, and of the call that ends a program. width counts the bytes of a register."
  target command width pointer counter link ending names)

(defun number-names (letter count)
  (loop for number below count
        collect (format nil "~A~D" letter number)))

(defparameter *machines*
  (list (make-machine :target "LinuxX86_64" :command '("qemu-x86_64") :width 8
                      :pointer 7 :counter 16 :link nil :ending 231
                      :names (append '("rax" "rbx" "rcx" "rdx" "rsi" "rdi" "rbp" "rsp" "r8" "r9")
                                     '("r10" "r11" "r12" "r13" "r14" "r15" "rip")))
        (make-machine :target "LinuxThumb" :command (find-runner "LinuxThumb") :width 4
                      :pointer 13 :counter 15 :link 14 :ending 248
                      :names (append (number-names "r" 13) '("sp" "lr" "pc")))
        (make-machine :target "LinuxRISCV32" :command (find-runner "LinuxRISCV32") :width 4
                      :pointer 2 :counter 32 :link 1 :ending 94
                      :names (append (number-names "x" 32) '("pc")))))

(defparameter *stopped-targets* (mapcar #'machine-target *machines*))

(defun find-machine (target)
  (find target *machines* :key #'machine-target :test #'string=))

(defstruct stop
  "low is the address of the first byte of the stack that is kept, and pointer the stack pointer."
  moment registers stack low pointer)

(defstruct walk
  "One run under the debugger, and the addresses at which it stops."
  port machine (places '()))

(defun stop-at (walk address)
  (unless (member address (walk-places walk))
    (ask (walk-port walk) (format nil "Z0,~(~X~),2" address))
    (push address (walk-places walk))))

(defun read-registers (walk)
  (parse-octets (ask (walk-port walk) "g")))

(defun join-little (octets)
  (loop for octet across octets
        for shift from 0 by 8
        sum (ash octet shift)))

(defun read-register (walk number)
  (let ((width (machine-width (walk-machine walk))))
    (join-little (subseq (read-registers walk) (* number width) (* (1+ number) width)))))

(defun read-counter (walk)
  (read-register walk (machine-counter (walk-machine walk))))

(defun step-over (walk)
  "Leaves the place of a stop, which would hold the program again at once. Gives whether the next
instruction has a stop too."
  (let ((address (read-counter walk))
        (port (walk-port walk)))
    (when (member address (walk-places walk))
      (ask port (format nil "z0,~(~X~),2" address))
      (ask port "s")
      (ask port (format nil "Z0,~(~X~),2" address))

      (and (member (read-counter walk) (walk-places walk)) t))))

(defun go-on (walk)
  "Runs to the next stop. Gives nil when the program is about to end."
  (or (step-over walk)
      (let ((answer (ask (walk-port walk) "c")))
        (and answer
             (find (char answer 0) "TS")
             (not (contains "syscall" answer))))))

(defun clear-mark (address walk)
  "The lowest bit of an address only marks Thumb code."
  (if (string= (machine-target (walk-machine walk)) "LinuxThumb")
      (logandc2 address 1)
      address))

(defun find-caller (walk)
  "Where the function that has just been entered will return to."
  (let* ((machine (walk-machine walk))
         (link (machine-link machine)))
    (if link
        (clear-mark (read-register walk link) walk)
        (join-little (read-memory (walk-port walk)
                                  (read-register walk (machine-pointer machine))
                                  (machine-width machine))))))

(defun read-stack (walk low high)
  "The bytes from low on, up to high or to the end of the stack."
  (let ((pieces '()))
    (handler-case
        (loop for address from low below high by +piece+
              do (push (read-memory (walk-port walk) address (min +piece+ (- high address)))
                       pieces))
      (no-memory () nil))

    (apply #'concatenate '(simple-array (unsigned-byte 8) (*)) (nreverse pieces))))

(defun keep-stop (walk moment above)
  "above counts the bytes above the stack pointer that are kept too."
  (let* ((pointer (read-register walk (machine-pointer (walk-machine walk))))
         (low (- pointer +reach+)))
    (make-stop :moment moment
               :registers (read-registers walk)
               :stack (read-stack walk low (+ pointer above))
               :low low
               :pointer pointer)))

(defun list-entries (symbols names)
  "Pairs of an address and the name of the function that starts there."
  (loop for name in names
        append (loop for address in (find-addresses symbols name)
                     collect (cons address name))))

(defun walk-program (walk symbols names)
  "The stops after each return from one of the functions, before the answer and at the end."
  (let ((entries (list-entries symbols names))
        (answers (find-addresses symbols "answer"))
        (returns '())
        (stops '()))
    (dolist (address (append (mapcar #'car entries) answers))
      (stop-at walk address))

    (loop while (go-on walk)
          do (let* ((address (read-counter walk))
                    (returned (cdr (assoc address returns)))
                    (entered (cdr (assoc address entries))))
               (when returned
                 (push (keep-stop walk (format nil "after ~A" returned) 0) stops))

               (when (member address answers)
                 (push (keep-stop walk "before the answer" 0) stops))

               (when entered
                 (let ((caller (find-caller walk)))
                   (push (cons caller entered) returns)
                   (stop-at walk caller)))))

    (push (keep-stop walk "at the end" +reach-above+) stops)

    (nreverse stops)))

(defun open-walk (path target)
  "The program stops when it is about to end."
  (let ((machine (find-machine target))
        (port (open-port path :confirms t)))
    (ask port (format nil "QCatchSyscalls:1;~(~X~)" (machine-ending machine)))

    (make-walk :port port :machine machine)))

(defun send-question (running question)
  "The program reads it only later, so all of it has to fit into the pipe."
  (let ((packed (pack-question question)))
    (assert (< (length packed) +pipe-size+))
    (send-input running packed)
    (close-input running)))

(defun close-walk (walk)
  "Ends the program, which would otherwise wait for the debugger."
  (send-packets (walk-port walk) "k")
  (close-port (walk-port walk)))

(defun list-stops (program target question names)
  "Every stop of one run. The stack is the part below its pointer, and all of it at the end."
  (with-work-folder (folder)
    (let ((path (join-path folder "port")))
      (with-program (running (append (machine-command (find-machine target))
                                     (list "-g" path program)))
        (send-question running question)

        (let ((walk (open-walk path target)))
          (unwind-protect (walk-program walk (read-symbols program) names)
            (close-walk walk)))))))

(provide :stops)
