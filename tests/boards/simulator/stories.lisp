;;;; Things that go on over time, told as steps with waits between them.

(defpackage :stories
  (:use :cl)
  (:export #:story #:make-story #:in-turn #:wait #:begin-story #:end-story #:go-on-with-story
           #:is-told #:story-due))

(in-package :stories)

(defstruct story
  "Read-time gives the present time. Next is the function that goes on at the time due."
  (read-time (constantly 0d0) :type function)
  (due nil :type (or null double-float))
  (next nil :type (or null function))
  (is-told nil :type boolean))

(defun is-told (story)
  "Whether the story has begun. It stays so after its last step."
  (story-is-told story))

(defmacro in-turn (&body steps)
  "Runs steps one after another. A step (:then NAME CALL) gives CALL one more argument, a function
that goes on with the steps behind it and takes the value they know as NAME. The call itself comes
back at once, so such a step has to stand where nothing else follows."
  (destructuring-bind (step . others) steps
    (cond ((and (consp step) (eq (first step) :then))
           (destructuring-bind (name call) (rest step)
             (let ((name (or name (gensym "TIME"))))
               `(,@call (lambda (,name)
                          (declare (ignorable ,name))
                          (in-turn ,@others))))))
          (others `(progn ,step (in-turn ,@others)))
          (t step))))

(defun wait (story seconds next)
  "Goes on with next once so many seconds have passed."
  (setf (story-due story) (+ (funcall (story-read-time story)) seconds))
  (setf (story-next story) next))

(defun begin-story (story seconds first-step)
  (setf (story-is-told story) t)
  (wait story seconds first-step))

(defun end-story (story)
  "Forgets the story, so that it can begin anew."
  (setf (story-is-told story) nil)
  (setf (story-due story) nil)
  (setf (story-next story) nil))

(defun go-on-with-story (story now)
  "Runs each step that is due, and gives the time of the next one or NIL."
  (loop while (and (story-due story) (>= now (- (story-due story) 1d-12)))
        do (let ((next (story-next story)))
             (setf (story-due story) nil)
             (setf (story-next story) nil)
             (funcall next nil)))

  (story-due story))
