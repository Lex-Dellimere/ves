;;;; The World of a program that changes it: windows, jobs, choices, buffers and groups.

(defpackage :changes-model
  (:use :cl)
  (:export #:*wide* #:*word* #:add-capped
           #:window #:window-low #:window-high #:window-marks #:window-of #:clone-window
           #:replace-window
           #:job #:job-count #:job-tags #:job-of
           #:variant #:variant-tag #:variant-payload #:make-idle #:make-running #:make-waiting
           #:make-holding
           #:buffer #:buffer-used #:buffer-first #:buffer-last #:buffer-bytes #:clone-buffer
           #:group #:group-windows #:group-slots #:group-queue #:group-open #:clone-group
           #:replace-group
           #:world #:world-main #:world-buffer #:world-groups #:world-spare #:world-pick
           #:world-total #:new-world))

(in-package :changes-model)

(defparameter *wide* (ash 1 64))

(defparameter *word* (ash 1 32))

(defun add-capped (one two)
  "The sum of two u32 as +| gives it."
  (min (+ one two) (1- *word*)))

(defstruct window
  low
  high
  marks)

(defun window-of (low high marks)
  "A window with its own copy of the four marks."
  (make-window :low low :high high :marks (copy-seq marks)))

(defun clone-window (window)
  (window-of (window-low window) (window-high window) (window-marks window)))

(defun replace-window (target source)
  "Gives the target all that the source holds. The source has to be a copy of its own."
  (setf (window-low target) (window-low source))
  (setf (window-high target) (window-high source))
  (setf (window-marks target) (window-marks source)))

(defstruct job
  count
  tags)

(defun job-of (count)
  (make-job :count (mod count 1001)
            :tags (coerce (loop for at below 4
                                collect (mod (mod (+ count at) *wide*) 65536))
                          'vector)))

;; A slot of Ves. Nothing changes what it holds, so that copies of a group may share it.
(defstruct variant
  tag
  payload)

(defun make-idle ()
  (make-variant :tag :idle))

(defun make-running (job)
  (make-variant :tag :run :payload job))

(defun make-waiting (number)
  (make-variant :tag :wait :payload number))

(defun make-holding (window)
  (make-variant :tag :hold :payload window))

(defstruct buffer
  used
  first
  last
  bytes)

(defun clone-buffer (buffer)
  (make-buffer :used (buffer-used buffer)
               :first (buffer-first buffer)
               :last (buffer-last buffer)
               :bytes (copy-seq (buffer-bytes buffer))))

(defstruct group
  windows
  slots
  queue
  open)

(defun clone-group (group)
  (make-group :windows (map 'vector #'clone-window (group-windows group))
              :slots (copy-seq (group-slots group))
              :queue (copy-list (group-queue group))
              :open (clone-window (group-open group))))

(defun replace-group (target source)
  "Gives the target all that the source holds. The source has to be a copy of its own."
  (setf (group-windows target) (group-windows source))
  (setf (group-slots target) (group-slots source))
  (setf (group-queue target) (group-queue source))
  (setf (group-open target) (group-open source)))

(defun new-group (seed)
  (make-group :windows (coerce (loop for at below 3
                                     collect (window-of (+ seed at)
                                                        (+ (* seed 2) (* at 5))
                                                        (vector at 1 2 3)))
                               'vector)
              :slots (vector (make-running (job-of (+ seed 3))) (make-waiting seed) (make-idle))
              :queue (list (job-of seed))
              :open (window-of seed (+ seed 40) (vector 9 8 7 6))))

(defstruct world
  main
  buffer
  groups
  ;; A vector of one variant, so that the spare slot is a place like those of a group.
  spare
  pick
  total)

(defun new-world (number)
  "The World that the program builds for its argument."
  (make-world :main (window-of (mod number 1000) (+ (mod number 1000) 10) (vector 1 2 3 4))
              :buffer (make-buffer :used 0
                                   :first 1
                                   :last 2
                                   :bytes (make-array 8 :initial-element 0))
              :groups (vector (new-group 5) (new-group 11))
              :spare (vector (make-idle))
              :pick (mod number *word*)
              :total 1))
