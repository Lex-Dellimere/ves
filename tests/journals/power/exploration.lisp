;;;; Carries out many histories side by side, each of which asks for one start after another.

(in-package :journal-power)

;; A source of histories is a stream of (trace . history). A history is a function that gives its
;; first ask, and the then of an ask gives the next one, or NIL at the end.

(defconstant +most-memory+ (ash 1 30))

(defstruct (exploration (:constructor make-raw-exploration))
  program
  later
  journals
  strict
  limit
  fails
  look
  (wrong 0)
  (seen (make-hash-table :test 'equal))
  (cases 0)
  (serial 1000000)
  (sources '())
  (log-size #x8000)
  (settles t))

(defun make-exploration (program &key (journals 1) (strict t) later fails)
  (make-raw-exploration :program program
                        :later (or later program)
                        :journals journals
                        :strict strict
                        :limit 2
                        :fails fails
                        :look (list-looks journals)))

(defun exploration-shape (exploration)
  (flash-program-shape (exploration-program exploration)))

(defun spell-trace (trace)
  "A trace as Python writes it: the cuts of a history, or what seeds it."
  (flet ((spell-cut (cut)
           (destructuring-bind (step event name noise known) cut
             (format nil "(~D, (~D, ~D), '~A', (~{~D~^, ~}), (~{~A~^, ~}~@[~*,~]))"
                     step (event-kind event) (event-at event) name noise
                     (mapcar (lambda (set)
                               (format nil "frozenset({~{~D~^, ~}})" set))
                             known)
                     (= (length known) 1)))))

    (case (first trace)
      (:seed (format nil "(('~A', ~D),)" (second trace) (third trace)))
      (:failing (format nil "((~D, ~D),)" (second trace) (third trace)))
      (otherwise (format nil "[~{~A~^, ~}]" (mapcar #'spell-cut trace))))))

(defun note-wrong (exploration fault trace)
  (incf (exploration-wrong exploration))

  (when (<= (exploration-wrong exploration) (exploration-limit exploration))
    (print-now "WRONG ~A ~A" fault (spell-trace trace))))

(defun find-checksum (state)
  (flet ((sum (octets)
           (reduce (lambda (number byte) (logior (ash number 8) byte))
                   (sb-md5:md5sum-sequence octets)
                   :initial-value 0)))
    (logior (ash (sum (state-seen state)) 128) (sum (state-doubt state)))))

(defun note-new-state (exploration state known)
  "Whether this flash with these values is new. A checksum of it is kept, so memory stays small."
  (let ((mark (cons (find-checksum state) known)))
    (unless (gethash mark (exploration-seen exploration))
      (setf (gethash mark (exploration-seen exploration)) t))))

(defun add-source (exploration source)
  "The source that was added last goes first."
  (push source (exploration-sources exploration)))

(defun next-history (exploration)
  (loop while (exploration-sources exploration)
        do (let ((pair (funcall (first (exploration-sources exploration)))))
             (when pair
               (setf (first (exploration-sources exploration)) (cdr pair))
               (incf (exploration-cases exploration))

               (return (car pair)))

             (pop (exploration-sources exploration)))))

(defun take-histories (exploration most)
  "Starts at most so many histories, each as (trace . ask)."
  (loop repeat most
        for found = (next-history exploration)
        while found
        collect (cons (car found) (funcall (cdr found)))))

(defun group-by-program (exploration asks)
  "For each program the places of its asks, in the order in which the programs come."
  (let ((groups '()))
    (loop for ask in asks
          for place from 0
          for program = (or (ask-program ask) (exploration-later exploration))
          for group = (assoc program groups)
          do (if group
                 (push place (rest group))
                 (setf groups (append groups (list (list program place))))))

    (loop for (program . places) in groups
          collect (cons program (reverse places)))))

(defun run-batch (exploration asks)
  "Carries out starts, each on the later program unless it names another."
  (let ((made (make-array (length asks) :initial-element nil))
        (every-ask (coerce asks 'vector)))
    (loop for (program . places) in (group-by-program exploration asks)
          for results = (run-starts program
                                    (mapcar (lambda (place) (aref every-ask place)) places)
                                    (exploration-log-size exploration))
          do (loop for place in places
                   for result in results
                   do (setf (aref made place) result)))

    (coerce made 'list)))

(defun resume-history (exploration trace ask made)
  "The history with its next ask, or NIL once it has ended or has found something wrong."
  (handler-case (let ((next (funcall (ask-then ask) made)))
                  (when next
                    (cons trace next)))
    (wrong (fault)
      (note-wrong exploration fault trace)

      nil)))

(defun check-memory ()
  (when (> (sb-kernel:dynamic-usage) +most-memory+)
    (sb-ext:gc :full t)

    (when (> (sb-kernel:dynamic-usage) +most-memory+)
      (stop-run "the driver takes more than 1 GiB"))))

(defun run-histories (exploration)
  "Runs the histories of all sources until none is left."
  (let ((room (count-slots (exploration-later exploration) (exploration-log-size exploration)))
        (active '()))
    (loop
      (setf active (append active (take-histories exploration (- room (length active)))))

      (unless active
        (return))

      (let ((made (run-batch exploration (mapcar #'rest active))))
        (setf active (loop for (trace . ask) in active
                           for result in made
                           for next = (resume-history exploration trace ask result)
                           when next
                             collect next)))

      (when (> (exploration-wrong exploration) 1000)
        (stop-run "too many wrong results"))

      (check-memory))))

(defun check-replay (exploration state events after)
  (unless (is-same-state (replay-events (exploration-shape exploration) state events) after)
    (fail-wrong "the program and the model disagree about the flash")))

(defun ask-one (exploration state commands known then &key (noise *calm*) (strict :of-exploration))
  "A start inside a history, on the model as well. then gets its events, the flash after it and what
may be held."
  (make-ask
   :state state
   :commands commands
   :noise noise
   :then (lambda (made)
           (let* ((start (check-start made))
                  (events (started-events start))
                  (after (started-after start)))
             (check-replay exploration state events after)

             (funcall then
                      events
                      after
                      (judge commands events known nil
                             :strict (if (eq strict :of-exploration)
                                         (exploration-strict exploration)
                                         strict)
                             :fails (exploration-fails exploration)
                             :settles (exploration-settles exploration)))))))

(defun list-new-values (exploration)
  (incf (exploration-serial exploration) 10)

  (loop for turn below 3
        append (loop for owner below (exploration-journals exploration)
                     collect (list (logior +store+ (ash owner 4))
                                   (+ (exploration-serial exploration) turn)))))
