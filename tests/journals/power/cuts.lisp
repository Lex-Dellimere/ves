;;;; Cuts the power at every step of a run, then at every step of the start that follows it.

;; After each cut recover may give the value whose commit had returned or the one that was being
;; written. Once it gave one of them, every later start gives the same one until the next commit.

(in-package :journal-power)

(defun look-again (exploration state known noises chance goes-on)
  "Starts that only look, one for each reading, and then new values for a history that goes on."
  (cond (noises
         (ask-one exploration state (exploration-look exploration) known
                  (lambda (events after known)
                    (declare (ignore events))
                    (look-again exploration after known (rest noises) chance goes-on))
                  :noise (first noises)))
        (goes-on
         (commit-new-values exploration state known chance))))

(defun commit-new-values (exploration state known chance)
  (let ((commands (append (exploration-look exploration)
                          (list-new-values exploration)
                          (subseq (exploration-look exploration)
                                  0
                                  (exploration-journals exploration)))))
    (ask-one exploration state commands known
             (lambda (events after known)
               (declare (ignore events))
               (ask-one exploration after (exploration-look exploration) known
                        (lambda (events after known)
                          (declare (ignore events after known)))
                        :noise (draw-noise chance after)))
             :noise (draw-noise chance state))))

(defun make-history (exploration state known noise chance trace &key deep goes-on)
  "The start after a cut, two more with other readings of doubtful bits, and new values."
  (lambda ()
    (ask-one exploration state (exploration-look exploration) known
             (lambda (events after judged)
               (when deep
                 (add-source exploration
                             (second-cuts exploration state events known
                                          (draw-child chance) trace)))

               (look-again exploration after judged (draw-noises chance after 2) chance goes-on))
             :noise noise)))

(defun second-cuts (exploration state events known chance trace)
  "The cuts in the start that follows a cut."
  (chain-streams
   (walk-steps (exploration-shape exploration) state events)
   (lambda (item)
     (destructuring-bind (step told event seen doubt) item
       (if (null event)
           #'empty-stream
           (let ((at-cut (judge (exploration-look exploration) events known t
                                :told told :strict nil :fails (exploration-fails exploration))))
             (stream-second-cases exploration at-cut chance trace
                                  step event seen doubt)))))))

(defun stream-second-cases (exploration at-cut chance trace step event seen doubt)
  (chain-streams
   (stream-torn-states (exploration-shape exploration) event seen doubt chance)
   (lambda (torn)
     (destructuring-bind (name . after) torn
       (if (not (note-new-state exploration after at-cut))
           #'empty-stream
           (let* ((noise (draw-noise chance after))
                  (here (append trace (list (list step event name noise at-cut))))
                  (kept (draw-child chance))
                  (goes-on (= (draw-below chance 4) 0)))
             (map-lazily #'identity
                         (list (cons here
                                     (make-history exploration after at-cut noise kept here
                                                   :goes-on goes-on))))))))))

(defstruct cutting
  "A run whose steps are cut: what was asked, what it did, and which of the steps to take."
  commands
  events
  known
  part
  parts
  every
  seed
  deep
  move)

(defun is-taken (cutting step)
  "Whether this part of this run cuts the step."
  (and (zerop (mod (1- step) (cutting-every cutting)))
       (= (mod (floor (1- step) (cutting-every cutting)) (cutting-parts cutting))
          (cutting-part cutting))))

(defun stream-first-cases (exploration cutting at-cut chance step event torn)
  (destructuring-bind (name . broken) torn
    (if (not (note-new-state exploration broken at-cut))
        #'empty-stream
        (map-lazily
         (lambda (noise)
           (let ((trace (list (list step event name noise at-cut)))
                 (kept (draw-child chance)))
             (cons trace (make-history exploration broken at-cut noise kept trace
                                       :deep (cutting-deep cutting) :goes-on t))))
         (draw-noises chance broken 2)))))

(defun cuts-of-step (exploration cutting step told event seen doubt)
  (let ((chance (make-chance (format nil "~D ~D" (cutting-seed cutting) step)))
        (at-cut (judge (cutting-commands cutting) (cutting-events cutting) (cutting-known cutting) t
                       :told told :strict nil :fails (exploration-fails exploration))))
    (when (cutting-move cutting)
      (setf at-cut (funcall (cutting-move cutting) at-cut)))

    (chain-streams
     (stream-torn-states (exploration-shape exploration) event seen doubt chance)
     (lambda (torn)
       (stream-first-cases exploration cutting at-cut chance step event torn)))))

(defun first-cuts (exploration cutting state)
  (chain-streams
   (walk-steps (exploration-shape exploration) state (cutting-events cutting))
   (lambda (item)
     (destructuring-bind (step told event seen doubt) item
       (if (or (null event) (not (is-taken cutting step)))
           #'empty-stream
           (cuts-of-step exploration cutting step told event seen doubt))))))

(defun run-script (exploration state commands known)
  "The run whose steps are cut, on the program of the exploration: its events, the flash after it
and what may be held."
  (let* ((start (run-one-start (exploration-program exploration) state commands))
         (events (started-events start))
         (after (started-after start))
         (is-later (eq (exploration-program exploration) (exploration-later exploration))))
    (check-replay exploration state events after)

    (values events
            after
            (judge commands events known nil
                   :strict (and is-later (exploration-strict exploration))
                   :fails (exploration-fails exploration)
                   :settles (exploration-settles exploration)))))

(defun cut-everywhere (exploration
                       state
                       commands
                       known
                       &key (part 0) (parts 1) (seed 1) (deep t) move (every 1))
  "Every step of a run, every kind of cut, and the same in the start after it. move turns the values
into those that the later program gives."
  (let ((events (run-script exploration state commands known)))
    (add-source exploration
                (first-cuts exploration
                            (make-cutting :commands commands
                                          :events events
                                          :known known
                                          :part part
                                          :parts parts
                                          :every every
                                          :seed seed
                                          :deep deep
                                          :move move)
                            state))
    (run-histories exploration)

    (count-if-not #'is-tell events)))
