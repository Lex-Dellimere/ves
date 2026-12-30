;;;; Long histories in which most starts end with a cut, some of them soon after the last one.

(in-package :journal-power)

(defstruct storm-run
  state
  known
  value
  reach
  chance
  rounds)

(defun draw-storm-commands (exploration run)
  "What one start of a storm is to do."
  (let ((chance (storm-run-chance run))
        (commands (copy-list (exploration-look exploration))))
    (loop repeat (draw-below chance 12)
          do (incf (storm-run-value run))
             (let ((owner (draw-below chance (exploration-journals exploration))))
               (setf commands (append commands
                                      (list (list (logior +store+ (ash owner 4))
                                                  (storm-run-value run))))))

             (when (= (draw-below chance 8) 0)
               (setf commands (append commands (list (list +prepare+ 0))))))

    (if (= (draw-below chance 6) 0)
        (append (exploration-look exploration) (list (list +prepare+ 0)))
        commands)))

(defun pick-torn-state (exploration events state chance)
  "One of the states that a cut in the last step of the events may leave."
  (let ((step (find-if-not #'is-tell events :from-end t)))
    (rest (choose chance (list-all-torn (exploration-shape exploration) step state chance)))))

(defun take-storm-result (exploration run commands made)
  (let* ((start (check-start made))
         (events (started-events start))
         (after (started-after start))
         (was-cut (started-was-cut start))
         (told (judge commands events (storm-run-known run) was-cut
                      :strict nil
                      :fails (exploration-fails exploration)
                      :settles (exploration-settles exploration))))
    (when (and (exploration-strict exploration) (exploration-settles exploration) (not was-cut))
      (judge (exploration-look exploration) events (storm-run-known run) t
             :told (* 2 (exploration-journals exploration))))

    (setf (storm-run-known run) told)
    (setf (storm-run-state run)
          (if was-cut
              (pick-torn-state exploration events after (storm-run-chance run))
              after))
    (decf (storm-run-rounds run))

    (ask-storm exploration run)))

(defun ask-storm (exploration run)
  (let ((chance (storm-run-chance run))
        (state (storm-run-state run)))
    (if (zerop (storm-run-rounds run))
        (ask-one exploration state (exploration-look exploration) (storm-run-known run)
                 (lambda (events after known)
                   (declare (ignore events after known))))
        (let* ((commands (draw-storm-commands exploration run))
               (cut (if (= (draw-below chance 6) 0)
                        0
                        (draw-range chance 1 (1+ (storm-run-reach run)))))
               (noise (draw-noise chance state)))
          (make-ask :state state
                    :commands commands
                    :cut cut
                    :noise noise
                    :then (lambda (made)
                            (take-storm-result exploration run commands made)))))))

(defun make-storm (exploration state known seed value)
  (lambda ()
    (let* ((chance (make-chance seed))
           (reach (choose chance '(3 8 20 60 200)))
           (rounds (draw-range chance 20 150)))
      (ask-storm exploration (make-storm-run :state state
                                             :known known
                                             :value value
                                             :reach reach
                                             :chance chance
                                             :rounds rounds)))))

(defun run-storms (exploration state known count seed &key (first 0))
  (add-source exploration
              (map-lazily (lambda (number)
                            (cons (list :seed seed number)
                                  (make-storm exploration state known
                                              (format nil "~A ~D" seed number)
                                              first)))
                          (loop for number below count
                                collect number)))
  (run-histories exploration))

;; The later program commits odd values, the old one even ones. The later one has to give the last
;; of all. The old one gives its own last value or the defaults when that one is odd or 0, and then
;; the same until the later one runs again. When cuts have filled the current sector, a prepare of
;; the old program that begins an erase may take its value.
(defstruct exchange-run
  state
  (last '(0))
  (own '(0))
  (other '(0))
  (value 0)
  reach
  chance
  rounds)

(defstruct turn
  "One start of an exchange."
  is-old
  state
  commands
  given)

(defun begins-erase (exploration events)
  "Whether a start erased, or wrote into the head of a sector, as it does before that."
  (let* ((shape (exploration-shape exploration))
         (first-place (layout-first-place (make-layout (shape-unit shape)))))
    (some (lambda (event)
            (or (= (event-kind event) +erase+)
                (and (= (event-kind event) +program+)
                     (< (mod (event-at event) (shape-sector shape)) first-place))))
          events)))

(defun draw-given (run is-old)
  "The values that one start of an exchange is given."
  (let ((chance (exchange-run-chance run))
        (given '()))
    (loop repeat (draw-below chance 10)
          do (incf (exchange-run-value run) 2)
             (let ((owner (draw-below chance 2)))
               (setf given (append given
                                   (list (list (logior +store+ (ash owner 4))
                                               (+ (exchange-run-value run) (if is-old 0 1))))))))

    (if (= (draw-below chance 6) 0)
        (list (list +prepare+ 0))
        given)))

(defun list-unread (values)
  "Those that the old program cannot read."
  (remove-if-not (lambda (value) (or (oddp value) (= value 0))) values))

(defun note-told (run turn told unread)
  (cond ((and (turn-is-old turn) told unread)
         (setf (exchange-run-own run) (list (first told)))
         (setf (exchange-run-last run)
               (if (member (first told) (exchange-run-last run))
                   (make-set (append unread (exchange-run-own run)))
                   unread)))
        (told
         (setf (exchange-run-last run) (list (first told))))))

(defun note-commits (run turn told)
  "What the commits of the first journal leave to be found."
  (loop for (what wanted) in (turn-given turn)
        for results = (append (nthcdr 4 told) (list nil)) then (rest results)
        while results
        when (= what +store+)
          do (let ((result (first results)))
               (setf (exchange-run-last run)
                     (if (eql result 0)
                         (list wanted)
                         (add-to-set wanted (exchange-run-last run))))

               (when (turn-is-old turn)
                 (setf (exchange-run-own run)
                       (if result
                           (list wanted)
                           (add-to-set wanted (exchange-run-own run))))))))

(defun widen-own (exploration run turn events)
  (cond ((turn-is-old turn)
         (when (and (turn-given turn)
                    (begins-erase exploration events)
                    (< (count-free-places (turn-state turn) (exploration-shape exploration)) 3))
           (setf (exchange-run-own run) (add-to-set 0 (exchange-run-own run)))))
        (t
         (setf (exchange-run-own run)
               (make-set (append (exchange-run-own run)
                                 (list 0)
                                 (remove-if-not #'evenp (exchange-run-last run))))))))

(defun take-exchange-result (exploration run turn made)
  (let* ((start (check-start made))
         (events (started-events start))
         (after (started-after start))
         (was-cut (started-was-cut start))
         (last (exchange-run-last run))
         (unread (list-unread last))
         (allowed (if (and (turn-is-old turn) unread)
                      (make-set (append (set-difference last unread) (exchange-run-own run)))
                      last))
         (known (judge (turn-commands turn) events (list allowed (exchange-run-other run)) was-cut
                       :strict nil))
         (told (list-results events)))
    (setf (exchange-run-other run) (second known))
    (note-told run turn told unread)
    (note-commits run turn told)
    (widen-own exploration run turn events)

    (setf (exchange-run-state run)
          (if was-cut
              (pick-torn-state exploration events after (exchange-run-chance run))
              after))
    (decf (exchange-run-rounds run))

    (ask-exchange exploration run)))

(defun ask-exchange (exploration run)
  (unless (zerop (exchange-run-rounds run))
    (let* ((chance (exchange-run-chance run))
           (state (exchange-run-state run))
           (is-old (= (draw-below chance 2) 0))
           (given (draw-given run is-old))
           (cut (if (= (draw-below chance 4) 0)
                    0
                    (draw-range chance 1 (1+ (exchange-run-reach run)))))
           (program (if is-old (exploration-program exploration) (exploration-later exploration)))
           (noise (draw-noise chance state))
           (turn (make-turn :is-old is-old
                            :state state
                            :commands (append (exploration-look exploration) given)
                            :given given)))
      (make-ask :state state
                :commands (turn-commands turn)
                :cut cut
                :noise noise
                :program program
                :then (lambda (made)
                        (take-exchange-result exploration run turn made))))))

(defun make-exchange (exploration state seed)
  (lambda ()
    (let* ((chance (make-chance seed))
           (reach (choose chance '(5 20 60 200)))
           (rounds (draw-range chance 20 120)))
      (ask-exchange exploration (make-exchange-run :state state
                                                   :reach reach
                                                   :chance chance
                                                   :rounds rounds)))))

(defun run-exchanges (exploration state count seed)
  "Histories in which an old program and a later one take turns, with cuts."
  (add-source exploration
              (map-lazily (lambda (number)
                            (cons (list :seed seed number)
                                  (make-exchange exploration
                                                 state
                                                 (format nil "~A ~D" seed number))))
                          (loop for number below count
                                collect number)))
  (run-histories exploration))
