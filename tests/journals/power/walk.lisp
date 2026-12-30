;;;; The events of a start, carried out on the model one at a time.

(in-package :journal-power)

(defun find-event-size (shape event)
  (if (= (event-kind event) +program+)
      (shape-unit shape)
      (shape-sector shape)))

(defun check-reach (shape step event)
  (let ((at (event-at event))
        (size (find-event-size shape event)))
    (when (or (plusp (mod at size)) (> (+ at size) (shape-size shape)))
      (fail-wrong "step ~D touches ~(0x~X~), which is no unit or no sector of the region"
                  step at))))

(defun write-unit (shape step event seen doubt)
  (let* ((at (event-at event))
         (end (+ at (shape-unit shape)))
         (data (event-data event)))
    (when (and (not (shape-repeats shape))
               (notevery (lambda (byte) (= byte #xFF)) (subseq seen at end))
               (not (is-all data 0)))
      (fail-wrong "step ~D writes a unit at ~(0x~X~) a second time" step at))

    (replace seen (and-octets (subseq seen at end) data) :start1 at)
    (replace doubt (and-octets (subseq doubt at end) data) :start1 at)))

(defun erase-sector (shape event seen doubt)
  (let* ((at (event-at event))
         (end (+ at (shape-sector shape))))
    (fill seen #xFF :start at :end end)
    (fill doubt 0 :start at :end end)))

(defun apply-event (shape step event seen doubt)
  (if (= (event-kind event) +program+)
      (write-unit shape step event seen doubt)
      (erase-sector shape event seen doubt)))

(defun walk-steps (shape state events)
  "A stream of (step told event seen doubt), with the flash as it is before each step. The last item
has no event and the flash after all of them. The flash of an item holds until the next one."
  (let ((seen (copy-seq (state-seen state)))
        (doubt (copy-seq (state-doubt state)))
        (step 0)
        (told 0)
        (pending nil)
        (is-over nil))
    (labels ((advance ()
               (when pending
                 (apply-event shape step pending seen doubt)
                 (setf pending nil))

               (loop while (and events (is-tell (first events)))
                     do (incf told)
                        (pop events))

               (cond (events
                      (incf step)
                      (setf pending (pop events))
                      (check-reach shape step pending)

                      (cons (list step told pending seen doubt) #'advance))
                     ((not is-over)
                      (setf is-over t)

                      (cons (list (1+ step) told nil seen doubt) #'advance)))))
      #'advance)))

(defun replay-events (shape state events)
  "The flash after all events."
  (let ((last-item nil))
    (loop for pair = (funcall (walk-steps shape state events)) then (funcall (cdr pair))
          while pair
          do (setf last-item (car pair)))

    (destructuring-bind (step told event seen doubt) last-item
      (declare (ignore step told event))

      (make-state seen doubt))))
