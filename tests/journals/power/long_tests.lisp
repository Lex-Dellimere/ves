;;;; Long histories, turning bits, a weak supply, failed steps and the driver of a chip.

(in-package :journal-power)

(defun spell-seed (options)
  (format nil "~D ~D" (options-seed options) (options-part options)))

(defun exchange-on (bench name shape)
  (multiple-value-bind (old new) (find-guest-and-host bench shape)
    (let ((options (bench-options bench))
          (exploration (make-exploration old :journals 2 :later new))
          (started (get-internal-real-time)))
      (run-exchanges exploration
                     (blank-state shape)
                     (1+ (floor 2000 (options-every options)))
                     (spell-seed options))
      (print-now "exchange ~A: ~D histories, ~D starts, wrong ~D, ~D s"
                 name (exploration-cases exploration)
                 (+ (flash-program-starts old) (flash-program-starts new))
                 (exploration-wrong exploration) (measure-seconds started))
      (close-bench bench)

      (exploration-wrong exploration))))

(defun test-exchange (bench)
  "Up to 120 starts in a row, in which an old program and a later one take turns."
  (loop for (name . chip) in (apply #'list-chips bench *several-chips*)
        sum (exchange-on bench name (widen-shape chip))))

(defun storm-on (bench name chip journals)
  (let* ((options (bench-options bench))
         (shape (make-shape (shape-unit chip)
                            (* (shape-sector chip) (if (= journals 1) 1 2))
                            (shape-count chip)
                            :repeats (shape-repeats chip)
                            :piece (shape-piece chip)))
         (program (find-program bench (format nil "storm_~D" journals) shape
                                (subseq (list-three-journals) 0 journals)))
         (exploration (make-exploration program :journals journals))
         (started (get-internal-real-time))
         (count (1+ (floor (floor 1000 (options-every options))
                           (if (< (shape-size shape) #x4000) 1 8)))))
    (run-storms exploration (blank-state shape) (list-nothing journals) count (spell-seed options))
    (print-now "storm ~A, ~D journals: ~D histories, ~D starts, wrong ~D, ~D s"
               name journals (exploration-cases exploration)
               (flash-program-starts (exploration-later exploration))
               (exploration-wrong exploration) (measure-seconds started))
    (close-bench bench)

    (exploration-wrong exploration)))

(defun test-storm (bench)
  "Up to 150 starts in a row, most of them cut."
  (loop for (name . chip) in (list-chips bench)
        sum (loop for journals in '(1 3)
                  sum (storm-on bench name chip journals))))

(defun list-turns (bench state)
  "The bit that doubtful cells read first, and the reads after which they turn."
  (unless (is-all (state-doubt state) 0)
    (loop for bit below 2
          append (loop for count from 1 below 260
                         by (1+ (floor (options-every (bench-options bench)) 25))
                       collect (list bit count)))))

(defun read-given (old new state turn)
  "What the later program gives after the old one has looked while the bits turn."
  (destructuring-bind (bit count) turn
    (let* ((left (run-one-start old state (list-looks 2) :noise (list bit (- 1 bit) count)))
           (value (run-one-start new (started-after left) (list-looks 2))))
      (third (find-if #'is-tell (started-events value))))))

(defstruct tally-of-turns
  (starts 0)
  (found 0))

(defun turn-after-cut (bench name old new cut kind after tally)
  (dolist (turn (list-turns bench after))
    (let ((given (read-given old new after turn)))
      (incf (tally-of-turns-starts tally))

      (unless (member given '(104 999))
        (incf (tally-of-turns-found tally))
        (print-line "WRONG ~A gives ~D, cut ~D, ~A, turn ~D" name given cut kind (second turn))))))


(defun turn-bits-on (bench name shape)
  (multiple-value-bind (old new) (find-guest-and-host bench shape)
    (let* ((commands (append (list-looks 2) (list (list +store+ 999))))
           (state (started-after
                   (run-one-start new (blank-state shape)
                                  (append (list-looks 2) (list-stores 4 :first 101)))))
           (writes (remove-if-not (lambda (event) (= (event-kind event) +program+))
                                  (started-events (run-one-start new state commands))))
           (tally (make-tally-of-turns)))
      (loop for write in writes
            for cut from 1
            do (let ((held (started-after (run-one-start new state commands :cut cut))))
                 (loop for (kind . after) in (list-all-torn shape write held (make-chance cut))
                       do (turn-after-cut bench name old new cut kind after tally))))
      (print-now "turning bits ~A: ~D starts of the older program, wrong ~D"
                 name (tally-of-turns-starts tally) (tally-of-turns-found tally))
      (close-bench bench)

      (tally-of-turns-found tally))))

(defun test-turning-bits (bench)
  "An older program copies a record of a later one whose last write was cut, and the doubtful bits
turn after each possible count of reads. The copy may not take a false bit."
  (loop for (name . chip) in (list-chips bench "G4" "Pico2" "H7")
        sum (turn-bits-on bench name (widen-shape chip))))

(defun stays-in-sector (program state)
  "Whether one more value goes behind the last one, with no copies into another sector."
  (let* ((events (started-events
                  (run-one-start program state (list (list +recover+ 0) (list +commit+ 9999)))))
         (told (loop for event in events
                     for index from 0
                     when (is-tell event)
                       collect index))
         (written (- (second told) (first told) 1))
         (unit (shape-unit (flash-program-shape program))))
    (and (= (third (first (last events))) 0)
         (<= (* written unit) (+ 4 (* 3 unit) 16)))))

(defun find-erase (events)
  "The steps of a start, and the place of its first erase among them or NIL."
  (let ((steps (remove-if #'is-tell events)))
    (values steps (position +erase+ steps :key #'event-kind))))

(defun count-cut-erases (program shape first-state chance)
  "How often a supply that fails in each erase lets one be begun."
  (let ((state first-state)
        (erases 0))
    (loop repeat 6
          do (multiple-value-bind (steps place)
                 (find-erase (started-events (run-one-start program state (list-looks 1))))
               (unless place
                 (return))

               (incf erases)

               (let* ((held (started-after
                             (run-one-start program state (list-looks 1) :cut (1+ place))))
                      (kinds (list-all-torn shape (nth place steps) held chance))
                      (chosen (choose chance '("nothing" "zeros" "any bits" "half"))))
                 (setf state (rest (assoc chosen kinds :test #'string=))))))

    erases))

(defun measure-weak-supply (name shape program)
  "The most erases that are begun while values fit."
  (loop with most = 0
        for count from 1 below (floor (* (count-places-of-sector shape) 5) 2)
        do (let* ((chance (make-chance (format nil "~A ~D" name count)))
                  (first-state (started-after
                                (run-one-start program (blank-state shape)
                                               (append (list-looks 1) (list-stores count)))))
                  (erases (count-cut-erases program shape first-state chance)))
             (setf most (max most (if (stays-in-sector program first-state) erases 0))))
        finally (return most)))

(defun test-weak-supply (bench)
  "A supply that fails in the erase of every start. While the current sector takes values, each
other sector may be begun once and no more."
  (let ((wrong 0))
    (loop for (name . shape) in (list-chips bench)
          do (let ((most (measure-weak-supply name shape (find-one-journal bench shape))))
               (when (>= most (shape-count shape))
                 (print-now "WRONG a cut erase is begun ~D times while values fit" most)
                 (incf wrong))

               (print-now "weak supply ~A: ~D erases at most while values fit, wrong ~D"
                          name most wrong)))

    wrong))

(defun test-failures (bench)
  "Every write and erase of a run fails once with the power on."
  (loop for (name . shape) in (list-chips bench)
        sum (let* ((exploration (make-exploration (find-one-journal bench shape)))
                   (started (get-internal-real-time))
                   (commands (append (list-looks 1)
                                     (list-stores
                                      (floor (* (count-places-of-sector shape) 5) 2))))
                   (steps (fail-everywhere exploration (blank-state shape) commands
                                           (list-nothing 1))))
              (print-now "failures ~A: ~D steps, ~D runs, wrong ~D, ~D s"
                         name steps (exploration-cases exploration) (exploration-wrong exploration)
                         (measure-seconds started))

              (exploration-wrong exploration))))

(defun test-driver (bench)
  "The driver of the STM32F405 with a model of its registers, in sectors 1 and 2 of 16 KiB."
  (let* ((shape (make-shape 4 16384 2))
         (name "driver of the STM32F405")
         (path (build-program (bench-folder bench) (bench-work bench) "driver" shape
                              (spell-program (list (long-journal 200)))
                              :regions '(("flash" #x4000 32768))
                              :driver (make-driver-of-chip :file "chips/STM32F405/flash.ves"
                                                           :offset #x4000)))
         (program (setf (gethash "driver" (bench-made bench))
                        (make-program-on-flash path shape)))
         (wrong (cut-run bench name (make-exploration program) (blank-state shape)
                         (append (list-looks 1)
                                 (list-stores (+ (count-places-of-sector shape 204) 6)))
                         (list-nothing 1)))
         (exploration (make-exploration program))
         (steps (fail-everywhere exploration (blank-state shape)
                                 (append (list-looks 1) (list-stores 5))
                                 (list-nothing 1))))
    (print-now "~A: ~D steps that fail, ~D runs, wrong ~D"
               name steps (exploration-cases exploration) (exploration-wrong exploration))

    (+ wrong (exploration-wrong exploration))))
