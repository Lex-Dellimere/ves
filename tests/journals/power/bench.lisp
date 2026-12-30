;;;; The chips, the programs built for them, and one run whose steps are all cut.

(in-package :journal-power)

(defstruct options
  chip
  part
  parts
  every
  seed
  quick
  first
  steady)

(defstruct bench
  folder
  work
  options
  (made (make-hash-table :test 'equal)))

(defparameter *chips*
  (list (cons "F405" (make-shape 4 512 2))
        (cons "bytes" (make-shape 4 512 2 :piece 1))
        (cons "halves" (make-shape 4 512 3 :piece 2))
        (cons "G4" (make-shape 8 1024 2 :repeats nil))
        (cons "H7" (make-shape 32 4096 2 :repeats nil))
        (cons "Pico2" (make-shape 16 4096 2 :repeats nil))
        (cons "pages" (make-shape 256 16384 2))
        (cons "many" (make-shape 4 384 5))
        (cons "G4 many" (make-shape 8 512 4 :repeats nil))
        (cons "Pico2 many" (make-shape 16 1024 4 :repeats nil))))

(defparameter *several-chips* '("F405" "G4" "Pico2" "H7" "many" "G4 many" "Pico2 many"))

(defun list-chips (bench &rest names)
  "The chips of a test as (name . shape), or the one that --chip names."
  (let ((wanted (options-chip (bench-options bench))))
    (loop for name in (or names (mapcar #'first *chips*))
          when (or (null wanted) (string= wanted name))
            collect (assoc name *chips* :test #'string=))))

(defun name-build (name shape)
  (format nil "~A_~D_~D_~D_~D_~:[False~;True~]"
          name (shape-unit shape) (shape-sector shape) (shape-count shape) (shape-piece shape)
          (shape-repeats shape)))

(defun find-program (bench name shape journals &key regions (prepared "storage") owned)
  "The program of these journals for a shape, built once."
  (let ((key (list name (describe-shape shape))))
    (or (gethash key (bench-made bench))
        (let ((path (build-program (bench-folder bench)
                                   (bench-work bench)
                                   (name-build name shape)
                                   shape
                                   (if owned
                                       (spell-program journals :regions owned :prepared prepared)
                                       (spell-program journals))
                                   :regions regions)))
          (setf (gethash key (bench-made bench)) (make-program-on-flash path shape))))))

(defun find-one-journal (bench shape)
  (find-program bench "one" shape (list (plain-journal))))

(defun find-version (bench number shape)
  (find-program bench (format nil "version_~D" number) shape (list (version-journal number))))

(defun close-bench (bench)
  (maphash (lambda (key program)
             (declare (ignore key))
             (close-program program))
           (bench-made bench))
  (clrhash (bench-made bench)))

(defun read-peak-memory ()
  "The most memory that the driver has held, in MB."
  (with-open-file (stream "/proc/self/status")
    (loop for line = (read-line stream nil)
          while line
          when (starts-with "VmHWM:" line)
            return (floor (parse-integer (second (split-words line))) 1024)
          finally (return 0))))

(defun measure-seconds (started)
  (round (- (get-internal-real-time) started) internal-time-units-per-second))

(defun spell-alarms ()
  (format nil "{~{~A~^, ~}}"
          (loop for (result . count) in *alarms*
                collect (format nil "~D: ~D" result count))))

(defun cut-run (bench name exploration state commands known &key move every)
  "Cuts every step of a run, prints the line of it and returns the count of wrong results."
  (let* ((options (bench-options bench))
         (started (get-internal-real-time))
         (begun (flash-program-starts (exploration-later exploration)))
         (steps (cut-everywhere exploration state commands known
                                :part (options-part options)
                                :parts (options-parts options)
                                :seed (options-seed options)
                                :deep (not (options-quick options))
                                :move move
                                :every (or every (options-every options)))))
    (print-now "~A: ~D steps, ~D cuts, ~D starts, wrong ~D, ~D MB, alarms ~A, ~D s"
               name steps (exploration-cases exploration)
               (- (flash-program-starts (exploration-later exploration)) begun)
               (exploration-wrong exploration) (read-peak-memory) (spell-alarms)
               (measure-seconds started))
    (setf *alarms* '())

    (exploration-wrong exploration)))

(defun count-places-of-sector (shape &optional (size 4))
  "The records that one sector takes, for values of size bytes."
  (let ((head (+ (floor (+ 15 (shape-unit shape)) (shape-unit shape)) 2))
        (record (1+ (floor (+ size (* 2 (shape-unit shape)) 11) (shape-unit shape)))))
    (floor (- (floor (shape-sector shape) (shape-unit shape)) head) record)))

(defun list-stores (count &key (owner 0) (first 1) (kind +store+))
  (loop for index below count
        collect (list (logior kind (ash owner 4)) (+ first index))))

(defun list-nothing (journals)
  "What journals that were never written may hold."
  (make-list journals :initial-element '(0)))
