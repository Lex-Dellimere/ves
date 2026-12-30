;;;; Tests of one journal and of several, over turns of the sectors.

(in-package :journal-power)

(defun test-one (bench)
  "One journal, over more than two turns of the sectors."
  (loop for (name . shape) in (list-chips bench)
        sum (let ((commands (append (list-looks 1)
                                    (list-stores (floor (* (count-places-of-sector shape) 5) 2)))))
              (cut-run bench
                       (format nil "one ~A" name)
                       (make-exploration (find-one-journal bench shape))
                       (blank-state shape)
                       commands
                       (list-nothing 1)))))

(defun list-three-journals ()
  (list (plain-journal "Settings") (long-journal 9 "Table") (plain-journal "Counts")))

(defun list-mixed-stores (shape journals)
  "Commits in which the first journal comes most often."
  (loop with owners = (vector 0 0 1 0 (mod 2 journals))
        for index below (* 2 (count-places-of-sector shape 13))
        append (list-stores 1 :owner (aref owners (mod index 5)) :first (1+ index))))

(defun cut-several (bench name chip journals)
  (let* ((shape (make-shape (shape-unit chip)
                            (max (shape-sector chip) 1024)
                            (shape-count chip)
                            :repeats (shape-repeats chip)))
         (program (find-program bench (format nil "several_~D" journals) shape
                                (subseq (list-three-journals) 0 journals))))
    (cut-run bench
             (format nil "several ~A, ~D journals" name journals)
             (make-exploration program :journals journals)
             (blank-state shape)
             (append (list-looks journals) (list-mixed-stores shape journals))
             (list-nothing journals))))

(defun test-several (bench)
  "Two and three journals beside each other, whose values have different sizes."
  (loop for (name . chip) in (list-chips bench "F405" "G4" "Pico2" "H7" "many")
        sum (loop for journals in '(2 3)
                  sum (cut-several bench name chip journals))))

(defun test-two-regions (bench)
  "Two journals, each in a region of its own."
  (let* ((shape (make-shape 4 512 4))
         (program (find-program bench "two_regions" shape
                                (list (plain-journal "Settings" "first" "store")
                                      (plain-journal "Counts" "second" "other"))
                                :regions '(("first" 0 1024) ("second" 1024 1024))
                                :owned '(("store" "first") ("other" "second"))
                                :prepared "other"))
         (commands (append (list-looks 2)
                           (loop for index below (* 3 (count-places-of-sector shape))
                                 append (list-stores 1 :owner (mod index 2) :first (1+ index))))))
    (cut-run bench
             "two regions"
             (make-exploration program :journals 2)
             (blank-state shape)
             commands
             (list-nothing 2))))

(defun test-full (bench)
  "A program that never calls prepare. After Full the earlier value stands."
  (loop for (name . shape) in (list-chips bench "F405" "G4")
        sum (let ((commands (append (list-looks 1)
                                    (list-stores (* 3 (count-places-of-sector shape))
                                                 :kind +commit+)
                                    (list-looks 1))))
              (cut-run bench
                       (format nil "full ~A" name)
                       (make-exploration (find-one-journal bench shape))
                       (blank-state shape)
                       commands
                       (list-nothing 1)))))

(defun cut-largest (bench shape)
  (let* ((size (- 4096 (* 2 (shape-unit shape)) 16))
         (program (find-program bench "largest" shape (list (long-journal size))))
         (commands (append (list-looks 1)
                           (list-stores (+ (count-places-of-sector shape (+ size 4)) 3))))
         (exploration (make-exploration program)))
    (setf (exploration-log-size exploration)
          (+ #x8000 (floor (* 12 4096 (+ (shape-unit shape) 8)) (shape-unit shape))))

    (cut-run bench
             (format nil "largest, ~A" (describe-shape shape))
             exploration
             (blank-state shape)
             commands
             (list-nothing 1)
             :every (1+ (floor (* (options-every (bench-options bench)) 4096)
                               (* 8 (shape-unit shape)))))))

(defun test-largest (bench)
  "A value as large as a record takes. A record has a thousand units, so fewer steps are cut."
  (loop for shape in (list (make-shape 4 53248 2) (make-shape 256 65536 2))
        sum (cut-largest bench shape)))

(defun expect-migrated (old)
  "The condition of a value that the old version wrote, and of one that the later one wrote."
  (lambda (owner value)
    (declare (ignore owner))

    (cond ((= value 0) +never+)
          ((< value 1000) (logior #x10000 old))
          (t +current+))))

(defun cut-version (bench name shape old new)
  (let ((exploration (make-exploration (find-version bench old shape)
                             :later (find-version bench new shape)
                             :strict (expect-migrated old))))
    (cut-run bench
             (format nil "version ~D to ~D ~A" old new name)
             exploration
             (blank-state shape)
             (cons (list +recover+ 0)
                   (list-stores (floor (* (count-places-of-sector shape) 3) 2)))
             (list-nothing 1))))

(defun test-versions (bench)
  "A run of an old program that loses its power, and then a program with a later version."
  (loop for (name . shape) in (list-chips bench "F405" "G4" "Pico2" "H7")
        sum (loop for (old new) in '((1 2) (2 3) (1 3))
                  sum (cut-version bench name shape old new))))
