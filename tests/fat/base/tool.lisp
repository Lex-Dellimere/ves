;;;; The program around the library, built for TARGET and run behind RUN, and what it says.

(in-package :card-tests)

(defvar *build-folder* nil
  "Where the programs of this run are built.")

(defstruct said
  words
  answer
  names)

(defstruct run
  said
  reads
  writes)

(defun split-at-most (text letter count)
  "Splits a text at a letter, into COUNT parts at most."
  (loop for begin = 0 then (1+ end)
        for number from 1
        for end = (when (< number count) (position letter text :start begin))
        collect (subseq text begin end)
        while end))

(defun split-at-last (text separator)
  "Gives the text in front of the last SEPARATOR and the one behind it."
  (let ((place (search separator text :from-end t)))
    (unless place
      (error "the program said ~s, without ~s" text separator))

    (values (subseq text 0 place) (subseq text (+ place (length separator))))))

(defun find-build (project)
  (join-path *build-folder* (base-name project)))

(defun build-project (project)
  "Builds a copy of a project for the target of the tests."
  (let* ((copy (copy-folder (project-path project) (find-build project) :except '("build")))
         (description (join-path copy "build.ves")))
    (write-text description
                (replace-text (read-text description)
                              "LinuxX86_64"
                              (environment-text "TARGET" "LinuxX86_64")))
    (run-checked (list (find-compiler) copy) :seconds 300)))

(defun build-tool ()
  (build-project "tests/fat/projects/tool"))

(defun find-tool-words ()
  "Gives the command in front of the program, if there is one, and the program."
  (append (split-words (environment-text "RUN" ""))
          (list (join-path (find-build "tests/fat/projects/tool") "build/program"))))

(defun make-content (seed count)
  "Gives the bytes that the program appends for a seed."
  (declare (type (unsigned-byte 32) seed count))

  (let ((octets (make-octets count)))
    (dotimes (i count octets)
      (setf (aref octets i)
            (ldb (byte 8 13) (ldb (byte 32 0) (* (+ seed i) 2654435761)))))))

(defun shift-sum (sum)
  "Moves a CRC with 32 bits on by one bit."
  (if (logbitp 0 sum)
      (logxor (ash sum -1) #xEDB88320)
      (ash sum -1)))

(defparameter *sum-table*
  (let ((table (make-array 256 :element-type '(unsigned-byte 32))))
    (dotimes (i 256 table)
      (setf (aref table i) i)

      (loop repeat 8
            do (setf (aref table i) (shift-sum (aref table i)))))))

(defun add-up-block (octets)
  "Gives the CRC with 32 bits of some bytes."
  (logxor #xFFFFFFFF
          (reduce (lambda (sum byte)
                    (logxor (ash sum -8) (aref *sum-table* (logand #xFF (logxor sum byte)))))
                  octets
                  :initial-value #xFFFFFFFF)))

(defun add-up-content (content)
  "Gives the sum that the program tells for a file: each block with the sum before it."
  (let ((total 0)
        (front (make-octets 4)))
    (loop for place below (length content) by 512
          for part = (subseq content place (min (length content) (+ place 512)))
          do (write-number front 0 4 total)
             (setf total (add-up-block (join-octets (list front part)))))

    total))

(defun gather-lines (lines)
  "Joins the names of a list with the line that ends it."
  (let ((said '())
        (names '()))
    (dolist (line lines (reverse said))
      (cond ((starts-with "name " line)
             (push (rest (split-at-most line #\Space 5)) names))
            (t (multiple-value-bind (words answer) (split-at-last line ": ")
                 (push (make-said :words words :answer answer :names (reverse names)) said)
                 (setf names '())))))))

(defun read-run (printed)
  "Reads what the program said. Its last line counts the blocks."
  (let* ((lines (split-lines printed))
         (counts (split-words (first (last lines)))))
    (make-run :said (gather-lines (butlast lines))
              :reads (parse-integer (second counts))
              :writes (parse-integer (third counts)))))

(defun run-tool (image commands &key target (seconds 100))
  "Runs commands on an image, writes the image that is left, and gives what was said."
  (let ((words (append (find-tool-words) (list image) (when target (list target)))))
    (read-run (decode-text (run-checked words
                                        :input (format nil "~{~a~%~}" commands)
                                        :seconds seconds)))))

(defun list-answers (run)
  (mapcar #'said-answer (run-said run)))
