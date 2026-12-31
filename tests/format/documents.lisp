;;;; The programs that the guide holds, as files with their texts.

(in-package :run-format)

(defstruct listing
  "A fenced block of a document, with the words in front of it."
  head
  line
  source
  before)

(defstruct example
  "A program of a document: its name and its files, each as its path and its text."
  name
  files)

(defun is-fence (line)
  (string= (string-trim '(#\Space #\Tab) line) "```"))

(defun find-closing-fence (lines index)
  (loop for last from (1+ index) below (length lines)
        when (is-fence (aref lines last))
          return last
        finally (error "a listing has no end")))

(defun read-lines (path)
  (coerce (split-text (read-text path) (string #\Newline)) 'vector))

(defun join-lines (lines start end)
  (format nil "~{~A~^~%~}" (coerce (subseq lines start end) 'list)))

(defun read-listings (path)
  "Each listing with the last heading and the last paragraph in front of it."
  (let ((lines (read-lines path))
        (found nil)
        (head "")
        (paragraph "")
        (index 0))
    (loop while (< index (length lines))
          for line = (aref lines index)
          for before = (aref lines (mod (1- index) (length lines)))
          do (when (starts-with "#" line)
               (setf head (string-left-trim "# " line)))

             (cond ((is-fence line)
                    (let ((last (find-closing-fence lines index)))
                      (push (make-listing :head head
                                          :line (+ index 2)
                                          :source (join-lines lines (1+ index) last)
                                          :before paragraph)
                            found)
                      (setf index last)))
                   ((string/= (string-trim '(#\Space #\Tab) line) "")
                    (setf paragraph
                          (if (or (string= (string-trim '(#\Space #\Tab) before) "")
                                  (is-fence before))
                              line
                              (concatenate 'string paragraph " " line)))))

             (incf index))

    (nreverse found)))

(defun list-declared (source)
  "The names that a listing declares."
  (append (mapcar #'second
                  (find-matches
                   "(?m)^(?:type|reactor|module|unit|frame) +(\\w+(?:::\\w+)*)" source))
          (mapcar #'second (find-matches "(?m)^(\\w+)[(:]" source))))

(defun name-module-file (module)
  (let ((spaced (replace-matches "(?<=[a-z0-9])(?=[A-Z])" module "_")))
    (format nil "src/~A.ves" (replace-text (string-downcase spaced) "::" "/"))))

(defun split-modules (source)
  "A file for each module of the listing, with the doc in front of it."
  (let ((files nil)
        (doc nil)
        (body nil))
    (dolist (line (split-text source (string #\Newline)))
      (let ((found (find-match "\\Amodule ([\\w:]+) \\{" line)))
        (cond (found
               (setf body (cons line doc))
               (setf doc nil)
               (push (cons (name-module-file (second found)) body) files))
              ((not body)
               (push line doc))
              (t
               (push line (cdr (first files)))

               (when (string= line "}")
                 (setf body nil))))))

    (loop for (path . lines) in (reverse files)
          collect (cons path (string-trim '(#\Newline)
                                          (format nil "~{~A~^~%~}" (reverse lines)))))))

(defun find-chain (listing earlier chains)
  "The numbers of the listings that this one goes on from."
  (let ((chain nil))
    (loop for (nil names) in (find-matches "goes on from the listings? of (.+?) above\\."
                                           (listing-before listing))
          do (dolist (name (split-at-matches ", | and " names))
               (let ((first-number
                       (position-if (lambda (one)
                                      (member name (list-declared (listing-source one))
                                              :test #'string=))
                                    earlier)))
                 (unless first-number
                   (error "line ~D goes on from ~A, which no earlier listing declares"
                          (listing-line listing) name))

                 (setf chain (union chain (cons first-number (aref chains first-number)))))))

    (sort (copy-list chain) #'<)))

(defun read-template (name)
  (string-right-trim '(#\Newline)
                     (read-text (project-path (format nil "templates/~A/build.ves" name)))))

(defun make-listing-files (listing before standard)
  "The files of a listing of the guide. Before holds the sources that it goes on from."
  (let* ((source (listing-source listing))
         (targets (find-matches "target = (\\w+)" (listing-before listing)))
         (target (second (first (last targets))))
         (build (cond ((equal target "LinuxX86_64")
                       (read-template "Linux"))
                      ((equal target "CortexM4")
                       (replace-text standard "board = FeatherF405" "target = CortexM4")))))
    (flet ((join-blocks (sources)
             (format nil "~{~A~^~%~%~}" sources)))
      (if (contains "build: Project = Project {" source)
          (list (cons "src/main.ves" (join-blocks before))
                (cons "build.ves" source))
          (let ((files (if (find-match "(?s)\\A(?:@module \"\"\".*?\"\"\"\\n)?module " source)
                           (append (split-modules source) (list (cons "src/main.ves" "")))
                           (list (cons "src/main.ves"
                                       (join-blocks (append before (list source))))))))
            (if build
                (append files (list (cons "build.ves" build)))
                files))))))

(defun make-message-files (source)
  "The line that a message of the guide shows, at its place in a file."
  (let ((shown (find-match "(?m)^at src/main\\.ves:(\\d+)\\n +(.+)$" source)))
    (when shown
      (list (cons "src/main.ves"
                  (format nil "~A~A"
                          (make-string (1- (parse-integer (second shown)))
                                       :initial-element #\Newline)
                          (third shown)))))))

(defun make-report-files (listings)
  (let ((blink (find-if (lambda (one)
                          (starts-with "reactor Blinky" (listing-source one)))
                        listings)))
    (list (cons "src/main.ves" (listing-source blink))
          (cons "build.ves" (read-template "FeatherF405")))))

(defun list-guide-examples (standard)
  (let* ((document (environment-text "GUIDE" "docs/learn-ves.md"))
         (listings (coerce (read-listings (project-path document)) 'vector))
         (chains (make-array (length listings) :initial-element nil))
         (examples nil))
    (loop for listing across listings
          for index from 0
          do (setf (aref chains index) (find-chain listing (subseq listings 0 index) chains))

             (let* ((source (listing-source listing))
                    (before (loop for number in (aref chains index)
                                  collect (listing-source (aref listings number))))
                    (files (cond ((or (starts-with "ves" source) (starts-with "image  " source))
                                  nil)
                                 ((starts-with "error[" source)
                                  (make-message-files source))
                                 ((starts-with (format nil "Memory~%") source)
                                  (make-report-files (coerce listings 'list)))
                                 (t
                                  (make-listing-files listing before standard)))))
               (when files
                 (push (make-example :name (format nil "learn:~D" (listing-line listing))
                                     :files files)
                       examples))))

    (nreverse examples)))

(defun list-examples ()
  "The programs of the guide."
  (list-guide-examples (read-text (project-path "tests/lisp/board_build.ves"))))
