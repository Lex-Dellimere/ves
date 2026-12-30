;;;; Archives with bytes changed at random, which the compiler builds or refuses in its own words.

(in-package :ves-archives)

(defun list-range (start size)
  (loop for place from start below (+ start size)
        collect place))

(defun list-section-numbers (data object)
  "The places in the section table of an object and in its symbols and relocations."
  (loop for section in (list-sections data (member-place-start object))
        nconc (list-range (section-place-head section) (if (is-arm) 40 64))
        when (member (section-place-kind section) '(2 4 9))
          nconc (list-range (section-place-offset section) (section-place-size section))))

(defun list-number-places (data)
  "The places of the numbers that a reader of an archive follows."
  (coerce (loop for entry in (list-members data)
                nconc (list-range (member-place-head entry) 60)
                when (is-object entry)
                  nconc (list-range (member-place-start entry) (if (is-arm) 52 64))
                  and nconc (list-section-numbers data entry))
          'vector))

(defun spoil-at-random (chance whole places number)
  "A copy with some bytes changed, half of them where numbers stand. Each fourth copy is cut."
  (let ((changed (copy-seq whole)))
    (loop repeat (choose chance '(1 1 2 5))
          do (let* ((anywhere (draw-below chance (length changed)))
                    (a-number (choose chance places))
                    (place (choose chance (list anywhere a-number)))
                    (any-byte (draw-below chance 256)))
               (setf (aref changed place)
                     (choose chance (list 0 1 #x7F #x80 #xFF any-byte)))))

    (if (zerop (mod number 4))
        (subseq changed 0 (draw-below chance (length changed)))
        changed)))

(defun is-answered (made)
  "Whether the compiler built the program or stopped with its message about archives."
  (or (eql (outcome-code made) 0)
      (and (eql (outcome-code made) 1)
           (contains "error[V0807]" (join-outputs made)))))

(defun prepare-spoiled-folder ()
  (let ((folder (prepare-folder "spoiled")))
    (destructuring-bind (name flags sources) (find-good-case "pulls_more_members")
      (declare (ignore name))

      (write-archive folder (compile-sources folder sources flags)))

    folder))

(defun run-spoiled (count seed)
  (let* ((folder (prepare-spoiled-folder))
         (path (path-in folder "libvendor.a"))
         (whole (read-bytes path))
         (chance (make-chance seed))
         (places (list-number-places whole))
         (built 0))
    (dotimes (number count)
      (write-bytes path (spoil-at-random chance whole places number))

      (let ((made (build-project folder)))
        (when (has-succeeded made)
          (incf built))

        (count-result (format nil "spoiled seed ~D number ~D" seed number)
                      (is-answered made)
                      (format nil "exit ~D ~A" (read-code made) (join-outputs made)))))

    (print-line "spoiled: ~D archives with seed ~D, ~D built and ~D refused"
                count seed built (- count built))))
