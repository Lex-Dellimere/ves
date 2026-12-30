;;;; Which files a build leaves: build/program for the board, and build/emulated for the emulator.

(defpackage :made-file-tests
  (:use :cl :ves-base :checks :parts :projects))

(in-package :made-file-tests)

(defun build-in-shell (folder)
  (let ((outcome (run-ves (list "build" folder))))
    (check-that (outcome-errors outcome) (has-succeeded outcome))))

(defun run-until (folder words)
  "Runs a project as a person does, and stops it when it has printed these words."
  (with-program (program (list (find-compiler) "run" folder)
                         :input ""
                         :join-errors t
                         :seconds 20)
    (loop for line = (read-output-line program)
          unless line
            do (error "~A never came" words)
          until (contains words line))))

(defun find-made (files name)
  (cdr (assoc name files :test #'string=)))

(defun test-a-program-with-the-clock-of-the-emulator ()
  (let ((folder (copy-project "board")))
    (run-until folder "click 2")
    (check-same "what ves run makes for the Feather" (list-made-files folder) '("emulated"))

    (build-in-shell folder)

    (let ((built (find-made (read-made-files folder) "program")))
      (run-until folder "click 2")

      (let ((files (read-made-files folder)))
        (check-that "build/program stays what ves build made"
                    (equalp (find-made files "program") built))
        (check-that "the program for the emulator is another one"
                    (not (equalp (find-made files "emulated") built)))))))

(defun test-an-emulated-program-it-cannot-write ()
  (let ((folder (copy-project "board")))
    (build-in-shell folder)

    (let ((built (read-made-files folder)))
      (make-folder (join-path folder "build/emulated"))

      (let ((outcome (run-ves (list "run" folder))))
        (check-same "the exit code of ves run" (outcome-code outcome) 1)
        (check-parts (outcome-errors outcome)
                     (format nil "can't write ~A/build/emulated" folder)))

      (check-that "the program of ves build stays" (equalp (read-made-files folder) built)))))

(defun test-files-for-the-pico-2 ()
  (let ((made (run-ves '("new" "pico" "Pico2") :folder *work-folder*))
        (folder (join-path *work-folder* "pico")))
    (check-that (outcome-errors made) (has-succeeded made))
    (build-in-shell folder)
    (check-same "what is made for the Pico 2"
                (list-made-files folder)
                '("program" "program.uf2"))))

(defun test-a-project-that-gives-its-clock ()
  (let ((folder (copy-project "own_clock")))
    (build-in-shell folder)

    (let ((built (read-made-files folder)))
      (run-ves (list "run" folder))
      (check-that "ves run leaves the program of ves build"
                  (equalp (read-made-files folder) built)))))
