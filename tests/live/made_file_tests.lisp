;;;; Which files a build leaves: build/program for the board, and build/emulated for the emulator.

(defpackage :made-file-tests
  (:use :cl :ves-base :ves-base/json :checks :parts :projects :service))

(in-package :made-file-tests)

(defun check-build (service folder &rest names-and-values)
  (check-that (format nil "the build of ~A" folder)
              (read-field (apply #'ask service "build" "path" folder names-and-values)
                          "succeeded")))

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
    (with-service (service)
      (check-build service folder)
      (check-same "what ves live makes for the Feather" (list-made-files folder) '("emulated"))
      (ask service "run")
      (check-same "the program that runs"
                  (read-field (await-event service "output") "text")
                  "click 1"))

    (delete-folder (join-path folder "build"))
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

(defun test-a-limit-of-cycles-beside-the-clock-of-the-emulator ()
  (let ((folder (copy-project "limited")))
    (build-in-shell folder)

    (with-service (service)
      (let ((result (ask service "build" "path" folder)))
        (check-same "the limit in ves live" (read-field result "succeeded") t)
        (check-same "its errors" (read-field result "diagnostics") #())))))

(defun test-an-emulated-program-it-cannot-write ()
  (let ((folder (copy-project "board")))
    (build-in-shell folder)

    (let ((built (read-made-files folder)))
      (make-folder (join-path folder "build/emulated"))

      (with-service (service)
        (let ((result (ask service "build" "path" folder)))
          (check-same "a build over a folder of that name" (read-field result "succeeded") nil)
          (check-same "the reason"
                      (read-field result "message")
                      "ves can't write build/emulated in this project")))

      (let ((outcome (run-ves (list "run" folder))))
        (check-same "the exit code of ves run" (outcome-code outcome) 1)
        (check-parts (outcome-errors outcome)
                     (format nil "can't write ~A/build/emulated" folder)))

      (check-that "the program of ves build stays" (equalp (read-made-files folder) built)))))

(defun check-one-program (name &rest names-and-values)
  (let ((folder (copy-project name :as (format nil "~A~{_~A~}" name names-and-values))))
    (with-service (service)
      (apply #'check-build service folder names-and-values))

    (check-same (format nil "what is made for ~A ~A" name names-and-values)
                (list-made-files folder)
                '("program"))))

(defun test-programs-that-keep-their-file ()
  (check-one-program "ticker")
  (check-one-program "virt")
  (check-one-program "virt" "board" "QemuVirt64"))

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
