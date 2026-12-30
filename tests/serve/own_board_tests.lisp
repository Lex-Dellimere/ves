;;;; The board or the system that a project is for, as ves/project gives it.

(defpackage :own-board-tests
  (:use :cl :ves-base :checks :editor :workspace :stopped-checks))

(in-package :own-board-tests)

(defparameter *board-settings* (read-source "build_feather.ves"))

(defparameter *program*
  (format nil "reactor Main {~%    on start {~%        Log::info(\"up\")~%    }~%}~%"))

(defmacro with-project ((workspace settings &optional (program '*program*)) &body body)
  `(with-workspace (,workspace (make-files "build.ves" ,settings *main* ,program))
     (open-file ,workspace)
     ,@body))

(defun ask-board (workspace)
  (read-field (ask-file workspace "ves/project") "board"))

(defun test-the-board-of-a-project-is-told-without-a-run ()
  (with-project (workspace *board-settings*)
    (check-same "the board" (ask-board workspace) "FeatherF405")))

(defun test-the-board-is-told-while-the-program-has-an-error ()
  (with-project (workspace *board-settings* (replace-once *program* "Log::info" "Log::inform"))
    (check-same "the board" (ask-board workspace) "FeatherF405")))

(defun test-the-board-follows-a-change-that-is-not-saved ()
  (with-project (workspace *board-settings*)
    (open-file workspace :name "build.ves")
    (show-text workspace (replace-once *board-settings* "FeatherF405" "Pico2") "build.ves")
    (check-same "the board" (ask-board workspace) "Pico2")))

(defparameter *pico-settings* (replace-once *board-settings* "FeatherF405" "Pico2"))

(defun await-loaded-project (workspace)
  "After a rest the service reads the project into its memory, and it answers once that is done."
  (check-main workspace)
  (await-rest workspace)
  (check-main workspace))

(defun check-changed-board (workspace notices)
  (check-same "the errors" (list-first-lines notices) '())
  (check-same "the board" (ask-board workspace) "Pico2"))

(defun test-the-board-follows-a-change-by-another-program ()
  "The service has the project in its memory when build.ves changes on the disk and is opened."
  (with-project (workspace *board-settings*)
    (await-loaded-project workspace)
    (write-file workspace *pico-settings* "build.ves")
    (open-file workspace :name "build.ves")
    (check-changed-board workspace
                         (settle (workspace-editor workspace) (locate workspace "build.ves")))))

(defun test-the-board-follows-a-change-after-a-rest ()
  (with-project (workspace *board-settings*)
    (open-file workspace :name "build.ves")
    (await-loaded-project workspace)
    (check-changed-board workspace (show-text workspace *pico-settings* "build.ves"))))

(defparameter *seconds-until-the-service-is-quiet* 8)

(defun test-the-board-stays-while-the-change-is-not-saved ()
  "The service reads the project from the disk again while nobody types, and checks once more."
  (with-project (workspace *board-settings*)
    (open-file workspace :name "build.ves")
    (await-loaded-project workspace)
    (show-text workspace *pico-settings* "build.ves")
    (sleep *seconds-until-the-service-is-quiet*)
    (check-changed-board workspace
                         (settle (workspace-editor workspace) (locate workspace "build.ves")))
    (check-same "the errors after one more change"
                (list-first-lines (show-text workspace (format nil "~%~A" *program*)))
                '())))

(defun test-a-program-for-this-computer-names-its-system ()
  (with-project (workspace (read-source "build.ves")
                           (replace-once *program* "Log::info(\"up\")" "Linux::exit(0)"))
    (check-same "the system" (ask-board workspace) "LinuxX86_64")))

(defun test-settings-without-a-board-give-nothing ()
  (with-project (workspace (replace-once *board-settings* "board" "bord"))
    (check-same "the answer" (ask-file workspace "ves/project") nil)))
