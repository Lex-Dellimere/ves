;;;; Runs the loader of examples/crypto/signed_boot in QEMU with right and wrong images.

(require :base (merge-pathnames "base.lisp" *load-truename*))
(require :builds (merge-pathnames "runs/builds.lisp" *load-truename*))
(require :boards (merge-pathnames "runs/boards.lisp" *load-truename*))
(require :signing (merge-pathnames "../../examples/crypto/signed_boot/signing.lisp"
                                   *load-truename*))

(defpackage :updates
  (:use :cl :ves-base :builds :boards :signing))

(in-package :updates)

(defconstant +first-slot+ #x08040000)
(defconstant +second-slot+ #x08080000)
(defconstant +end+ #x08100000)
(defconstant +blank+ #xFF)

(defconstant +tried-place+ 256)
(defconstant +proven-place+ 260)

(defparameter *proven* (write-number #x50524F56 4))
(defparameter *tried* (write-number #x54524945 4))

(defparameter *example* (project-path "examples/crypto/signed_boot"))

(defstruct (scene (:constructor make-scene (name first second &rest lines)))
  "What the two slots hold, and the lines that the loader must print."
  name first second lines)

(defun build-or-stop (&rest arguments)
  (multiple-value-bind (program messages) (apply #'build-firmware arguments)
    (or program
        (error "a part of signed_boot does not build:~%~A" messages))))

(defun write-address (address)
  "In the form that the sources have."
  (format nil "0x~4,'0X_~4,'0X" (ash address -16) (ldb (byte 16 0) address)))

(defun replace-in-file (path &rest olds-and-news)
  (loop with text = (read-text path)
        for (old new) on olds-and-news by #'cddr
        do (setf text (replace-once text old new))
        finally (write-text path text)))

(defun make-image (slot release)
  "The bytes of an image that is built for one slot and says its release."
  (let ((source (work-path "updates" (format nil "source_~X_~D" slot release)))
        (folder (work-path "updates" (format nil "image_~X_~D" slot release))))
    (make-empty-folder source)
    (copy-folder (join-path *example* "image") source :except '("build"))
    (replace-in-file (join-path source "build.ves")
                     "0x0804_0200" (write-address (+ slot 512))
                     "0x0804_0100" (write-address (+ slot 256)))
    (replace-in-file (join-path source "src/release.ves")
                     "0x0804_0000" (write-address slot)
                     "u32 = 1 " (format nil "u32 = ~D " release))

    (find-image (read-bytes (build-or-stop source folder)))))

(defun mark-proven (slot)
  (replace (copy-seq slot) *proven* :start1 +proven-place+))

(defun mark-tried (slot)
  (replace (copy-seq slot) *tried* :start1 +tried-place+))

(defun change-bit (slot place)
  (let ((changed (copy-seq slot)))
    (setf (aref changed place) (logxor 1 (aref changed place)))

    changed))

(defun make-signer (image own-slot release)
  "A function that signs the image. Its keywords change what the manifest claims."
  (lambda (&rest claims)
    (apply #'sign-image image (append claims (list :slot own-slot :release release)))))

(defun list-start (release)
  (list (format nil "start release ~D" release) (format nil "release ~D runs" release)))

(defun list-plain-scenes (first second)
  (list (apply #'make-scene "the newer of two" first second (list-start 2))
        (apply #'make-scene "the first alone" first (join-bytes) (list-start 1))
        (apply #'make-scene "the second alone" (join-bytes) second (list-start 2))
        (make-scene "two empty slots" (join-bytes) (join-bytes) "no image")))

(defun list-wrong-scenes (sign-old sign-new first second)
  "The loader starts release 1, since something is wrong with release 2."
  (loop for (name slot) in `(("another key"
                              ,(mark-proven (funcall sign-new :seed (write-number 0 32))))
                             ("a changed image" ,(change-bit second 700))
                             ("a changed manifest" ,(change-bit second 60))
                             ("a changed signature" ,(change-bit second 130))
                             ("an image for the other slot" ,first)
                             ("a release signed for the other slot"
                              ,(mark-proven (funcall sign-new :slot +first-slot+)))
                             ("tried and never proven" ,(mark-tried (funcall sign-new))))
        collect (apply #'make-scene name first slot (list-start 1))
          into scenes
        finally (return
                  (cons (make-scene "a newer first slot"
                                    (mark-proven (funcall sign-old :release 3)) second
                                    "start release 3" "release 1 runs")
                        scenes))))

(defun list-tried-scenes (sign-old sign-new first)
  "Nothing proven is left, so the loader tries release 2 once more."
  (let ((second (mark-tried (funcall sign-new))))
    (loop for (name slot) in `(("tried and alone" ,(join-bytes))
                               ("both tried" ,(mark-tried (funcall sign-old)))
                               ("tried beside a wrong one" ,(change-bit first 700)))
          collect (apply #'make-scene name slot second
                         "release 2 gets another try" (list-start 2)))))

(defun list-special-scenes (sign-new new-image first second)
  (let ((tableless (make-signer (join-bytes (write-number 0 64) (subseq new-image 64))
                                +second-slot+ 2)))
    (list (apply #'make-scene "a release that lies" (change-bit (change-bit first 60) 63) second
                 (list-start 2))
          (apply #'make-scene "no try can be noted" first (funcall sign-new)
                 "release 2 can't be tried" (list-start 1))
          (apply #'make-scene "no vector table"
                 first (mark-proven (funcall tableless :release 2 :security-version 9))
                 "release 2 has no vector table" (list-start 1))
          (apply #'make-scene "a security version"
                 first (mark-proven (funcall sign-new :security-version 1))
                 "the security version is not stored" (list-start 2)))))

(defun list-scenes ()
  (let* ((new-image (make-image +second-slot+ 2))
         (sign-old (make-signer (make-image +first-slot+ 1) +first-slot+ 1))
         (sign-new (make-signer new-image +second-slot+ 2))
         (first (mark-proven (funcall sign-old)))
         (second (mark-proven (funcall sign-new))))
    (append (list-plain-scenes first second)
            (list-wrong-scenes sign-old sign-new first second)
            (list-tried-scenes sign-old sign-new first)
            (list-special-scenes sign-new new-image first second))))

(defun fill-flash (first second)
  "The bytes of both slots. What no image fills is blank."
  (let ((flash (make-array (- +end+ +first-slot+)
                           :element-type '(unsigned-byte 8)
                           :initial-element +blank+)))
    (replace flash first)
    (replace flash second :start1 (- +second-slot+ +first-slot+))))

(defun check-scene (loader scene)
  "A complaint, or nil if the loader does what it must."
  (with-work-folder (folder)
    (let ((flash (join-path folder "flash"))
          (wanted (format nil "~{~A~%~}" (scene-lines scene))))
      (write-bytes flash (fill-flash (scene-first scene) (scene-second scene)))

      (let ((log (run-image loader wanted
                            :more (list "-device"
                                        (format nil "loader,file=~A,addr=0x~X,force-raw=on"
                                                flash +first-slot+)))))
        (unless (is-as-wanted log wanted)
          (format nil "has a wrong log:~%~A" (cut-text log 300)))))))

(defun main ()
  (let ((loader (build-or-stop *example* (work-path "updates/loader") "image" "*.lisp")))
    (report-tally (check-all (lambda (scene)
                               (check-scene loader scene))
                             (list-scenes)
                             :name #'scene-name)
                  "pairs of slots start as they must")))

(run-driver #'main
            :about "Runs the loader of the example signed_boot with right and wrong images.")
