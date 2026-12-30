;;;; Compiles a file for the loader. Drivers that start at the same moment take turns.

(defpackage :ves-compiler
  (:use :cl)
  (:import-from :ves-loader #:make-stamp #:find-compiled #:*compiled-folder*)
  (:export #:compile-once))

(in-package :ves-compiler)

(require :sb-posix)

(defconstant kept-seconds (* 7 24 60 60))

(defun call-in-turn (function)
  "The system gives the lock back when a driver ends, also when it is killed."
  (ensure-directories-exist *compiled-folder*)

  (with-open-file (lock (merge-pathnames "lock" *compiled-folder*)
                        :direction :output
                        :if-exists :append
                        :if-does-not-exist :create)
    (sb-posix:lockf lock sb-posix:f-lock 0)
    (funcall function)))

(defun await-next-second (source)
  "Dates count whole seconds. A change after the wait gives the source another date."
  (loop repeat 40
        while (<= (get-universal-time) (file-write-date source))
        do (sleep 1/20)))

(defun print-style-warning (warning)
  "With --script the compiler keeps these to itself, also the one on a function that is missing."
  (format *error-output* "warning: ~A~%" warning))

(defun compile-alone (source target)
  "Whether the file is made. The override brings the warnings on missing functions at its end."
  (handler-case
      (handler-bind ((sb-ext:compiler-note #'muffle-warning)
                     (style-warning #'print-style-warning))
        (with-compilation-unit (:override t)
          (not (nth-value 2 (compile-file source :output-file target)))))
    (error (fault)
      (format *error-output* "~A~%" fault)

      nil)))

(defun call-compiler (source target)
  "What the compiler prints, and whether the file is made."
  (let* ((is-made nil)
         (report (with-output-to-string (*error-output*)
                   (let ((*standard-output* *error-output*))
                     (setf is-made (compile-alone source target))))))
    (values (string-trim '(#\Newline) report) is-made)))

(defun compile-source (source target)
  "Prints what the compiler has to say. A file that does not compile is a fault."
  (let ((path (sb-ext:native-namestring source)))
    (multiple-value-bind (report is-made) (call-compiler source target)
      (unless (string= report "")
        (format *error-output* "in ~A:~%~A~%" path report))

      (unless is-made
        (error "~A does not compile" path)))))

(defun bundle-library (name target)
  "One file with the library and all that it needs. ASDF finds only what is installed."
  (require :asdf)
  (load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))

  (let ((operation (intern "MONOLITHIC-COMPILE-BUNDLE-OP" :asdf)))
    (funcall (intern "OPERATE" :asdf) operation name)
    (funcall (intern "COPY-FILE" :uiop)
             (funcall (intern "OUTPUT-FILE" :asdf) operation name)
             target)))

(defun delete-old-files ()
  (dolist (file (directory (merge-pathnames "*.fasl" *compiled-folder*)))
    (when (> (- (get-universal-time) (file-write-date file)) kept-seconds)
      (delete-file file))))

(defun make-compiled (name source target compile)
  "The file gets its name when it is whole, so nobody ever loads a part of it."
  (let ((unfinished (merge-pathnames (format nil "~A-~D.unfinished" name (sb-posix:getpid))
                                     *compiled-folder*)))
    (unwind-protect
         (progn
           (ecase compile
             (:file (compile-source source unfinished))
             (:library (bundle-library (pathname-name source) unfinished)))

           (sb-posix:rename unfinished target))
      (when (probe-file unfinished)
        (delete-file unfinished)))))

(defun compile-once (name source compile)
  "Loads the compiled file, made here or by another driver in the meantime. Returns its stamp."
  (call-in-turn
   (lambda ()
     (await-next-second source)

     (let* ((stamp (make-stamp source))
            (target (find-compiled name stamp)))
       (unless (probe-file target)
         (delete-old-files)
         (make-compiled name source target compile))

       (load target)

       stamp))))
