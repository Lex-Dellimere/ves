;;;; The system calls of Linux that sb-posix lacks.

(defpackage :ves-base/system-calls
  (:use :cl :sb-alien)
  (:export #:open-pipe #:spawn-program #:open-watcher #:collect-status #:find-ready
           #:change-limit #:+stack+ #:+processor-seconds+ #:+unlimited+))

(in-package :ves-base/system-calls)

(defconstant +close-on-exec+ #o2000000)
(defconstant +stack+ 3 "The limit on the bytes of the stack.")
(defconstant +processor-seconds+ 0 "The limit on the seconds of processor time.")
(defconstant +unlimited+ (1- (expt 2 64)))

(defconstant +default-signals+ #x04)
(defconstant +signal-mask+ #x08)
(defconstant +session-of-its-own+ #x80)

(defconstant +readable+ 1)
(defconstant +writable+ 4)

(define-alien-type opaque-block (array (unsigned 64) 64))

(define-alien-type nil
  (struct poll-entry
    (descriptor int)
    (wanted short)
    (found short)))

(define-alien-type nil
  (struct limit-pair
    (soft (unsigned 64))
    (hard (unsigned 64))))

(define-alien-routine "pipe2" int
  (ends (* int))
  (flags int))

(define-alien-routine "poll" int
  (entries (* (struct poll-entry)))
  (count unsigned-long)
  (milliseconds int))

(define-alien-routine "prlimit" int
  (process int)
  (resource int)
  (wanted (* (struct limit-pair)))
  (former (* (struct limit-pair))))

(define-alien-routine ("syscall" open-process-descriptor) long
  (number long)
  (process long)
  (flags long))

(define-alien-routine "sigfillset" int
  (signals (* opaque-block)))

(define-alien-routine "sigemptyset" int
  (signals (* opaque-block)))

(define-alien-routine "posix_spawnattr_init" int
  (attributes (* opaque-block)))

(define-alien-routine "posix_spawnattr_destroy" int
  (attributes (* opaque-block)))

(define-alien-routine "posix_spawnattr_setflags" int
  (attributes (* opaque-block))
  (flags short))

(define-alien-routine "posix_spawnattr_setsigdefault" int
  (attributes (* opaque-block))
  (signals (* opaque-block)))

(define-alien-routine "posix_spawnattr_setsigmask" int
  (attributes (* opaque-block))
  (signals (* opaque-block)))

(define-alien-routine "posix_spawn_file_actions_init" int
  (actions (* opaque-block)))

(define-alien-routine "posix_spawn_file_actions_destroy" int
  (actions (* opaque-block)))

(define-alien-routine "posix_spawn_file_actions_adddup2" int
  (actions (* opaque-block))
  (descriptor int)
  (target int))

(define-alien-routine "posix_spawn_file_actions_addopen" int
  (actions (* opaque-block))
  (target int)
  (path c-string)
  (flags int)
  (mode int))

(define-alien-routine "posix_spawn_file_actions_addchdir_np" int
  (actions (* opaque-block))
  (path (c-string :external-format :utf-8)))

(define-alien-routine "posix_spawn_file_actions_addclosefrom_np" int
  (actions (* opaque-block))
  (first int))

(define-alien-routine "posix_spawnp" int
  (process (* int))
  (file (c-string :external-format :utf-8))
  (actions (* opaque-block))
  (attributes (* opaque-block))
  (words (* (* char)))
  (environment (* (* char))))

(defun fail-call (action number)
  (error "cannot ~A: ~A" action (sb-int:strerror number)))

(defun open-pipe ()
  "The end to read from and the end to write to. No program that starts later inherits them."
  (with-alien ((ends (array int 2)))
    (when (minusp (pipe2 (cast ends (* int)) +close-on-exec+))
      (fail-call "open a pipe" (get-errno)))

    (values (deref ends 0) (deref ends 1))))

(defun open-watcher (process)
  "A descriptor that is ready to read from once the process has ended."
  (let ((descriptor (open-process-descriptor 434 process 0)))
    (when (minusp descriptor)
      (fail-call (format nil "watch process ~D" process) (get-errno)))

    descriptor))

(defun collect-status (process)
  "The exit code of an ended child, or NIL and the signal that ended it."
  (let ((status (nth-value 1 (sb-posix:waitpid process 0))))
    (if (sb-posix:wifexited status)
        (values (sb-posix:wexitstatus status) nil)
        (values nil (sb-posix:wtermsig status)))))

(defun change-limit (process resource amount)
  "Sets the soft limit, at most to the hard one. Returns the former, or NIL for an ended process."
  (with-alien ((limits (struct limit-pair)))
    (unless (minusp (prlimit process resource nil (addr limits)))
      (let ((former (slot limits 'soft)))
        (setf (slot limits 'soft) (min amount (slot limits 'hard)))
        (prlimit process resource (addr limits) nil)

        former))))

(defun find-ready (readers writers milliseconds)
  "Those of the descriptors that are ready. Waits for the first, without an end if given -1."
  (with-alien ((entries (array (struct poll-entry) 8)))
    (let ((descriptors (append readers writers))
          (reader-count (length readers)))
      (assert (<= (length descriptors) 8))

      (loop for descriptor in descriptors
            for index from 0
            for wanted = (if (< index reader-count) +readable+ +writable+)
            do (setf (slot (deref entries index) 'descriptor) descriptor)
               (setf (slot (deref entries index) 'wanted) wanted)
               (setf (slot (deref entries index) 'found) 0))

      (poll (addr (deref entries 0)) (length descriptors) milliseconds)

      (loop for descriptor in descriptors
            for index from 0
            unless (zerop (slot (deref entries index) 'found))
              collect descriptor))))

(defun make-foreign-list (texts)
  "A list for C, which ends with a null pointer. The caller gives it to free-foreign-list."
  (let ((pointers (make-alien (* char) (1+ (length texts)))))
    (loop for text in texts
          for index from 0
          do (setf (deref pointers index) (make-alien-string text :external-format :utf-8)))

    (setf (deref pointers (length texts)) (sap-alien (sb-sys:int-sap 0) (* char)))

    pointers))

(defun free-foreign-list (pointers count)
  (declare (type (alien (* (* char))) pointers))

  (dotimes (index count)
    (free-alien (deref pointers index)))

  (free-alien pointers))

(defun prepare-attributes (attributes)
  "The program gets a session of its own, and no signal is blocked or ignored in it."
  (with-alien ((signals opaque-block))
    (posix-spawnattr-init attributes)
    (sigfillset (addr signals))
    (posix-spawnattr-setsigdefault attributes (addr signals))
    (sigemptyset (addr signals))
    (posix-spawnattr-setsigmask attributes (addr signals))
    (posix-spawnattr-setflags
     attributes
     (logior +default-signals+ +signal-mask+ +session-of-its-own+))))

(defun prepare-descriptors (actions folder input output errors handed)
  (posix-spawn-file-actions-init actions)

  (if input
      (posix-spawn-file-actions-adddup2 actions input 0)
      (posix-spawn-file-actions-addopen actions 0 "/dev/null" sb-posix:o-rdonly 0))

  (posix-spawn-file-actions-adddup2 actions output 1)
  (posix-spawn-file-actions-adddup2 actions errors 2)

  (when handed
    (posix-spawn-file-actions-adddup2 actions handed 3))

  (posix-spawn-file-actions-addclosefrom-np actions (if handed 4 3))

  (when folder
    (posix-spawn-file-actions-addchdir-np actions folder)))

(defun call-spawn (words environment actions attributes)
  (let ((word-list (make-foreign-list words))
        (environment-list (make-foreign-list environment)))
    (unwind-protect
         (with-alien ((process int))
           (let ((number (posix-spawnp (addr process) (first words) actions attributes
                                       word-list environment-list)))
             (values process number)))
      (free-foreign-list word-list (length words))
      (free-foreign-list environment-list (length environment)))))

(defun spawn-program (words &key environment folder input output errors handed)
  "The number of the new process, which leads a session. Without input it reads /dev/null."
  (with-alien ((actions opaque-block)
               (attributes opaque-block))
    (prepare-attributes (addr attributes))
    (prepare-descriptors (addr actions) folder input output errors handed)

    (multiple-value-bind (process number)
        (call-spawn words environment (addr actions) (addr attributes))
      (posix-spawnattr-destroy (addr attributes))
      (posix-spawn-file-actions-destroy (addr actions))

      (unless (zerop number)
        (fail-call (format nil "start ~A~@[ in ~A~]" (first words) folder) number))

      process)))
