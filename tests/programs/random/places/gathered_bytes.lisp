;;;; Random functions that gather words from bytes, in loops and in chains, and put bytes back.

(defpackage :gathered-bytes
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :gathered-bytes-items
        :gathered-bytes-gathering :gathered-bytes-chains)
  (:import-from :loop-steps #:statement #:make-statement #:list-lines #:run-statements
                #:find-grown #:choose-proof #:print-logged-call #:print-whole-program)
  (:import-from :ves-base/texts #:replace-text)
  (:export #:*targets* #:write-program))

(in-package :gathered-bytes)

(defparameter *targets*
  #("LinuxRISCV32" "LinuxRISCV64" "LinuxThumb" "LinuxRISCV64" "LinuxRISCV32" "LinuxX86_64"
    "LinuxRISCV64" "LinuxThumb" "LinuxRISCV32" "LinuxArm64"))

(defparameter *function-count* 4)

(defparameter *calls-of-each* 3)

(defparameter *last-first-place* 7)

(defparameter *most-extra* 8
  "A loop with an open end takes one item more than this at most.")

(defparameter *share-of-secrets* 0.2d0)

(defstruct gatherer
  "A function with some pieces, each of which leaves a word under a name of its own."
  name
  is-secret
  statements)

(defun make-word-statement (name type lines work)
  "The word goes into the total behind its lines."
  (make-statement
   :lines (append lines
                  (list (format nil "total = (total *% 31) +% wrap(~a, u64)" name)))
   :work (lambda (state)
           (let ((word (cut-number (funcall work state) type)))
             (setf (gethash name state) word)
             (setf (gethash "total" state)
                   (find-grown (read-name state "total") 31 (cut-number word "u64")))))))

(defun make-first-place ()
  (make-place :text "first" :work (lambda (state) (read-name state "first"))))

(defun draw-loop-piece (source name)
  (let ((gathering (draw-gathering source "at" (make-first-place))))
    (make-word-statement name
                         (gathering-type gathering)
                         (print-gathering gathering name)
                         (lambda (state) (run-gathering gathering state)))))

(defun draw-chain-piece (source name)
  (let* ((type (draw-word-type source))
         (chain (draw-chain source type)))
    (make-word-statement name
                         type
                         (list (format nil "~a: @~a = ~a" name type (expression-text chain)))
                         (lambda (state) (work-out chain state)))))

(defun make-group-place (stride)
  (make-place :text (format nil "group * ~d" stride)
              :work (lambda (state) (* (read-name state "group") stride))))

(defun draw-group-piece (source name)
  "A loop around a gathering, as over the words of a packet."
  (let* ((stride (draw-inclusive source 1 9))
         (last-group (draw-inclusive source 1 7))
         (gathering (draw-gathering source "at" (make-group-place stride))))
    (make-word-statement
     name
     "u64"
     (append (list (format nil "~a = for group in 0..~d, reduce held: @u64 = 3 {" name last-group))
             (list (indent-lines (print-gathering gathering "inner") 1))
             (list "    (held *% 7) ^ wrap(inner, u64)" "}"))
     (lambda (state)
       (let ((held 3))
         (loop for group from 0 to last-group
               do (setf (gethash "group" state) group)
                  (setf held (logxor (find-grown held 7 0)
                                     (cut-number (run-gathering gathering state) "u64"))))

         held)))))

(defun draw-scatter-piece (source name)
  "Puts the bytes of a word into a list and folds them again."
  (let* ((count (draw-inclusive source 1 8))
         (word-name (format nil "~a_word" name))
         (chain (draw-chain source "u64"))
         (is-first-high (is-chosen source 0.5d0))
         (distance (if is-first-high
                       (format nil "(~d - at) * 8" (1- count))
                       "at * 8")))
    (make-word-statement
     name
     "u64"
     (list (format nil "~a: @u64 = ~a" word-name (expression-text chain))
           (format nil "var ~a_bytes: @[u8; 9] = [9, 9, 9, 9, 9, 9, 9, 9, 9]" name)
           (format nil "for at in 0..~d {" (1- count))
           (format nil "    ~a_bytes[at] = wrap(~a >> (~a), u8)" name word-name distance)
           "}"
           (format nil "~a = for at in 0..8, reduce held: @u64 = 5 {" name)
           (format nil "    (held *% 257) +% wrap(~a_bytes[at], u64)" name)
           "}")
     (lambda (state)
       (let ((word (work-out chain state))
             (held 5))
         (dotimes (at 9 held)
           (let* ((move (* 8 (if is-first-high (- (1- count) at) at)))
                  (byte (if (< at count) (ldb (byte 8 0) (ash word (- move))) 9)))
             (setf held (find-grown held 257 byte)))))))))

(defun draw-piece (source index)
  (let ((name (format nil "part~d" index)))
    (ecase (draw-below source 7)
      ((0 1 2) (draw-loop-piece source name))
      ((3 4) (draw-chain-piece source name))
      (5 (draw-group-piece source name))
      (6 (draw-scatter-piece source name)))))

(defun draw-gatherer (source name)
  (make-gatherer :name name
                 :is-secret (is-chosen source *share-of-secrets*)
                 :statements (loop for index below (draw-inclusive source 1 4)
                                   collect (draw-piece source index))))

(defun print-list-parameters (lines)
  "Only the lists that the lines read, since the build asks that every parameter is read."
  (loop for list in *source-lists*
        for name = (source-list-name list)
        when (find-if (lambda (line) (search (format nil "~a[" name) line)) lines)
          collect (format nil "~a: @[~a; ~d]" name (source-list-type list) *list-length*)))

(defun print-gatherer (gatherer)
  (let* ((is-secret (gatherer-is-secret gatherer))
         (lines (list-lines (gatherer-statements gatherer)))
         (body (append (list "_ = first" "_ = extra" "_ = seed" "var total: @u64 = 1")
                       lines
                       (list (if is-secret "declassify(total)" "total"))))
         (text (format nil "~a(~{~a, ~}first: Place, extra: Extra, seed: u32) = u64 {~%~a~%}~%~%"
                       (gatherer-name gatherer)
                       (print-list-parameters lines)
                       (indent-lines body 1))))
    (replace-text text "@" (if is-secret "secret " ""))))

(defun print-arguments (gatherer first extra seed)
  (let ((parameters (print-list-parameters (list-lines (gatherer-statements gatherer)))))
    (format nil "~{~a, ~}clamp(~d +% z, Place), clamp(~d +% z, Extra), ~d +% z"
            (loop for parameter in parameters
                  collect (subseq parameter 0 (position #\: parameter)))
            first extra seed)))

(defun run-gatherer (gatherer first extra seed)
  (let ((state (make-hash-table :test #'equal)))
    (setf (gethash "first" state) first)
    (setf (gethash "extra" state) extra)
    (setf (gethash "seed" state) seed)
    (setf (gethash "total" state) 1)
    (run-statements (gatherer-statements gatherer) state)

    (read-name state "total")))

(defun draw-calls (source gatherers)
  (loop for gatherer in gatherers
        append (loop repeat *calls-of-each*
                     collect (list gatherer
                                   (draw-inclusive source 0 *last-first-place*)
                                   (draw-inclusive source 0 *most-extra*)
                                   (draw-bits source 32)))))

(defun print-calls (calls)
  (append (list "z = Atomic::read(zero)")
          (loop for list in *source-lists*
                collect (format nil "~a: [~a; ~d] = ~a"
                                (source-list-name list) (source-list-type list) *list-length*
                                (print-list-value list))
                collect (format nil "_ = ~a[z & 7]" (source-list-name list)))
          (loop for (gatherer first extra seed) in calls
                for index from 0
                append (print-logged-call index
                                          (gatherer-name gatherer)
                                          (print-arguments gatherer first extra seed)))))

(defun write-program (seed)
  (let* ((source (make-chance (format nil "gathered bytes ~d" seed)))
         (proof (choose-proof source))
         (gatherers (loop for index below *function-count*
                          collect (draw-gatherer source (format nil "gather~d" index))))
         (calls (draw-calls source gatherers))
         (types (format nil "type Place: usize ? 0..~d~%~%type Extra: usize ? 0..~d~%~%"
                        *last-first-place* *most-extra*)))
    (make-program :text (print-whole-program (cons types (mapcar #'print-gatherer gatherers))
                                             (print-calls calls))
                  :wanted (loop for (gatherer first extra number) in calls
                                for index from 0
                                collect (format nil "~d ~d" index
                                                (run-gatherer gatherer first extra number)))
                  :proof proof)))
