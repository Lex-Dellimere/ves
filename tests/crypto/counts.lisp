;;;; Checks the sizes that SHA-256, SHA-512 and GCM write down for messages too long to send.

(require :base (merge-pathnames "base.lisp" *load-truename*))
(require :questions (merge-pathnames "questions.lisp" *load-truename*))
(require :targets (merge-pathnames "runs/targets.lisp" *load-truename*))
(require :builds (merge-pathnames "runs/builds.lisp" *load-truename*))
(require :answers (merge-pathnames "runs/answers.lisp" *load-truename*))
(require :library-copy (merge-pathnames "runs/library_copy.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "models/seeded_random.lisp" *load-truename*))
(require :sha-2 (merge-pathnames "models/sha_2.lisp" *load-truename*))

(defpackage :counts
  (:use :cl :octets :questions :targets :builds :answers :library-copy :seeded-random :sha-2)
  (:import-from :ves-base #:run-jobs #:run-driver))

(in-package :counts)

(defconstant +hash-short+ 1)
(defconstant +hash-long+ 2)
(defconstant +write-sizes+ 3)

(defparameter *start-function*
  "    @function \"\"\"
    Starts a hash.
    \"\"\"
")

(defun write-counting (body)
  (format nil "    @function \"\"\"
    Counts bytes that were never hashed.
    \"\"\"
    count_on(change hasher: Hasher, more: u64) = none {
        ~A
    } $ {
        public
    }

" body))

(defparameter *count-on-rounds*
  "    count_on(change progress: Progress, more: u64) = none {
        progress.count = progress.count +% more
    } $ {
        public
    }

")

(defparameter *write-sizes*
  "    block_of_sizes(extra: usize, message: usize) = [u8; 16] {
        var total: secret [u32; 4] = map(0..3, (_) -> 0)
        add_size(total, 0, clamp(extra, Size))
        add_size(total, 2, clamp(message, Size))
        given: secret [u8; 16] = map(0..15, (place) -> Blocks::read_byte(total, place))
        declassify(given)
    } $ {
        public
    }

")

(defparameter *additions*
  `(("sha_256.ves" ,*start-function*
     ,(write-counting "hasher.count = hasher.count +% more"))
    ("sha_512.ves" ,*start-function*
     ,(write-counting "SHA512Rounds::count_on(hasher.progress, more)"))
    ("sha_512_rounds.ves" "    take_byte(change progress" ,*count-on-rounds*)
    ("gcm.ves" ,(format nil "    make_tag(~%") ,*write-sizes*))
  "The functions that a copy of the library gets, each in front of a text of its module.")

(defun make-compiler ()
  "The path of a compiler whose library has the functions of this test."
  (let ((copy (copy-library (work-path "counts"))))
    (loop for (module place added) in *additions*
          do (change-module copy module place (concatenate 'string added place)))

    (copy-compiler copy)))

(defun list-hash-questions (chance title work shape counts sizes)
  "Two parts of a message with bytes between them that are only counted."
  (loop for count in counts
        append (loop for (first last) in sizes
                     for one = (draw-bytes chance first)
                     for two = (draw-bytes chance last)
                     collect (make-question
                              (format nil "~A ~D bytes, ~D, ~D" title first count last)
                              work
                              (list one (write-big count 8) two)
                              (hash-with-size shape (join-octets one two)
                                              (+ first count last))))))

(defun list-gcm-questions ()
  "The last block that GHASH takes, SP 800-38D section 7.1, step 5."
  (loop with sizes = (list 0 1 (expt 2 13) (1- (expt 2 29)) (expt 2 29) (1+ (expt 2 29))
                           (expt 2 30))
        for extra in sizes
        append (loop for message in sizes
                     collect (make-question
                              (format nil "GCM sizes ~D and ~D" extra message)
                              +write-sizes+
                              (list #() (write-big extra 8) (write-big message 8))
                              (join-octets (write-big (* 8 extra) 8)
                                           (write-big (* 8 message) 8))))))

(defun list-questions ()
  (let ((chance (make-chance 6)))
    (append (list-hash-questions chance "SHA-256" +hash-short+ *sha-256*
                                 (list 0 (- (expt 2 29) 64) (- (expt 2 32) 64) (expt 2 32)
                                       (expt 2 35) (- (expt 2 61) 128) (- (expt 2 61) 64))
                                 '((0 0) (55 0) (56 0) (63 1) (64 0) (64 64) (10 100)))
            (list-hash-questions chance "SHA-512" +hash-long+ *sha-512*
                                 (list 0 (- (expt 2 29) 128) (expt 2 32) (- (expt 2 61) 256)
                                       (expt 2 61) (expt 2 63) (- (expt 2 64) 512))
                                 '((0 0) (111 0) (112 0) (127 1) (128 128)))
            (list-gcm-questions))))

(defun main ()
  (let* ((compiler (make-compiler))
         (questions (list-questions))
         (results (run-jobs (lambda (target)
                              (let ((program (build-group "counts" target :compiler compiler)))
                                (report-answers "counts"
                                                target
                                                (length questions)
                                                (list-wrong-answers program target questions))))
                            (choose-targets *all-targets*))))
    (if (every #'identity results)
        0
        1)))

(run-driver #'main
            :about "Checks the sizes that hashes and GCM write down for very long messages.")
