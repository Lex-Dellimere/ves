;;;; Says of one program full of claims whether each claim that the compiler proved holds.

(defpackage :proofs-judging
  (:use :cl :ves-base :random-platforms :proofs)
  (:import-from :ves-base/seeded-random #:make-chance #:draw-fraction #:draw-inclusive #:choose)
  (:import-from :random-judging #:make-verdict #:verdict-kind #:verdict-detail)
  (:import-from :expressions-judging #:find-address-bits)
  (:import-from :argument-runs #:prepare-folder #:run-once #:describe-runs)
  (:import-from :expressions-types #:*address-bits* #:kind-low #:kind-high)
  (:import-from :expressions-nodes #:draft-arguments)
  (:import-from :expressions-model #:*step-limit* #:run-draft #:too-long #:model-fault
                #:fault-reason #:missing-name #:model-run-output #:model-run-code
                #:model-run-faults #:model-run-fault)
  (:import-from :proofs-settling #:settle)
  (:export #:judge-in-folder #:judge-program #:describe-verdicts #:find-level
           #:list-argument-sets #:*step-limit-of-a-judging*))

(in-package :proofs-judging)

(defparameter *step-limit-of-a-judging* 20000)

(defparameter *sets-of-arguments* 24)

(defparameter *runs-compared* 3)

(defun find-level ()
  "The proof level that PROOF names, else Contracts."
  (environment-text "PROOF" "Contracts"))

(defun draw-argument (source kind)
  (let ((low (kind-low kind))
        (high (kind-high kind))
        (roll (draw-fraction source)))
    (cond
      ((< roll 0.55d0) (draw-inclusive source (if (< low 0) -4 0) 20))
      ((< roll 0.75d0) (choose source (list low high (1- high) (1+ low) 100 101 127)))
      (t (draw-inclusive source low high)))))

(defun list-argument-sets (draft seed)
  (let ((source (make-chance seed)))
    (loop repeat *sets-of-arguments*
          collect (loop for (nil . kind) in (draft-arguments draft)
                        collect (draw-argument source kind)))))

(defun try-run (draft given)
  "The run of the model, or :too-long, or NIL and why a fault comes before all of it."
  (handler-case (values (run-draft draft given))
    (too-long () :too-long)
    (model-fault (fault) (values nil (fault-reason fault)))))

(defun is-allowed-fault (reason)
  "At the level Errors a promise may break, and the program has to fault there."
  (and (string= (find-level) "Errors")
       (stringp reason)
       (starts-with "the promise of" reason)))

(defun judge-fault (folder platform given reason)
  "A kind and a detail when the fault may not happen, or the program does not fault."
  (if (not (is-allowed-fault reason))
      (values :false (format nil "arguments ~a: ~a" given reason))
      (let ((code (second (run-once folder platform given))))
        (unless (eql code 1)
          (values :wrong (format nil "arguments ~a: ~a, and the program ends with ~a"
                                 given reason code))))))

(defun judge-output (folder platform given run)
  "A kind and a detail when the program does not print what the model says."
  (let ((wanted (list (model-run-output run) (model-run-code run) (model-run-faults run)))
        (got (run-once folder platform given)))
    (unless (equal wanted got)
      (values :wrong (describe-runs given wanted got)))))

(defun judge-set (folder platform given run reason ran)
  "What one set of arguments shows, as a kind and a detail, or NIL when it holds."
  (cond
    (reason (judge-fault folder platform given reason))
    ((<= ran *runs-compared*) (judge-output folder platform given run))))

(defun count-claims (text)
  "How many claims stand in the text, each a new name claim_ with its type."
  (loop for place = (search "claim_" text) then (search "claim_" text :start2 (1+ place))
        while place
        count (let* ((start (+ place (length "claim_")))
                     (end (position-if-not #'digit-char-p text :start start)))
                (and end (> end start) (char= (char text end) #\:)))))

(defun judge-arguments (program folder platform seed)
  (let ((draft (proof-program-draft program))
        (ran 0))
    (dolist (given (list-argument-sets draft seed))
      (multiple-value-bind (run reason) (try-run draft given)
        (unless (eq run :too-long)
          (when (and run (plusp (model-run-faults run)))
            (setf reason (model-run-fault run)))

          (multiple-value-bind (kind detail)
              (judge-set folder platform given run reason (1+ ran))
            (when kind
              (return-from judge-arguments (values kind detail))))

          (incf ran))))

    (if (zerop ran)
        (values :skipped "")
        (values :right (format nil "~d" (count-claims (write-full-text program)))))))

(defun find-first-error (message)
  "The code and the words of the first error anywhere in the message, or NIL."
  (loop for place = (search "error[V" message)
          then (search "error[V" message :start2 (1+ place))
        while place
        do (let* ((start (+ place (length "error[")))
                  (end (position-if-not #'digit-char-p message :start (1+ start))))
             (when (and end (> end (1+ start)) (starts-with "]: " (subseq message end)))
               (let ((newline (position #\Newline message :start end)))
                 (return (format nil "~a ~a"
                                 (subseq message start end)
                                 (cut-text (subseq message (+ end 3) newline) 120))))))))

(defun judge-refusal (message)
  (let ((found (find-first-error message)))
    (if found
        (values :refused found)
        (values :broken (subseq message (max 0 (- (length message) 200)))))))

(defun judge-program (program folder compiler platform seed)
  "The kind of the verdict and its detail."
  (let ((message (settle program folder compiler)))
    (if message
        (judge-refusal message)
        (judge-arguments program folder platform seed))))

(defun judge-new-program (seed folder compiler platform)
  (handler-case
      (multiple-value-bind (kind detail)
          (judge-program (write-program seed) folder compiler platform seed)
        (make-verdict :seed seed :kind kind :detail detail))
    (missing-name (fault)
      (make-verdict :seed seed :kind :skipped :detail (princ-to-string fault)))
    (storage-condition ()
      (make-verdict :seed seed :kind :skipped :detail "recursion"))))

(defun judge-in-folder (seed folder compiler platform)
  "The verdict on one program, which is built in the folder."
  (let ((*address-bits* (find-address-bits platform))
        (*step-limit* *step-limit-of-a-judging*))
    (prepare-folder folder platform (find-level))

    (judge-new-program seed folder compiler platform)))

(defun describe-verdicts (verdicts)
  (format nil "~d claims proven in them"
          (loop for verdict in verdicts
                when (eq (verdict-kind verdict) :right)
                  sum (parse-integer (verdict-detail verdict)))))
