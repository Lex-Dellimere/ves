;;;; The kinds of random programs, each with a generator in a file and a package of its name.

(defpackage :random-kinds
  (:use :cl)
  (:import-from :routines #:program-target)
  (:export #:kind #:kind-name #:kind-most-refused #:kind-way #:kind-needs-linux #:list-kinds
           #:find-kind #:call-kind #:has-kind-function #:find-kind-target #:prepare-kind-compiler
           #:find-kind-reducer))

(in-package :random-kinds)

(defstruct kind
  "The compiler may refuse some programs of a kind, since its proofs are not complete, but no larger
share of them than most-refused. More would mean that the kind tests nothing any more. The way is
:run, :build, :check-then-run, :questions, :argument-runs, :memory-runs, :changed-forms,
:number-runs, :claims, :take-out or :judges-itself."
  name
  most-refused
  (way :run)
  ;; A watched board does not run them: they need a Stdout, arguments or the fault lines of Linux,
  ;; or they pick where they run.
  needs-linux)

(defparameter *kind-names*
  '("turns" "pressure" "crowded" "overwrites" "copies" "checks" "tables" "counters" "stores"
    "both" "choices" "walks" "joined_bytes" "secret_loops" "local_copies" "slices"
    "early_ends" "waits" "gathered_bytes" "odd_fields" "held_limits"
    "wide_limits" "few_rounds" "signed_walks" "rings" "floats" "logs" "lambdas"
    "fields" "sends" "look_ups"
    "reactions" "layouts" "roads" "owners" "stale" "parts" "modes" "ports" "losses"
    "faults" "reactors" "late" "values" "moved" "expressions"
    "tight" "patterns" "same_rules" "proofs" "out_of_range" "memory" "linear"
    "changes" "loops" "loop_figures" "levels" "deepest" "lanes" "deadlines" "deadline_model"))

(defparameter *shares-of-refusals*
  '(("roads" . 1/20) ("owners" . 4/5) ("stale" . 3/5) ("parts" . 3/5) ("modes" . 1/20)
    ("ports" . 1/20) ("losses" . 4/5) ("faults" . 1/20) ("reactors" . 1/20) ("late" . 1/20)
    ("values" . 3/10) ("moved" . 1/10) ("expressions" . 1/4) ("proofs" . 1/10)
    ("out_of_range" . 1/10) ("linear" . 5/6) ("changes" . 3/5) ("levels" . 1/20)
    ("deadlines" . 1/2) ("early_ends" . 1/500))
  "All other kinds have no refusals. For linear the share is of its changed forms.")

(defparameter *kinds-tried-otherwise*
  '(("tight" . :build) ("patterns" . :check-then-run) ("same_rules" . :questions)
    ("expressions" . :argument-runs) ("proofs" . :claims) ("out_of_range" . :take-out)
    ("memory" . :memory-runs) ("linear" . :changed-forms) ("changes" . :number-runs)
    ("loops" . :judges-itself) ("loop_figures" . :judges-itself) ("levels" . :judges-itself)
    ("deepest" . :judges-itself) ("lanes" . :judges-itself) ("deadlines" . :judges-itself)
    ("deadline_model" . :judges-itself))
  "All other kinds build one program and run it.")

(defparameter *linux-kinds*
  '("fields" "layouts" "reactions" "reactors" "late" "values" "moved" "expressions"
    "proofs" "out_of_range" "memory" "linear" "changes"))

(defun is-listed (name names)
  (and (member name names :test #'string=)
       t))

(defun make-listed-kind (name)
  (let ((way (or (cdr (assoc name *kinds-tried-otherwise* :test #'string=)) :run)))
    (make-kind :name name
               :most-refused (or (cdr (assoc name *shares-of-refusals* :test #'string=)) 0)
               :way way
               :needs-linux (or (eq way :judges-itself)
                                (is-listed name *linux-kinds*)))))

(defun list-kinds ()
  (mapcar #'make-listed-kind *kind-names*))

(defun find-kind (name)
  (or (find name (list-kinds) :key #'kind-name :test #'string=)
      (error "there is no kind ~a. The kinds are~{ ~a~}" name (mapcar #'kind-name (list-kinds)))))

(defun find-kind-package (kind)
  (find-package (string-upcase (substitute #\- #\_ (kind-name kind)))))

(defun find-kind-symbol (kind name)
  (find-symbol name (find-kind-package kind)))

(defun has-kind-function (kind name)
  "Whether the generator of the kind has a function of this name."
  (let ((function-name (find-kind-symbol kind name)))
    (and function-name (fboundp function-name))))

(defun call-kind (kind name &rest arguments)
  "Calls the function of this name in the generator of the kind. A fault when it has none."
  (unless (has-kind-function kind name)
    (error "the kind ~a cannot do that" (kind-name kind)))

  (apply (find-kind-symbol kind name) arguments))

(defun prepare-kind-compiler (kind compiler folder)
  "The compiler for the programs of a kind, which some make from the given one in the folder."
  (let ((prepare (find-kind-symbol kind "PREPARE-COMPILER")))
    (if (and prepare (fboundp prepare))
        (funcall prepare compiler folder)
        compiler)))

(defun find-kind-reducer (kind)
  "The function that cuts a failing program of the kind down, or NIL."
  (let ((package (find-package (string-upcase (format nil "~a-reducing" (kind-name kind))))))
    (when package
      (find-symbol "CUT-DOWN" package))))

(defun choose-by-seed (targets seed)
  (elt targets (mod seed (length targets))))

(defun find-kind-target (kind program seed)
  "The target of the program itself, or the one that its generator has for the seed, or NIL."
  (let ((targets (find-kind-symbol kind "*TARGETS*")))
    (or (program-target program)
        (when (and targets (boundp targets))
          (choose-by-seed (symbol-value targets) seed)))))
