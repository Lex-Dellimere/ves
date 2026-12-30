;;;; What the claims of one program build on: its types, the numbers spoken about and the helpers.

;; The files that write claims share one package, since they call each other in both directions.
(defpackage :proofs-claims
  (:use :cl :expressions-types :expressions-nodes :expressions-model :proofs-model
        :proofs-texts)
  (:import-from :ves-base/seeded-random #:shuffle #:choose-some)
  (:import-from :numbers-model #:fits-word)
  (:import-from :expressions-text #:node-text)
  (:import-from :expressions-writer
                #:writer-declared #:writer-scope #:writer-source #:writer-mode #:writer-usize
                #:declared-ruled #:declared-records #:declared-functions #:mode-budget
                #:mode-result #:make-prover #:choose-place #:find-held #:write-value
                #:write-statements #:write-block #:write-rows #:write-literal #:write-fitting
                #:write-truth #:write-function-argument #:print-range #:list-parts #:pick
                #:is-likely #:draw-roll #:draw-from #:new-name #:add-name #:mark-scope
                #:forget-names #:add-declaration #:add-table #:end-line)
  (:export #:make-hunt #:hunt-narrow #:hunt-record #:hunt-helpers #:hunt-late-helpers
           #:make-proof-hooks))

(in-package :proofs-claims)

;; Defined in files that load later.
(declaim (ftype function write-guard write-length-guard write-leave write-change
                write-lending-call write-list-call write-record-call write-claim
                write-narrow-name focus-name))

(defstruct (hunt (:constructor build-hunt))
  writer
  ;; The narrow types and the record that every program declares.
  narrow
  record
  ;; The numbers that guards and claims spoke about.
  (focus (make-growing))
  ;; The small functions, each a name and its text, before and behind the program.
  (helpers '())
  (late-helpers '())
  (pokable '()))

;; A number spoken about, with the names that it reads.
(defstruct spoken
  node
  uses)

(defparameter *pool* '(1 2 3 4 5 7 8 9 10 15 16 17 32 100))

(defun make-narrow-kinds (usize)
  (list (make-number-kind "Near" *address-bits* nil :low 0 :high 3 :base usize)
        (make-number-kind "Digit" 8 nil :low 0 :high 9 :base (find-plain-kind "u8"))
        (make-number-kind "Step" 16 nil :low 1 :high 16 :base (find-plain-kind "u16"))
        (make-number-kind "Turn" 32 t :low -4 :high 7 :base (find-plain-kind "i32"))
        (make-number-kind "Share" 64 nil :low 0 :high 100 :base (find-plain-kind "u64"))))

(defun make-trio ()
  (make-record-kind "Trio"
                    (list (cons "low" (find-plain-kind "u8"))
                          (cons "middle" (find-plain-kind "u16"))
                          (cons "wide" (find-plain-kind "u64")))
                    nil))

(defun make-hunt (writer)
  (build-hunt :writer writer
              :narrow (make-narrow-kinds (writer-usize writer))
              :record (make-trio)))

(defun set-entry (entries name text)
  "The entries with this text for the name, which keeps its place if it has one."
  (let ((entry (assoc name entries :test #'string=)))
    (if entry
        (progn
          (setf (cdr entry) text)
          entries)
        (append entries (list (cons name text))))))

(defun add-helper (hunt name text)
  (setf (hunt-helpers hunt) (set-entry (hunt-helpers hunt) name text)))

(defun add-late-helper (hunt name text)
  (setf (hunt-late-helpers hunt) (set-entry (hunt-late-helpers hunt) name text)))

(defun last-items (items count)
  (subseq items (max 0 (- (length items) count))))
