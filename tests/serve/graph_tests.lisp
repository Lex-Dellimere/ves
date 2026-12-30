;;;; The parts of a project and their ties, as ves/graph gives them.

(defpackage :graph-tests
  (:use :cl :ves-base :ves-base/json :checks :text-places :editor :workspace))

(in-package :graph-tests)

(defparameter *levels* (read-source "levels.ves"))
(defparameter *scale* "src/tools/scale.ves")
(defparameter *limits* "src/tools/limits.ves")

(defmacro with-levels ((workspace) &body body)
  "Binds a program with two reactors and two modules."
  `(with-workspace (,workspace (make-files "build.ves" (read-source "build.ves")
                                           *main* *levels*
                                           *scale* (read-source "scale.ves")
                                           *limits* (read-source "limits.ves")))
     (open-file ,workspace)
     (check-main ,workspace)
     ,@body))

(defun ask-graph (workspace kind)
  (ask-file workspace "ves/graph" :more (list "of" kind)))

(defun list-nodes (graph)
  (coerce (read-field graph "nodes") 'list))

(defun find-node (graph id)
  (find id (list-nodes graph)
        :key (lambda (node) (read-field node "id"))
        :test #'is-same))

(defun name-node (graph id)
  "The name of a node behind the name of what holds it, such as Sink.levels."
  (let* ((node (find-node graph id))
         (holder (find-node graph (read-field node "inside"))))
    (format nil "~@[~A.~]~A"
            (and holder (read-field holder "name"))
            (read-field node "name"))))

(defun list-named-nodes (graph)
  "Each node as its name and its kind."
  (loop for node in (list-nodes graph)
        collect (list (name-node graph (read-field node "id")) (read-field node "kind"))))

(defun list-ties (graph)
  "Each edge as the name where it begins, its kind, the name where it ends and its count."
  (loop for edge across (read-field graph "edges")
        collect (list (name-node graph (read-field edge "from"))
                      (read-field edge "kind")
                      (name-node graph (read-field edge "to"))
                      (read-field edge "count"))))

(defun check-place-of-module (workspace node name)
  "The place of a module is its name in its own file."
  (let ((place (read-field node "place")))
    (check-same "the file" (read-field place "uri") (make-uri (locate workspace name)))
    (check-same "the words at the place"
                (cut-range (read-text (locate workspace name)) (read-field place "range"))
                (read-field node "name"))))

(defun find-named-node (graph name)
  (or (find name (list-nodes graph)
            :key (lambda (node) (read-field node "name"))
            :test #'string=)
      (error "there is no node ~A" name)))

(defun test-graph-of-modules ()
  (with-levels (workspace)
    (let ((graph (ask-graph workspace "modules")))
      (check-same-set "modules"
                      (list-named-nodes graph)
                      '(("main.ves" "program") ("Tools::Scale" "module")
                        ("Tools::Limits" "module") ("Linux" "library")))
      (check-same "ties that are missing"
                  (set-difference '(("main.ves" "uses" "Tools::Scale" 2)
                                    ("main.ves" "uses" "Tools::Limits" 1)
                                    ("Tools::Scale" "uses" "Tools::Limits" 1))
                                  (list-ties graph)
                                  :test #'equal)
                  '())
      (check-same "it is whole" (read-field graph "whole") t)
      (check-same "what is left out" (read-field graph "left_out") 0)
      (check-place-of-module workspace (find-named-node graph "Tools::Scale") *scale*)
      (check-place-of-module workspace (find-named-node graph "Tools::Limits") *limits*))))

(defun test-graph-of-reactors ()
  (with-levels (workspace)
    (let ((graph (ask-graph workspace "reactors")))
      (check-same-set "parts"
                      (list-named-nodes graph)
                      '(("Source" "reactor") ("Sink" "reactor")
                        ("Source.levels" "output") ("Source.on every 2ms" "reaction")
                        ("Sink.out" "device") ("Sink.levels" "input") ("Sink.ends" "input")
                        ("Sink.on input levels(level)" "reaction")
                        ("Sink.on input ends(is_over)" "reaction")))
      (check-same-set "ties"
                      (list-ties graph)
                      '(("Source.levels" "sends" "Sink.levels" 1)
                        ("Source.on every 2ms" "uses" "Source.levels" 2)
                        ("Sink.on input levels(level)" "uses" "Sink.levels" 1)
                        ("Sink.on input levels(level)" "uses" "Sink.out" 1)
                        ("Sink.on input ends(is_over)" "uses" "Sink.ends" 1))))))

(defun test-graph-beside-an-error ()
  (with-levels (workspace)
    (show-text workspace (replace-once *levels* "Linux::write(out" "Linux::wite(out"))

    (let ((modules (ask-graph workspace "modules"))
          (reactors (ask-graph workspace "reactors")))
      (check-same "the graph is whole" (read-field modules "whole") nil)
      (find-named-node modules "main.ves")
      (find-named-node modules "Tools::Scale")
      (find-named-node reactors "Source")
      (find-named-node reactors "Sink"))))

(defparameter *wrong-parameters* -32602)

(defun test-graphs-that-are-refused ()
  (with-levels (workspace)
    (check-same "the graph of a file in no project"
                (request (workspace-editor workspace)
                         "ves/graph"
                         (add-fields (make-file-item "/nowhere/main.ves") "of" "modules"))
                nil)
    (check-same "the answer to another word"
                (find-json (ask-graph workspace "rivers") "code")
                *wrong-parameters*)))
