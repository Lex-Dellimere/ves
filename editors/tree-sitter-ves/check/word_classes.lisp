;;;; Gives each word of a file the highlight class that the compiler's own tree says it has.

(defpackage :ves-editors/word-classes
  (:use :cl :ves-base :ves-base/json :ves-editors/parser-program :ves-editors/code-views)
  (:export #:make-word-list #:word-list-has #:list-goals #:read-sheet #:find-class-of #:word-at))

(in-package :ves-editors/word-classes)

(defparameter *modifiers* '("change" "take" "copy" "untrusted" "secret" "atomic"))
(defparameter *orders* '("big" "little"))
(defparameter *accesses* '("read" "write" "acknowledge" "consume"))
(defparameter *conversions* '("wrap" "clamp" "bits"))

(defparameter *built-in*
  '("wrap" "clamp" "bits" "map" "each" "keep" "find" "any" "all" "count" "sum" "min" "max" "zip"
    "enumerate" "length" "reduce" "validate" "declassify" "send" "transform" "fields"))

(defparameter *mark-classes*
  '(("punctuation.special" "?" "!" "$" "~")
    ("punctuation.bracket" "(" ")" "[" "]" "{" "}" "<" ">")
    ("punctuation.delimiter" "," ":" ";" "." "::")
    ("operator" "=" "->" ".." "^" "-" "+" "*" "/" "%" "+%" "-%" "*%" "+|" "-|" "*|" "&" "|" "<<"
     ">>" "==" "!=" "<=" ">=")))

(defun is-one-of (word words)
  (member word words :test #'string=))

(defun make-word-list ()
  "The word tables that the grammar holds, for word-list-has."
  (parse-json (read-text (find-grammar-file "words.json"))))

(defun word-list-has (word-list table word)
  "Whether a table, such as types, holds the word."
  (find word (gethash table word-list) :test #'string=))

(defstruct sheet
  "The classes of the words of one file. given: a class for each place where the tree says one.
silent: the places that the compiler does not read. parents, goals: by the index of the node."
  view word-list words given silent parents goals)

(defun word-at (sheet place)
  (svref (sheet-words sheet) place))

(defun node-of (sheet number)
  (find-node (sheet-view sheet) number))

(defun node-index (view number)
  (- number (code-node-number (svref (view-nodes view) 0))))

(defun give (sheet place class)
  (setf (svref (sheet-given sheet) place) class))

(defun is-line-end (sheet place)
  (string= (token-kind (svref (view-tokens (sheet-view sheet)) place)) "EndOfLine"))

(defun step-over (sheet place direction count)
  "The place so many words on, where ends of lines do not count."
  (loop repeat count
        do (incf place direction)
           (loop while (is-line-end sheet place)
                 do (incf place direction)))

  place)

(defun place-after (sheet place &optional (count 1))
  (step-over sheet place 1 count))

(defun place-before (sheet place &optional (count 1))
  (step-over sheet place -1 count))

(defun is-capital (word)
  (upper-case-p (char word 0)))

(defun give-path (sheet number class)
  "Classes for a path such as Alph::Command, whose last word gets the class. Gives its place."
  (let* ((path (node-of sheet number))
         (place (code-node-token path)))
    (loop while (< place (code-node-last path))
          do (give sheet place "module")
             (setf place (place-after sheet place 2)))

    (give sheet place (if (word-list-has (sheet-word-list sheet) "types" (word-at sheet place))
                          "type.builtin"
                          class))
    place))

(defun skip-words (sheet place words)
  (loop while (is-one-of (word-at sheet place) words)
        do (setf place (place-after sheet place)))

  place)

;; Each function below gives the classes that one kind of node decides.

(defun read-module (sheet node)
  (give-path sheet (code-node-first node) "module"))

(defun read-value (sheet node)
  (give sheet (skip-words sheet (code-node-token node) '("var" "ghost")) "variable"))

(defun read-placement (sheet node)
  (give sheet (code-node-token node) "variable")
  (give sheet
        (place-after sheet (code-node-last (node-of sheet (code-node-first node))))
        "keyword"))

(defun read-type-item (sheet node)
  (give sheet (place-after sheet (code-node-token node)) "type"))

(defun read-type-parameter (sheet node)
  (let ((is-type (is-capital (word-at sheet (code-node-token node)))))
    (give sheet (code-node-token node) (if is-type "type" "variable.parameter"))

    (when (plusp (code-node-value node))
      (give sheet (code-node-last node) "keyword"))))

(defun read-function (sheet node)
  (let ((place (code-node-token node)))
    (when (is-capital (word-at sheet place))
      (give sheet place "type")
      (setf place (place-after sheet place 2)))

    (give sheet place "function")))

(defun find-parent (sheet node)
  (let ((index (node-index (sheet-view sheet) (code-node-number node))))
    (svref (sheet-parents sheet) index)))

(defun read-parameter (sheet node)
  (let ((place (code-node-token node))
        (is-in-check (string= (code-node-kind (find-parent sheet node)) "CheckItem")))
    (when (is-one-of (word-at sheet place) '("change" "take" "copy"))
      (setf place (place-after sheet place)))

    (give sheet place (if is-in-check "variable" "variable.parameter"))))

(defun read-owned (sheet node)
  (give sheet (place-after sheet (code-node-token node)) "variable"))

(defun read-reaction (sheet node)
  (let* ((trigger (place-after sheet (code-node-token node)))
         (word (word-at sheet trigger)))
    (cond ((string= word "start")
           (give sheet trigger "keyword"))
          ((string= word "interrupt")
           (give sheet (place-after sheet trigger) "constant"))
          ((string= word "input")
           (give sheet (place-after sheet trigger) "variable"))
          ((string= word "dma")
           (give sheet trigger "keyword")
           (give sheet (place-after sheet trigger) "keyword")
           (give sheet (place-after sheet trigger 2) "variable")))))

(defun read-interrupt (sheet node)
  (give sheet (place-after sheet (code-node-token node)) "constant"))

(defun read-connection (sheet node)
  (loop for (steps class) in '((1 "type") (3 "variable") (5 "type") (7 "variable"))
        do (give sheet (place-after sheet (code-node-token node) steps) class)))

(defun read-extern (sheet node)
  (give sheet (place-after sheet (code-node-token node)) "keyword"))

(defun read-reserve (sheet node)
  (give sheet (place-after sheet (code-node-token node)) "variable.builtin")

  (when (plusp (code-node-first node))
    (give sheet (place-after sheet (code-node-token node) 3) "variable")))

(defun read-unit-item (sheet node)
  (give sheet (code-node-token node) "keyword")
  (give sheet (place-after sheet (code-node-token node)) "type"))

(defun read-claim (sheet node)
  (give sheet (code-node-token node) "attribute"))

(defun read-case-item (sheet node)
  (give sheet (code-node-token node) "constructor"))

(defun read-field (sheet node)
  (give sheet (code-node-token node) "property"))

(defun skip-path (sheet place last)
  "The place of the last word of a path such as header.length."
  (loop while (and (< place last) (string= (word-at sheet (1+ place)) "."))
        do (incf place 2))

  place)

(defun skip-condition (sheet place last)
  "The place of the last word of a condition such as status.received or not status.read."
  (loop
    (setf place (skip-path sheet (skip-words sheet place '("not")) last))

    (let ((next (and (< place last) (place-after sheet place))))
      (unless (and next (is-one-of (word-at sheet next) '("and" "or")))
        (return place))

      (setf place (place-after sheet next)))))

(defun read-layout-word (sheet place last)
  "Gives the classes that one word of a field of a layout decides, and the place of its last."
  (let ((word (word-at sheet place)))
    (cond ((or (is-one-of word *orders*) (is-one-of word *accesses*))
           (give sheet place "keyword.modifier")
           place)
          ((is-one-of word '("at" "byte" "bit" "width"))
           (give sheet place "keyword")
           place)
          ((is-one-of word '("checksum" "from" "length"))
           (give sheet place "keyword")
           (let ((next (place-after sheet place)))
             (give sheet next (if (string= word "checksum") "function" "property"))
             next))
          ((string= word "after")
           (give sheet place "keyword")
           (skip-condition sheet (place-after sheet place) last))
          (t
           place))))

(defun read-layout-field (sheet node)
  (give sheet (code-node-token node) "property")

  (loop with last = (code-node-last node)
        with place = (code-node-last (node-of sheet (code-node-first node)))
        while (< place last)
        do (setf place (read-layout-word sheet (place-after sheet place) last))))

(defun read-journal (sheet node)
  (give sheet (place-after sheet (code-node-token node) 2) "variable")
  (give sheet (place-after sheet (code-node-token node) 3) "keyword"))

(defun read-migration (sheet node)
  (give sheet (code-node-token node) "keyword")
  (give sheet (place-after sheet (code-node-token node)) "keyword")

  (dolist (number (code-node-children node))
    (let ((child (node-of sheet number)))
      (when (string= (code-node-kind child) "RecordField")
        (give sheet (place-before sheet (code-node-token child)) "keyword")))))

(defun read-type-name (sheet node)
  (let ((place (code-node-token node)))
    (loop while (and (is-capital (word-at sheet place))
                     (string= (word-at sheet (1+ place)) "::"))
          do (give sheet place "module")
             (setf place (place-after sheet place 2)))

    (let* ((word (word-at sheet place))
           (is-basic (or (word-list-has (sheet-word-list sheet) "types" word)
                         (is-one-of word '("none" "never" "type")))))
      (give sheet place (if is-basic "type.builtin" "type"))

      (when (plusp (code-node-value node))
        (give sheet (code-node-last node)
              (if (and (is-capital (word-at sheet (code-node-last node)))
                       (not is-basic)
                       (zerop (code-node-second node)))
                  "constructor"
                  "type"))))))

(defun read-marked-type (sheet node)
  (give sheet (code-node-token node) "keyword.modifier"))

(defun read-unit (sheet node)
  (loop for place from (code-node-token node) to (code-node-last node) by 2
        do (give sheet place "type")))

(defun read-interrupt-claim (sheet node claim)
  "A claim such as interrupt TIM2 drop names a line and then what happens to a second one."
  (give sheet (code-node-token node)
        (if (= (first (code-node-children claim)) (code-node-number node))
            "constant"
            "constant.builtin")))

(defun read-name (sheet node)
  (let ((parent (find-parent sheet node))
        (is-goal (gethash (code-node-number node) (sheet-goals sheet))))
    (give sheet (code-node-token node) (if is-goal "type.builtin" "variable"))

    (when (and parent
               (string= (code-node-kind parent) "ClaimNode")
               (string= (word-at sheet (code-node-token parent)) "interrupt"))
      (read-interrupt-claim sheet node parent))))

(defun read-member (sheet node)
  (give-path sheet (code-node-first node) "module")
  (give sheet (code-node-last node) "variable"))

(defun read-call (sheet node)
  (if (plusp (code-node-first node))
      (give sheet
            (place-after sheet (give-path sheet (code-node-first node) "module") 2)
            "function.call")
      (give sheet (code-node-token node)
            (if (is-one-of (word-at sheet (code-node-token node)) *built-in*)
                "function.builtin"
                "function.call"))))

(defun read-generator-call (sheet node)
  (let ((call (node-of sheet (code-node-first node))))
    (when (zerop (code-node-first call))
      (give sheet (code-node-token call) "function.call"))))

(defun read-case (sheet node)
  (give-path sheet (code-node-first node) "constructor"))

(defun read-record (sheet node)
  (give-path sheet (code-node-first node) "type"))

(defun read-record-pattern (sheet node)
  (give-path sheet (code-node-first node) "type")

  (dolist (number (code-node-children node))
    (give sheet (code-node-token (node-of sheet number)) "property")))

(defun read-field-access (sheet node)
  (give sheet (code-node-last node) "property"))

(defun read-binary (sheet node)
  (let* ((left (node-of sheet (code-node-first node)))
         (place (place-after sheet (code-node-last left)))
         (token (svref (view-tokens (sheet-view sheet)) place)))
    (when (string= (token-kind token) "Mark")
      (give sheet place "operator"))))

(defun read-wait (sheet node)
  (give sheet (code-node-last node) "keyword")
  (give sheet
        (place-before sheet (code-node-token (node-of sheet (code-node-second node))))
        "keyword"))

(defun read-for (sheet node)
  "A for with a sum names it behind reduce, before the first of its children."
  (when (= (code-node-value node) 1)
    (let ((place (code-node-token (node-of sheet (first (code-node-children node))))))
      (give sheet (place-before sheet place 2) "variable")
      (give sheet (place-before sheet place 3) "keyword"))))

(defun read-lambda (sheet node)
  (dolist (number (code-node-children node))
    (let ((child (node-of sheet number)))
      (when (string= (code-node-kind child) "NamePattern")
        (give sheet (code-node-token child) "variable.parameter")))))

(defun silence (sheet first end)
  "The compiler reads nothing in a quote and in assembly but the braces."
  (fill (sheet-silent sheet) t :start first :end end))

(defun read-quote (sheet node)
  (silence sheet (1+ (code-node-token node)) (1+ (code-node-last node))))

(defun read-assembly (sheet node)
  (give sheet (place-after sheet (code-node-token node)) "keyword")

  (let ((place (place-after sheet (code-node-token node) 2)))
    (loop until (string= (word-at sheet place) "{")
          do (unless (string= (word-at sheet place) ",")
               (give sheet place "variable.builtin"))

             (setf place (place-after sheet place)))

    (silence sheet (1+ place) (code-node-last node))))

(defun read-wildcard (sheet node)
  (give sheet (code-node-token node) "variable.builtin"))

(defun read-name-pattern (sheet node)
  "The name of a parameter has its class from the function around it."
  (unless (svref (sheet-given sheet) (code-node-token node))
    (give sheet (code-node-token node) "variable")))

(defun read-rest-pattern (sheet node)
  (when (> (code-node-last node) (code-node-token node))
    (give sheet (code-node-last node) "variable")))

(defparameter *readers*
  '(("ModuleNode" . read-module) ("UseNode" . read-module)
    ("ValueItem" . read-value) ("LocalNode" . read-value)
    ("PlacementItem" . read-placement)
    ("TypeItem" . read-type-item) ("ReactorItem" . read-type-item)
    ("TypeParameter" . read-type-parameter)
    ("FunctionItem" . read-function)
    ("ParameterNode" . read-parameter)
    ("OwnsNode" . read-owned) ("PortNode" . read-owned)
    ("ReactionNode" . read-reaction)
    ("InterruptItem" . read-interrupt)
    ("ConnectItem" . read-connection)
    ("ExternItem" . read-extern)
    ("ReserveItem" . read-reserve)
    ("UnitItem" . read-unit-item) ("FrameItem" . read-unit-item)
    ("ClaimNode" . read-claim)
    ("ChoiceCase" . read-case-item) ("LayoutState" . read-case-item)
    ("RecordField" . read-field) ("JournalField" . read-field) ("FieldInit" . read-field)
    ("LayoutField" . read-layout-field)
    ("JournalBase" . read-journal)
    ("MigrationNode" . read-migration)
    ("TypeName" . read-type-name)
    ("MarkedType" . read-marked-type)
    ("UnitNode" . read-unit)
    ("NameNode" . read-name)
    ("MemberNode" . read-member)
    ("CallNode" . read-call)
    ("GeneratorCall" . read-generator-call)
    ("CaseNode" . read-case) ("CasePattern" . read-case)
    ("RecordNode" . read-record)
    ("RecordPattern" . read-record-pattern)
    ("FieldNode" . read-field-access)
    ("BinaryNode" . read-binary)
    ("WaitNode" . read-wait)
    ("ForNode" . read-for)
    ("LambdaNode" . read-lambda)
    ("QuoteNode" . read-quote)
    ("AsmNode" . read-assembly)
    ("AnyPattern" . read-wildcard) ("DropNode" . read-wildcard)
    ("NamePattern" . read-name-pattern)
    ("RestPattern" . read-rest-pattern)))

(defun make-reader-table ()
  (let ((table (make-hash-table :test 'equal)))
    (loop for (kind . reader) in *readers*
          do (setf (gethash kind table) reader))

    table))

(defparameter *reader-table* (make-reader-table))

(defun list-inner-numbers (node)
  (list* (code-node-first node)
         (code-node-second node)
         (code-node-third node)
         (code-node-children node)))

(defun list-parents (view)
  "For each node the first one that holds it, or NIL."
  (let ((parents (make-array (length (view-nodes view)) :initial-element nil)))
    (loop for node across (view-nodes view)
          do (dolist (number (list-inner-numbers node))
               (when (find-node view number)
                 (let ((index (node-index view number)))
                   (unless (svref parents index)
                     (setf (svref parents index) node))))))

    parents))

(defun list-words (view)
  (let ((words (make-array (length (view-tokens view)))))
    (dotimes (place (length words) words)
      (setf (svref words place) (read-token view place)))))

(defun is-conversion (view word-list node)
  "Whether a call converts to a type whose word is also a name in this file."
  (and (string= (code-node-kind node) "CallNode")
       (zerop (code-node-first node))
       (= (length (code-node-children node)) 2)
       (is-one-of (read-token view (code-node-token node)) *conversions*)
       (let ((goal (find-node view (second (code-node-children node)))))
         (and (string= (code-node-kind goal) "NameNode")
              (word-list-has word-list "types" (read-token view (code-node-token goal)))))))

(defun list-goals (view word-list)
  "The numbers of the nodes that name the type a conversion goes to.
Where a name of the file is the word of a type, the compiler makes a NameNode of that type too."
  (let ((goals (make-hash-table)))
    (loop for node across (view-nodes view)
          when (is-conversion view word-list node)
            do (setf (gethash (second (code-node-children node)) goals) t))

    goals))

(defun read-sheet (view word-list)
  "Gives every word of the file its class."
  (let* ((count (length (view-tokens view)))
         (sheet (make-sheet :view view
                            :word-list word-list
                            :words (list-words view)
                            :given (make-array count :initial-element nil)
                            :silent (make-array count :initial-element nil)
                            :parents (list-parents view)
                            :goals (list-goals view word-list))))
    (loop for node across (view-nodes view)
          for reader = (gethash (code-node-kind node) *reader-table*)
          when reader
            do (funcall reader sheet node))

    sheet))

(defun class-of-word (sheet place)
  "The class of a word that no node says more of."
  (let ((word (word-at sheet place)))
    (cond ((and (plusp place) (string= (word-at sheet (1- place)) "@")) "keyword.directive")
          ((is-one-of word *modifiers*) "keyword.modifier")
          ((string= word "ret") "keyword.return")
          ((is-one-of word '("true" "false" "none")) "constant.builtin")
          ((word-list-has (sheet-word-list sheet) "reserved" word) "keyword")
          (t "nothing"))))

(defun class-of-mark (mark)
  (if (string= mark "@")
      "keyword.directive"
      (first (find mark *mark-classes*
                   :test (lambda (wanted row) (is-one-of wanted (rest row)))))))

(defun find-class-of (sheet place)
  "The class of the word at a place, or NIL for one that has none."
  (let ((kind (token-kind (svref (view-tokens (sheet-view sheet)) place))))
    (cond ((svref (sheet-silent sheet) place) nil)
          ((svref (sheet-given sheet) place))
          ((string= kind "Word") (class-of-word sheet place))
          ((string= kind "Mark") (class-of-mark (word-at sheet place)))
          ((is-one-of kind '("Number" "Decimal" "Quantity")) "number"))))
