;;; ves-mode.el --- Major mode for Ves  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "29.1"))
;; Keywords: languages

;;; Commentary:

;; The mode reads files with the tree-sitter grammar in ../tree-sitter-ves.
;; `ves-mode-build-grammar' compiles it with the C compiler of the system.

;;; Code:

(require 'treesit)
(require 'ves-words)

(defgroup ves nil
  "Editing Ves."
  :group 'languages)

(defcustom ves-mode-indent-offset 4
  "Columns of one level of indent."
  :type 'integer
  :safe #'integerp
  :group 'ves)

(defconst ves-mode--folder
  (file-name-directory (or load-file-name buffer-file-name default-directory))
  "The folder that holds this file.")

(defvar ves-mode-syntax-table
  (let ((table (make-syntax-table)))
    (modify-syntax-entry ?_ "_" table)
    (modify-syntax-entry ?\" "\"" table)
    (modify-syntax-entry ?\\ "\\" table)
    (dolist (mark '(?+ ?- ?* ?/ ?% ?& ?| ?^ ?< ?> ?= ?! ?? ?$ ?@ ?~ ?: ?\; ?. ?,))
      (modify-syntax-entry mark "." table))
    table)
  "Syntax table of `ves-mode'.")

(defun ves-mode-build-grammar ()
  "Compile the grammar beside this file and put it where Emacs looks for grammars."
  (interactive)
  (let* ((source (expand-file-name "../tree-sitter-ves/src" ves-mode--folder))
         (folder (expand-file-name "tree-sitter" user-emacs-directory))
         (name (concat "libtree-sitter-ves" (car dynamic-library-suffixes)))
         (output (expand-file-name name folder)))
    (make-directory folder t)
    (with-temp-buffer
      (unless (eq 0 (call-process "cc" nil t nil "-shared" "-fPIC" "-O2" "-I" source
                                  (expand-file-name "parser.c" source)
                                  (expand-file-name "scanner.c" source)
                                  "-o" output))
        (error "The grammar does not compile: %s" (buffer-string))))
    (message "Wrote %s" output)))

(defvar ves-mode--keywords
  '("after" "and" "as" "asm" "at" "bit" "byte" "c" "check" "checksum" "choice" "collect"
    "connect" "cycles" "every" "extern" "for" "frame" "from" "full" "ghost" "half" "if" "in"
    "input" "interrupt" "journal" "layout" "length" "migrate" "module" "not" "of" "old" "on" "or"
    "output" "owns" "per" "quote" "reactor" "record" "reduce" "ref" "reserve" "ret" "states"
    "touches" "type" "unit" "use" "var" "version" "wait" "when" "width" "within")
  "The words of the grammar that stand for themselves.")

(defvar ves-mode--font-lock-settings
  (treesit-font-lock-rules
   :language 'ves
   :feature 'comment
   '((documentation ["@module" "@type" "@function" "@doc"] @font-lock-preprocessor-face)
     (documentation "\"\"\"" @font-lock-doc-face)
     (documentation_text) @font-lock-doc-face)

   :language 'ves
   :feature 'string
   '((text ["\""] @font-lock-string-face)
     (text) @font-lock-string-face)

   :language 'ves
   :feature 'escape
   :override t
   '((escape_sequence) @font-lock-escape-face
     (text_value) @font-lock-variable-use-face)

   :language 'ves
   :feature 'keyword
   `([,@ves-mode--keywords] @font-lock-keyword-face
     [(mode) (byte_order) (access) (start_trigger)] @font-lock-keyword-face
     (qualified_type qualifier: _ @font-lock-keyword-face)
     (transfer_trigger "dma" @font-lock-keyword-face)
     (claim_name) @font-lock-preprocessor-face)

   :language 'ves
   :feature 'definition
   '((type_declaration name: (type_name) @font-lock-type-face)
     (type_parameter name: (type_name) @font-lock-type-face)
     (type_parameter name: (name) @font-lock-variable-name-face)
     (reactor_declaration name: (type_name) @font-lock-type-face)
     (unit_declaration name: (name) @font-lock-type-face)
     (frame_declaration name: (name) @font-lock-type-face)
     (choice_case name: (type_name) @font-lock-constant-face)
     (layout_state name: (type_name) @font-lock-constant-face)
     (function_declaration name: (name) @font-lock-function-name-face)
     (c_function name: (name) @font-lock-function-name-face)
     (parameter name: (name) @font-lock-variable-name-face)
     (check_variable name: (name) @font-lock-variable-name-face)
     (value_declaration name: (name) @font-lock-variable-name-face)
     (placement_declaration name: (name) @font-lock-variable-name-face)
     (owns_declaration name: (name) @font-lock-variable-name-face)
     (state_declaration name: (name) @font-lock-variable-name-face)
     (port_declaration name: (name) @font-lock-variable-name-face)
     (reserve_declaration name: (name) @font-lock-variable-name-face)
     (local_declaration name: (name) @font-lock-variable-name-face)
     (reduction name: (name) @font-lock-variable-name-face)
     (assignment place: (name) @font-lock-variable-name-face)
     (record_pattern (bound_name) @font-lock-property-name-face)
     (bound_name) @font-lock-variable-name-face
     (record_field name: (name) @font-lock-property-name-face)
     (layout_field name: (name) @font-lock-property-name-face)
     (journal_field name: (name) @font-lock-property-name-face)
     (old_field name: (name) @font-lock-property-name-face))

   :language 'ves
   :feature 'type
   '((basic_type) @font-lock-type-face
     (module_path (type_name) @font-lock-constant-face)
     (_ scope: (type_name) @font-lock-constant-face)
     (scoped_type name: (type_name) @font-lock-type-face)
     (generic_type name: [(basic_type) (type_name) (name)] @font-lock-type-face)
     (type_arguments (member name: (name) @font-lock-type-face))
     (measured_type type: (type_name) @font-lock-type-face)
     (measured_type frame: (name) @font-lock-type-face)
     (unit (name) @font-lock-type-face)
     (state_type type: (type_name) @font-lock-type-face)
     (state_type state: (type_name) @font-lock-constant-face)
     (function_declaration owner: (type_name) @font-lock-type-face)
     (port_reference reactor: (type_name) @font-lock-type-face)
     (record_value name: (type_name) @font-lock-type-face)
     (record_pattern name: (type_name) @font-lock-type-face)
     (case_value name: (type_name) @font-lock-constant-face)
     (case_pattern name: (type_name) @font-lock-constant-face)
     (type/name) @font-lock-type-face
     (type_name) @font-lock-type-face)

   :language 'ves
   :feature 'function
   `(((call function: (name) @font-lock-builtin-face)
      (:match ,(concat "\\`" (regexp-opt ves-words-functions t) "\\'") @font-lock-builtin-face))
     (call function: (name) @font-lock-function-call-face)
     (call function: (member name: (name) @font-lock-function-call-face))
     (generator_call generator: (name) @font-lock-function-call-face)
     (generator_call generator: (member name: (name) @font-lock-function-call-face))
     (layout_field checksum: (name) @font-lock-function-call-face)
     (assembly_line instruction: (assembly_word) @font-lock-builtin-face))

   :language 'ves
   :feature 'constant
   '([(boolean) (none)] @font-lock-constant-face
     (interrupt_trigger line: (name) @font-lock-constant-face)
     (interrupt_declaration line: (name) @font-lock-constant-face)
     (claim line: (name) @font-lock-constant-face)
     (claim edge: (name) @font-lock-constant-face)
     (assembly_block register: (name) @font-lock-builtin-face)
     (reserve_declaration register: (name) @font-lock-builtin-face))

   :language 'ves
   :feature 'number
   '([(integer) (decimal) (quantity) (assembly_number)] @font-lock-number-face)

   :language 'ves
   :feature 'property
   '((field_access field: (name) @font-lock-property-use-face)
     (field_value name: (name) @font-lock-property-use-face)
     (layout_field length: (name) @font-lock-property-use-face)
     (layout_field first: (name) @font-lock-property-use-face))

   :language 'ves
   :feature 'operator
   '([(operator) "=" "->" ".." "^" "-"] @font-lock-operator-face
     ["?" "!" "$" "~"] @font-lock-negation-char-face)

   :language 'ves
   :feature 'bracket
   '(["(" ")" "[" "]" "{" "}"] @font-lock-bracket-face)

   :language 'ves
   :feature 'delimiter
   '(["," ":" ";" "." "::"] @font-lock-delimiter-face)

   :language 'ves
   :feature 'variable
   '((name) @font-lock-variable-use-face))
  "Font lock rules of `ves-mode'.")

(defconst ves-mode--bodies
  (rx bos (or "module_body" "reactor_body" "block" "row_list" "case_list" "field_list"
              "state_list" "c_function_list" "quoted_code" "assembly_body")
      eos)
  "The nodes that stand in braces behind a header.")

(defconst ves-mode--counted
  (rx bos (or "parameters" "arguments" "patterns" "record_value" "array" "tuple"
              "type_arguments" "tuple_type" "function_type")
      eos)
  "The nodes whose brackets each add a level of indent.")

(defconst ves-mode--operated
  (rx bos (or "binary_expression" "range") eos)
  "The nodes with an operator between two values.")

(defconst ves-mode--holders
  (rx bos (or "group" "index" "case_value") eos)
  "The nodes whose brackets hold one value.")

(defun ves-mode--chain-p (node)
  "Whether NODE holds the operators of a whole bracket, which add a level of indent."
  (let ((parent (treesit-node-parent node)))
    (and parent
         (string-match-p ves-mode--operated (treesit-node-type node))
         (string-match-p ves-mode--holders (treesit-node-type parent)))))

(defun ves-mode--adds-level-p (node)
  "Whether the lines inside NODE stand a level deeper."
  (or (string-match-p ves-mode--counted (treesit-node-type node))
      (ves-mode--chain-p node)))

(defun ves-mode--above (node predicate)
  "Count the nodes around NODE that open on its first line and fit PREDICATE."
  (let ((line (save-excursion
                (goto-char (treesit-node-start node))
                (line-beginning-position)))
        (count 0))
    (while (and (setq node (treesit-node-parent node))
                (>= (treesit-node-start node) line))
      (when (funcall predicate node)
        (setq count (1+ count))))
    count))

(defun ves-mode--closing-offset (_node parent &rest _)
  "Give one level for each node around PARENT that opens on its line."
  (* ves-mode-indent-offset (ves-mode--above parent #'ves-mode--adds-level-p)))

(defun ves-mode--items-offset (node parent &rest _)
  "Give the closing offset of NODE and PARENT, and a level for PARENT."
  (+ ves-mode-indent-offset (ves-mode--closing-offset node parent)))

(defun ves-mode--end-offset (_node parent &rest _)
  "Give one level for each chain of operators that opens on the line of the block PARENT."
  (* ves-mode-indent-offset (ves-mode--above parent #'ves-mode--chain-p)))

(defun ves-mode--lines-offset (node parent &rest _)
  "Give the end offset of NODE and PARENT, and a level for the block PARENT."
  (+ ves-mode-indent-offset (ves-mode--end-offset node parent)))

(defvar ves-mode--indent-rules
  `((ves
     ((and (node-is "\\`}\\'") (parent-is ,ves-mode--bodies))
      ves-mode--header-start ves-mode--end-offset)
     ;; Claims behind a long rule start on a later line, so their declaration gives the indent.
     ((and (node-is "\\`}\\'") (parent-is "\\`claims\\'")) ves-mode--header-start 0)
     ((parent-is "\\`claims\\'") ves-mode--header-start ves-mode-indent-offset)
     ((node-is "\\`[])}]\\'") parent-bol ves-mode--closing-offset)
     ((match "\\`>\\'" "\\`type_") parent-bol 0)
     ((parent-is "\\`source_file\\'") column-0 0)
     ((parent-is "documentation") no-indent)
     (ves-mode--after-documentation parent-bol 0)
     (no-node ves-mode--around-start ves-mode--around-offset)
     ((parent-is ,ves-mode--bodies) ves-mode--header-start ves-mode--lines-offset)
     ((parent-is ,ves-mode--operated) ves-mode--operators-start ves-mode--operators-offset)
     ((parent-is "ERROR") prev-line 0)
     ((parent-is ,ves-mode--counted) parent-bol ves-mode--items-offset)
     ((parent-is ,ves-mode--holders) parent-bol ves-mode--items-offset)
     (catch-all parent-bol ves-mode-indent-offset)))
  "Indent rules of `ves-mode'.")

(defun ves-mode--header-start (_node parent &rest _)
  "Give the first letter of the line where the header of the block PARENT starts."
  (save-excursion
    (goto-char (treesit-node-start (or (treesit-node-parent parent) parent)))
    (back-to-indentation)
    (point)))

(defconst ves-mode--brackets
  (rx bos (or "claims" "parameters" "arguments" "patterns" "record_value" "array" "tuple"
              "group" "type_arguments" "tuple_type" "function_type" "array_type"
              "check_declaration")
      eos)
  "The nodes that stand in brackets of their own.")

(defun ves-mode--around (place)
  "Give the innermost node with brackets around the empty line at PLACE."
  (treesit-parent-until
   (treesit-node-on place place 'ves)
   (lambda (node)
     (and (< (treesit-node-start node) place (treesit-node-end node))
          (or (string-match-p ves-mode--bodies (treesit-node-type node))
              (string-match-p ves-mode--brackets (treesit-node-type node)))))
   t))

(defun ves-mode--around-start (_node _parent bol &rest _)
  "Give the first letter of the line that the empty line at BOL belongs to."
  (let ((around (ves-mode--around bol)))
    (cond ((null around) (save-excursion (goto-char bol) (line-beginning-position)))
          ((string-match-p ves-mode--bodies (treesit-node-type around))
           (ves-mode--header-start nil around))
          (t (save-excursion
               (goto-char (treesit-node-start around))
               (back-to-indentation)
               (point))))))

(defun ves-mode--around-offset (_node _parent bol &rest _)
  "Give the indent of the empty line at BOL inside its brackets."
  (let ((around (ves-mode--around bol)))
    (cond ((null around) 0)
          ((string-match-p ves-mode--bodies (treesit-node-type around))
           (ves-mode--lines-offset nil around))
          (t (ves-mode--items-offset nil around)))))

(defun ves-mode--after-documentation (node &rest _)
  "Whether NODE starts the line below the doc of its declaration."
  (and node
       (equal (treesit-node-type (treesit-node-prev-sibling node t)) "documentation")))

(defun ves-mode--operators (parent)
  "Give the outermost of the operators around PARENT."
  (treesit-parent-while
   parent
   (lambda (node) (string-match-p ves-mode--operated (treesit-node-type node)))))

(defun ves-mode--operators-start (_node parent &rest _)
  "Give the first letter of the line where the operators around PARENT start."
  (save-excursion
    (goto-char (treesit-node-start (ves-mode--operators parent)))
    (back-to-indentation)
    (point)))

(defun ves-mode--operators-offset (_node parent &rest _)
  "Give no indent when the operators around PARENT start a line of their own."
  (let ((operators (ves-mode--operators parent)))
    (if (= (treesit-node-start operators) (ves-mode--operators-start nil parent))
        0
      (ves-mode--items-offset nil operators))))

(defun ves-mode--name (node)
  "Give the name of the declaration NODE."
  (let ((name (treesit-node-child-by-field-name node "name"))
        (owner (treesit-node-child-by-field-name node "owner"))
        (line (treesit-node-child-by-field-name node "line"))
        (trigger (treesit-node-child-by-field-name node "trigger")))
    (concat (when owner (concat (treesit-node-text owner t) "::"))
            (cond (trigger (concat "on " (treesit-node-text trigger t)))
                  (t (treesit-node-text (or name line) t))))))

(defun ves-mode--propertize (start end)
  "Make each quote inside a doc text between START and END plain, so that it closes nothing."
  (dolist (capture (treesit-query-capture 'ves '((documentation_text) @text) start end))
    (save-excursion
      (goto-char (treesit-node-start (cdr capture)))
      (while (search-forward "\"" (treesit-node-end (cdr capture)) t)
        (put-text-property (1- (point)) (point) 'syntax-table (string-to-syntax "."))))))

(defvar ves-mode--imenu-settings
  '(("Module" "\\`module_declaration\\'" nil ves-mode--name)
    ("Type" "\\`type_declaration\\'" nil ves-mode--name)
    ("Reactor" "\\`reactor_declaration\\'" nil ves-mode--name)
    ("Reaction" "\\`\\(?:reaction\\|interrupt_declaration\\)\\'" nil ves-mode--name)
    ("Function" "\\`\\(?:function_declaration\\|c_function\\)\\'" nil ves-mode--name)
    ("Value" "\\`\\(?:value\\|placement\\)_declaration\\'" nil ves-mode--name))
  "What `imenu' lists in a Ves file.")

;;;###autoload
(define-derived-mode ves-mode prog-mode "Ves"
  "Major mode for Ves."
  :syntax-table ves-mode-syntax-table
  (unless (treesit-ready-p 'ves)
    (error "Build the Ves grammar first with M-x ves-mode-build-grammar"))
  (treesit-parser-create 'ves)
  ;; Ves has no comments, and `hs-minor-mode' asks for these two.
  (setq-local comment-start "")
  (setq-local comment-end "")
  (setq-local indent-tabs-mode nil)
  (setq-local tab-width ves-mode-indent-offset)
  (setq-local fill-column 100)
  (setq-local electric-indent-chars (append "})]" electric-indent-chars))
  (setq-local syntax-propertize-function #'ves-mode--propertize)
  (setq-local treesit-font-lock-settings ves-mode--font-lock-settings)
  (setq-local treesit-font-lock-feature-list
              '((comment definition)
                (keyword string type)
                (constant escape function number property)
                (bracket delimiter operator variable)))
  ;; In a file with a deep tree Emacs asks for colours a part at a time, and a part does not hold
  ;; the declaration that a name belongs to.
  (setq-local treesit--font-lock-fast-mode nil)
  (setq-local treesit-simple-indent-rules ves-mode--indent-rules)
  (setq-local treesit-simple-imenu-settings ves-mode--imenu-settings)
  (setq-local treesit-defun-name-function #'ves-mode--name)
  (setq-local treesit-defun-type-regexp
              (rx bos (or "function_declaration" "type_declaration" "reactor_declaration"
                          "reaction" "interrupt_declaration" "extern_declaration")
                  eos))
  (treesit-major-mode-setup))

;; `hs-minor-mode' folds each pair of braces.
(defvar hs-special-modes-alist)
(with-eval-after-load 'hideshow
  (add-to-list 'hs-special-modes-alist
               '(ves-mode "{" "}" "@\\(?:module\\|type\\|function\\|doc\\)" nil nil)))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.ves\\'" . ves-mode))

(provide 'ves-mode)
;;; ves-mode.el ends here
