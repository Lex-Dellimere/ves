[
  (module_body)
  (reactor_body)
  (block)
  (row_list)
  (case_list)
  (field_list)
  (state_list)
  (c_function_list)
  (claims)
  (quoted_code)
  (assembly_body)
  (check_declaration "{")
  (parameters)
  (type_parameters)
  (type_arguments)
  (tuple_type)
  (function_type)
  (arguments)
  (patterns)
  (record_value)
  (record_pattern)
  (tuple_pattern)
  (array_pattern)
  (array)
  (tuple)
  (group)
  (index)
  (case_value)
] @indent.begin

["}" ")" "]"] @indent.branch
(type_arguments ">" @indent.branch)
(type_parameters ">" @indent.branch)

["}" ")" "]"] @indent.end

(documentation_text) @indent.auto

; Neovim adds one step for all that opens on a line. An operator over several lines adds a step of
; its own, and what stands left of it opens on the same line, so align adds that second step.
([
  (binary_expression left: (call arguments: (arguments) @indent.align))
  (binary_expression left: (cast value: (call arguments: (arguments) @indent.align)))
  (binary_expression left: (group (cast value: (call arguments: (arguments) @indent.align))))
  (binary_expression left: (group) @indent.align)
  (range low: (call arguments: (arguments) @indent.align))
  (range low: (group) @indent.align)
]
  (#set! indent.open_delimiter "("))
((binary_expression left: (array) @indent.align)
  (#set! indent.open_delimiter "["))
((binary_expression left: (record_value) @indent.align)
  (#set! indent.open_delimiter "{"))
((binary_expression left: (when_expression rows: (row_list) @indent.align))
  (#set! indent.open_delimiter "{"))

; The operators in such a group add that step where they start on the line of its bracket.
((binary_expression left: (group [
    (binary_expression "and") @indent.begin @indent.align
    (binary_expression left:
      (binary_expression "and") @indent.begin @indent.align)
    (binary_expression left: (binary_expression left:
      (binary_expression "and") @indent.begin @indent.align))
    (binary_expression left: (binary_expression left: (binary_expression left:
      (binary_expression "and") @indent.begin @indent.align)))
  ]) @_held)
  (#not-lua-match? @_held "^%(%s*\n")
  (#set! indent.open_delimiter "and"))
((binary_expression left: (group [
    (binary_expression "or") @indent.begin @indent.align
    (binary_expression left:
      (binary_expression "or") @indent.begin @indent.align)
    (binary_expression left: (binary_expression left:
      (binary_expression "or") @indent.begin @indent.align))
    (binary_expression left: (binary_expression left: (binary_expression left:
      (binary_expression "or") @indent.begin @indent.align)))
  ]) @_held)
  (#not-lua-match? @_held "^%(%s*\n")
  (#set! indent.open_delimiter "or"))
((binary_expression left: (group [
    (binary_expression (operator)) @indent.begin @indent.align
    (binary_expression left:
      (binary_expression (operator)) @indent.begin @indent.align)
    (binary_expression left: (binary_expression left:
      (binary_expression (operator)) @indent.begin @indent.align))
    (binary_expression left: (binary_expression left: (binary_expression left:
      (binary_expression (operator)) @indent.begin @indent.align)))
  ]) @_held)
  (#not-lua-match? @_held "^%(%s*\n")
  (#set! indent.open_delimiter "operator"))
