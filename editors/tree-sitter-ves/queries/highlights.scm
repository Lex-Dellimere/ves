; Each word matches one pattern, so the order of the patterns means nothing.

; Modules, types and cases

(module_path (type_name) @module)
(scoped_type scope: (type_name) @module)
(member scope: (type_name) @module)
(case_value scope: (type_name) @module)
(record_value scope: (type_name) @module)
(case_pattern scope: (type_name) @module)
(record_pattern scope: (type_name) @module)

(basic_type) @type.builtin

(type/type_name) @type
(type/name) @type
(array_type item: [(type_name) (name)] @type)
(scoped_type name: (type_name) @type)
(generic_type name: [(type_name) (name)] @type)
(type_arguments (member name: (name) @type))
(measured_type type: [(type_name) (name)] @type)
(measured_type frame: (_) @type)
(state_type type: [(type_name) (name)] @type)
(type_declaration name: (type_name) @type)
(type_parameter name: (type_name) @type)
(function_declaration owner: (type_name) @type)
(reactor_declaration name: (type_name) @type)
(port_reference reactor: (type_name) @type)
(record_value name: (type_name) @type)
(record_pattern name: (type_name) @type)
(unit (_) @type)
(unit_declaration name: (name) @type)
(frame_declaration name: (name) @type)

(choice_case name: (type_name) @constructor)
(case_value name: (type_name) @constructor)
(case_pattern name: (type_name) @constructor)
(layout_state name: (type_name) @constructor)
(state_type state: (type_name) @constructor)

; Functions

(function_declaration name: (name) @function)
(c_function name: (name) @function)
(layout_field checksum: (name) @function)
(generator_call generator: (name) @function.call)
(generator_call generator: (member name: (name) @function.call))
(call function: (member name: (name) @function.call))

((call function: (name) @function.call)
  (#not-any-of? @function.call
    "wrap" "clamp" "bits" "map" "each" "keep" "find" "any" "all" "count" "sum" "min" "max" "zip"
    "enumerate" "validate" "declassify" "send" "transform" "fields" "length" "reduce"))

((call function: (name) @function.builtin)
  (#any-of? @function.builtin
    "wrap" "clamp" "bits" "map" "each" "keep" "find" "any" "all" "count" "sum" "min" "max" "zip"
    "enumerate" "validate" "declassify" "send" "transform" "fields" "length" "reduce"))

; Fields

(record_field name: (name) @property)
(layout_field name: (name) @property)
(layout_field length: (name) @property)
(layout_field first: (name) @property)
(journal_field name: (name) @property)
(old_field name: (name) @property)
(field_value name: (name) @property)
(field_access field: (name) @property)
(record_pattern (bound_name (name) @property))

; Parameters and values

(parameter name: (name) @variable.parameter)
(type_parameter name: (name) @variable.parameter)

(value_declaration name: (name) @variable)
(placement_declaration name: (name) @variable)
(owns_declaration name: (name) @variable)
(state_declaration name: (name) @variable)
(port_declaration name: (name) @variable)
(port_reference port: (name) @variable)
(input_trigger port: (name) @variable)
(transfer_trigger token: (name) @variable)
(check_variable name: (name) @variable)
(local_declaration name: (name) @variable)
(reserve_declaration name: (name) @variable)
(journal region: (name) @variable)
(layout_field after: (name) @variable)
(layout_field factor: (name) @variable)
(layout_field factor: (member name: (name) @variable))
(layout_field offset: (name) @variable)
(layout_field offset: (member name: (name) @variable))
(reduction name: (name) @variable)
(assignment place: (name) @variable)
(field_access value: (name) @variable)
(field_access value: (member name: (name) @variable))
(index value: (name) @variable)
(index value: (member name: (name) @variable))
(reference place: (name) @variable)
(reference place: (member name: (name) @variable))
(wait_expression limit: (name) @variable)
(wait_expression limit: (member name: (name) @variable))
(held_value (name) @variable)
(held_value (member name: (name) @variable))
(expression/name) @variable
; The flags behind after are names under these two with no expression around them.
(binary_expression left: (name) @variable)
(binary_expression right: (name) @variable)
(not_expression value: (name) @variable)
(claim argument: (name) @variable)
(expression/member name: (name) @variable)
(text_value (name) @variable)
(splice (name) @variable)

(tuple_pattern (bound_name (name) @variable))
(array_pattern (bound_name (name) @variable))
(rest (bound_name (name) @variable))
(case_pattern value: (bound_name (name) @variable))
(row pattern: (bound_name (name) @variable))
(for_expression pattern: (bound_name (name) @variable))
(input_trigger value: (bound_name (name) @variable))
(transfer_trigger value: (bound_name (name) @variable))
(patterns (bound_name (name) @variable.parameter))

(interrupt_trigger line: (name) @constant)
(interrupt_declaration line: (name) @constant)
(claim line: (name) @constant)
(claim edge: (name) @constant.builtin)

(reserve_declaration register: (name) @variable.builtin)
(assembly_block register: (name) @variable.builtin)

; Claims

(claim_name) @attribute

; Assembly

(assembly_line instruction: (assembly_word) @function.builtin)
(assembly_line !instruction (assembly_word) @variable)
(assembly_line instruction: (_) (assembly_word) @variable)
(assembly_number) @number

; Literals

(integer) @number
["0"] @number
(decimal) @number
(quantity) @number
(boolean) @constant.builtin
(none) @constant.builtin
(text) @string
(escape_sequence) @string.escape
(documentation "\"\"\"" @comment.documentation)
(documentation_text) @comment.documentation

; Words

(mode) @keyword.modifier
(start_trigger) @keyword
(return_expression "ret" @keyword.return)

[
  "after" "and" "as" "asm" "at" "bit" "byte" "c" "check" "checksum" "choice" "collect"
  "connect" "cycles" "every" "extern" "for" "frame" "from" "full" "ghost" "half" "if" "in"
  "input" "interrupt" "journal" "layout" "length" "migrate" "module" "not" "of" "old" "on" "or"
  "output" "owns" "per" "quote" "reactor" "record" "reduce" "ref" "reserve" "states" "touches"
  "type" "unit" "use" "var" "version" "wait" "when" "width" "within"
] @keyword

(qualified_type qualifier: _ @keyword.modifier)
(transfer_trigger "dma" @keyword)
(byte_order) @keyword.modifier
(access) @keyword.modifier

(documentation ["@module" "@type" "@function" "@doc"] @keyword.directive)

; Marks

["?" "!" "$" "~"] @punctuation.special
["(" ")" "[" "]" "{" "}" "<" ">"] @punctuation.bracket
["," ":" ";" "." "::"] @punctuation.delimiter
["=" "->" ".." "^" "-"] @operator
(operator) @operator
(wildcard) @variable.builtin
(dropped_result "_" @variable.builtin)
