(module_declaration
  documentation: (documentation (documentation_text) @doc)?
  name: (module_path) @name) @definition.module

(type_declaration
  documentation: (documentation (documentation_text) @doc)?
  name: (type_name) @name) @definition.type

(reactor_declaration
  documentation: (documentation (documentation_text) @doc)?
  name: (type_name) @name) @definition.class

(function_declaration
  documentation: (documentation (documentation_text) @doc)?
  name: (name) @name) @definition.function

(c_function name: (name) @name) @definition.function

(value_declaration
  documentation: (documentation (documentation_text) @doc)?
  name: (name) @name) @definition.constant

(placement_declaration
  documentation: (documentation (documentation_text) @doc)?
  name: (name) @name) @definition.constant

(call function: (name) @name) @reference.call
(call function: (member name: (name) @name)) @reference.call
(generator_call generator: (name) @name) @reference.call

(type/type_name) @name @reference.type
(scoped_type name: (type_name) @name) @reference.type
(record_value name: (type_name) @name) @reference.type
