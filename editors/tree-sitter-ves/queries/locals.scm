(module_body) @local.scope
(function_declaration) @local.scope
(c_function) @local.scope
(type_declaration) @local.scope
(reactor_body) @local.scope
(reaction) @local.scope
(block) @local.scope
(row) @local.scope
(for_expression) @local.scope
(anonymous_function) @local.scope
(check_declaration) @local.scope

(parameter name: (name) @local.definition)
(type_parameter name: [(name) (type_name)] @local.definition)
(check_variable name: (name) @local.definition)
(value_declaration name: (name) @local.definition)
(placement_declaration name: (name) @local.definition)
(owns_declaration name: (name) @local.definition)
(state_declaration name: (name) @local.definition)
(port_declaration name: (name) @local.definition)
(reserve_declaration name: (name) @local.definition)
(local_declaration name: (name) @local.definition)
(assignment place: (name) @local.definition)
(reduction name: (name) @local.definition)
(bound_name (name) @local.definition)

(name) @local.reference
(type_name) @local.reference
