(function_declaration) @function.outer
(function_declaration body: (_) @function.inner)
(reaction) @function.outer
(reaction body: (_) @function.inner)
(interrupt_declaration) @function.outer
(interrupt_declaration body: (_) @function.inner)
(anonymous_function) @function.outer
(anonymous_function body: (_) @function.inner)

(module_declaration) @class.outer
(module_declaration body: (_) @class.inner)
(reactor_declaration) @class.outer
(reactor_declaration body: (_) @class.inner)
(type_declaration) @class.outer
(type_declaration base: (_) @class.inner)

(when_expression) @conditional.outer
(when_expression rows: (_) @conditional.inner)
(row) @block.outer
(row result: (_) @block.inner)

(for_expression) @loop.outer
(for_expression body: (_) @loop.inner)

(call) @call.outer
(call arguments: (_) @call.inner)

(parameters (parameter) @parameter.outer)
(parameters (parameter) @parameter.inner)
(arguments (_) @parameter.outer)
(arguments (_) @parameter.inner)

(assignment) @assignment.outer
(assignment place: (_) @assignment.lhs)
(assignment value: (_) @assignment.rhs)
(local_declaration) @assignment.outer
(local_declaration name: (_) @assignment.lhs)
(local_declaration value: (_) @assignment.rhs)

(return_expression) @return.outer
(return_expression value: (_) @return.inner)

(documentation) @comment.outer
(documentation_text) @comment.inner

(claims) @attribute.outer
(claim) @attribute.inner

[(integer) (decimal) (quantity)] @number.inner
