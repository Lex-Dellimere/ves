/// <reference types="tree-sitter-cli/dsl" />
// The grammar of Ves, as docs/reference.md gives it and src/source reads it.

const words = require('./words.json');

const digits = /[0-9](_?[0-9])*/;
const decimal = seq(digits, '.', digits);
const power = /e-?[0-9](_?[0-9])*/;

// Types that are ordinary names where a value stands. fresh is a type there when a list follows.
// No call takes the type text, so text is a name there even as a whole argument.
const looseTypes = ['fresh', 'vector3', 'text'];
const firmTypes = words.types.filter(word => !looseTypes.includes(word));

const LEVEL = {
  or: 1,
  and: 2,
  not: 3,
  compare: 4,
  range: 5,
  sum: 6,
  product: 7,
  bitwise: 8,
  cast: 9,
  negation: 10,
};

const documentationRules = {
  '@module': '_module_documentation',
  '@type': '_type_documentation',
  '@function': '_function_documentation',
  '@doc': '_other_documentation',
};

const oneOrMore = rule => seq(rule, repeat(seq(',', rule)));
const list = rule => optional(seq(oneOrMore(rule), optional(',')));

const tuple = rule => seq(rule, repeat1(seq(',', rule)));

// The scanner gives _unopened where a line that needs a brace has none and its block follows.
const opening = $ => choice(alias($._block_open, '{'), seq($._lost_brace, $._unopened));

// Lines between braces. A line end stands before each line and before the closing brace.
const block = ($, line) => seq(
  opening($),
  repeat(seq('\n', line)),
  '\n',
  '}',
);

// The scanner gives _unclosed where a block that was never closed must end.
const body = ($, rule) => seq(rule, optional($._unclosed));

const operation = ($, level, operator, right) => prec.left(level, seq(
  field('left', $.expression),
  field('operator', operator),
  field('right', right),
));

// The scanner refuses operators that may not stand beside each other without parentheses.
const operations = ($, right) => choice(
  operation($, LEVEL.or, 'or', right),
  operation($, LEVEL.and, 'and', right),
  operation($, LEVEL.compare, alias($._compare_operator, $.operator), right),
  operation($, LEVEL.sum, alias($._sum_operator, $.operator), right),
  operation($, LEVEL.product, alias($._product_operator, $.operator), right),
  operation($, LEVEL.bitwise, alias($._bitwise_operator, $.operator), right),
);

const rangeTo = ($, high) => prec.left(LEVEL.range, seq(
  field('low', $.expression),
  alias($._range_operator, '..'),
  field('high', high),
));

const without = value => prec(LEVEL.not, seq('not', field('value', value)));

const minus = value => prec(LEVEL.negation, seq('-', field('value', value)));

const measured = ($, base, frame) => choice(
  seq(
    field('type', base),
    'of',
    field('unit', $.unit),
    optional(seq('in', field('frame', $._measure))),
  ),
  seq(field('type', base), 'in', field('frame', frame)),
);

const generic = ($, name) => seq(field('name', name), field('arguments', $.type_arguments));

const scoped = $ => seq(
  repeat1(seq(field('scope', $.type_name), '::')),
  field('name', $._name),
);

const stated = ($, base) => seq(field('type', base), 'in', field('state', $.type_name));

const documentation = ($, tag) => optional(seq(
  field('documentation', alias($[documentationRules[tag]], $.documentation)),
  '\n',
));

module.exports = grammar({
  name: 'ves',

  word: $ => $.name,

  externals: $ => [
    '\n',
    $._unclosed,
    $._unopened,
    $._block_open,
    $._record_open,
    $._quote_open,
    $._assembly_open,
    $._type_list_open,
    $._type_list_close,
    '(',
    ')',
    '[',
    ']',
    '}',
    $._binding_start,
    $._binding_round_open,
    $._binding_square_open,
    $._function_open,
    $._text_part,
    $._value_open,
    $._value_close,
    $.documentation_text,
    $._splice_mark,
    $._quoted_splice_mark,
    $._continued_line,
    $._recovering,
    $._sum_operator,
    $._product_operator,
    $._compare_operator,
    $._bitwise_operator,
    $._range_operator,
    $._mixed_operator,
    ...words.reserved,
  ],

  extras: $ => [/\s/, $._continued_line],

  supertypes: $ => [$.declaration, $.expression, $.pattern, $.type],

  // Inside quote { } a line may be a function of a type or a call of one.
  conflicts: $ => [
    [$.function_declaration, $.member, $.case_value, $.record_value],
  ],

  inline: $ => [$._name, $._local_name, $._item_name, $._loose_name, $._measure],

  rules: {
    source_file: $ => seq(
      repeat(seq('\n', $.declaration)),
      optional(seq(
        '\n',
        $.module_declaration,
        repeat(seq('\n', $.declaration)),
      )),
      optional('\n'),
    ),

    _lost_brace: $ => alias($._block_open, '{'),

    // Names

    name: _ => /[a-z][A-Za-z0-9_]*/,

    type_name: _ => /[A-Z]([A-Za-z]|[0-9]+(_[0-9]+)*)*/,

    _name: $ => choice($.name, alias($._quoted_splice, $.splice)),

    _item_name: $ => choice(
      $._name,
      alias('unit', $.name),
      alias('frame', $.name),
    ),

    _local_name: $ => choice(
      $._name,
      alias($.basic_type, $.name),
      $._loose_name,
    ),

    _loose_name: $ => choice(...[...looseTypes, 'old'].map(word => alias(word, $.name))),

    // A declared unit or frame, or a capital name that stands for one.
    _measure: $ => choice($.name, $.type_name),

    module_path: $ => seq($.type_name, repeat(seq('::', $.type_name))),

    // Declarations

    declaration: $ => choice(
      $.use_declaration,
      $.value_declaration,
      $.placement_declaration,
      $.type_declaration,
      $.function_declaration,
      $.reactor_declaration,
      $.interrupt_declaration,
      $.connect_declaration,
      $.extern_declaration,
      $.reserve_declaration,
      $.unit_declaration,
      $.frame_declaration,
      $.check_declaration,
      $.generator_call,
      alias($.item_binding, $.pattern_binding),
    ),

    module_declaration: $ => seq(
      documentation($, '@module'),
      'module',
      field('name', $.module_path),
      body($, field('body', $.module_body)),
    ),

    module_body: $ => block($, $.declaration),

    use_declaration: $ => seq(
      documentation($, '@doc'),
      'use',
      field('module', $.module_path),
    ),

    value_declaration: $ => seq(
      documentation($, '@doc'),
      optional('var'),
      field('name', $._item_name),
      ':',
      field('type', $.type),
      choice(
        seq('=', field('value', $._result), optional(field('claims', $.claims))),
        field('claims', $.claims),
      ),
    ),

    placement_declaration: $ => seq(
      documentation($, '@doc'),
      field('name', $._item_name),
      ':',
      field('type', $.type),
      'at',
      field('address', $.expression),
      optional(field('claims', $.claims)),
    ),

    type_declaration: $ => seq(
      documentation($, '@type'),
      'type',
      field('name', choice($.type_name, alias($._quoted_splice, $.splice))),
      optional(field('parameters', $.type_parameters)),
      ':',
      field('base', choice($.type, $.choice, $.record, $.layout, $.journal)),
      optional(field('rule', $.rule)),
      optional(field('claims', $.claims)),
    ),

    type_parameters: $ => seq(
      alias($._type_list_open, '<'),
      oneOrMore($.type_parameter),
      alias($._type_list_close, '>'),
    ),

    type_parameter: $ => choice(
      seq(
        field('name', $.type_name),
        optional(seq(':', field('meaning', choice('frame', 'unit')))),
      ),
      seq(field('name', $.name), ':', field('type', $.type)),
    ),

    function_declaration: $ => seq(
      documentation($, '@function'),
      optional(seq(field('owner', $.type_name), '::')),
      field('name', $._item_name),
      field('parameters', $.parameters),
      '=',
      field('result', $.type),
      optional(field('rule', $.rule)),
      optional(field('promise', $.promise)),
      choice(
        seq('->', field('body', $._result)),
        body($, field('body', $.block)),
      ),
      optional(field('claims', $.claims)),
    ),

    parameters: $ => seq('(', list($.parameter), ')'),

    parameter: $ => seq(
      optional(field('mode', $.mode)),
      field('name', $._name),
      ':',
      field('type', choice($.type, $.function_type)),
    ),

    mode: _ => choice('change', 'take', 'copy'),

    rule: $ => seq('?', $.expression),

    promise: $ => seq('!', $.expression),

    connect_declaration: $ => seq(
      documentation($, '@doc'),
      'connect',
      field('output', $.port_reference),
      '->',
      field('input', $.port_reference),
    ),

    port_reference: $ => seq(field('reactor', $.type_name), '.', field('port', $.name)),

    extern_declaration: $ => seq(
      documentation($, '@doc'),
      'extern',
      'c',
      field('library', $.text),
      body($, field('functions', $.c_function_list)),
    ),

    c_function_list: $ => block($, $.c_function),

    c_function: $ => seq(
      field('name', $.name),
      field('parameters', $.parameters),
      '=',
      field('result', $.type),
      field('claims', $.claims),
    ),

    reserve_declaration: $ => seq(
      documentation($, '@doc'),
      'reserve',
      field('register', $.name),
      optional(seq('as', field('name', $.name), ':', field('type', $.type))),
    ),

    unit_declaration: $ => seq(documentation($, '@doc'), 'unit', field('name', $.name)),

    frame_declaration: $ => seq(documentation($, '@doc'), 'frame', field('name', $.name)),

    check_declaration: $ => seq(
      documentation($, '@doc'),
      'check',
      choice(
        field('fact', $.expression),
        seq(
          'for',
          'every',
          oneOrMore($.check_variable),
          alias($._record_open, '{'),
          field('fact', $.expression),
          '}',
        ),
      ),
    ),

    check_variable: $ => seq(field('name', $.name), ':', field('type', $.type)),

    generator_call: $ => seq(
      documentation($, '@doc'),
      alias($._splice_mark, '~'),
      field('generator', choice($.name, $.member)),
      field('arguments', $.arguments),
    ),

    // Documentation

    _module_documentation: $ => seq('@module', $._documentation_body),
    _type_documentation: $ => seq('@type', $._documentation_body),
    _function_documentation: $ => seq('@function', $._documentation_body),
    _other_documentation: $ => seq('@doc', $._documentation_body),

    _documentation_body: $ => seq(
      optional('\n'),
      '"""',
      optional($.documentation_text),
      '"""',
    ),

    // Claims

    claims: $ => seq('$', body($, $._claim_list)),

    _claim_list: $ => block($, $.claim),

    claim: $ => choice(
      seq(
        field('name', alias(choice($.name, 'input', 'output'), $.claim_name)),
        optional(seq(
          field('argument', $.expression),
          repeat(choice(
            seq(',', field('argument', $.expression)),
            field('argument', $._loose_argument),
          )),
          optional(','),
        )),
      ),
      seq(
        field('name', alias('interrupt', $.claim_name)),
        field('line', $.name),
        field('edge', $.name),
      ),
    ),

    // The parser lets the comma between two arguments go, and ves fmt writes it.
    _loose_argument: $ => choice($.name, $.integer, $.quantity),

    // What a type is built on

    choice: $ => seq(
      'choice',
      optional(field('rule', $.rule)),
      '->',
      field('type', $.type),
      body($, field('cases', $.case_list)),
    ),

    case_list: $ => block($, $.choice_case),

    choice_case: $ => seq(
      field('name', $.type_name),
      optional(choice(
        seq('=', field('tag', $.expression)),
        seq(':', field('type', $.type), optional(field('rule', $.rule))),
        field('rule', $.rule),
      )),
    ),

    record: $ => seq(
      'record',
      choice(
        body($, field('fields', alias($._record_fields, $.field_list))),
        seq(
          'of',
          field('type', $.type),
          body($, field('fields', alias($._shared_fields, $.field_list))),
        ),
      ),
    ),

    _record_fields: $ => block($, $.record_field),

    // A field with no type of its own takes the one behind of.
    _shared_fields: $ => block($, choice(
      $.record_field,
      alias($._bare_field, $.record_field),
    )),

    record_field: $ => seq(
      documentation($, '@doc'),
      field('name', $._name),
      ':',
      field('type', $.type),
      optional(field('rule', $.rule)),
    ),

    _bare_field: $ => seq(
      documentation($, '@doc'),
      field('name', $._name),
      optional(field('rule', $.rule)),
    ),

    layout: $ => seq(
      'layout',
      body($, field('fields', alias($._layout_fields, $.field_list))),
      optional(seq('states', body($, field('states', $.state_list)))),
    ),

    _layout_fields: $ => block($, $.layout_field),

    layout_field: $ => seq(
      documentation($, '@doc'),
      field('name', $._name),
      ':',
      field('type', $.type),
      optional(field('order', $.byte_order)),
      optional(field('position', $.position)),
      repeat(field('access', $.access)),
      optional(seq('after', field('after', $._flags))),
      optional(seq(
        'checksum',
        field('checksum', $.name),
        optional(seq('from', field('first', $.name))),
      )),
      optional($._counted),
    ),

    // The number of items, times a factor, plus and minus what else the field counts.
    _counted: $ => seq(
      'length',
      field('length', $.name),
      optional(seq(alias($._product_operator, $.operator), field('factor', $._operand))),
      optional(seq(alias($._sum_operator, $.operator), field('offset', $._operand))),
      optional(seq(alias($._sum_operator, $.operator), field('offset', $._operand))),
    ),

    _operand: $ => choice($._part, $.negation, $.reference),

    byte_order: _ => choice('big', 'little'),

    position: $ => seq(
      'at',
      choice('byte', 'bit'),
      field('start', $.expression),
      optional(seq('width', field('width', $.expression))),
    ),

    // A flag that a 0 clears says acknowledge 0.
    access: _ => choice('read', 'write', seq('acknowledge', optional('0')), 'consume'),

    // A field may wait on any one of several flags.
    _flags: $ => choice($._flag, alias($._either_flag, $.binary_expression)),

    _either_flag: $ => prec.left(seq(
      field('left', $._flags),
      field('operator', 'or'),
      field('right', $._flag),
    )),

    _flag: $ => choice($._flag_path, alias($._not_flag, $.not_expression)),

    _not_flag: $ => seq('not', field('value', $._flag_path)),

    _flag_path: $ => choice($.name, alias($._flag_field, $.field_access)),

    _flag_field: $ => seq(field('value', $._flag_path), '.', field('field', $.name)),

    state_list: $ => block($, $.layout_state),

    layout_state: $ => seq(field('name', $.type_name), field('rule', $.rule)),

    journal: $ => seq(
      'journal',
      'in',
      field('region', $.name),
      'version',
      field('version', $.integer),
      body($, field('fields', alias($._journal_fields, $.field_list))),
    ),

    _journal_fields: $ => block($, choice($.journal_field, $.migration)),

    journal_field: $ => seq(
      field('name', choice($.name, alias('migrate', $.name))),
      ':',
      field('type', $.type),
      '=',
      field('default', $.expression),
    ),

    migration: $ => seq(
      'migrate',
      'from',
      field('version', $.integer),
      body($, field('body', alias($._migration_body, $.block))),
    ),

    _migration_body: $ => block($, choice($.old_field, $._statement)),

    old_field: $ => seq('old', field('name', $.name), ':', field('type', $.type)),

    // Reactors

    reactor_declaration: $ => seq(
      documentation($, '@doc'),
      'reactor',
      field('name', $.type_name),
      body($, field('body', $.reactor_body)),
    ),

    reactor_body: $ => block($, choice(
      $.owns_declaration,
      $.state_declaration,
      $.port_declaration,
      $.state_rule,
      $.reaction,
    )),

    owns_declaration: $ => seq(
      documentation($, '@doc'),
      'owns',
      field('name', $.name),
      ':',
      field('type', $.type),
      '=',
      field('value', $._result),
    ),

    state_declaration: $ => seq(
      documentation($, '@doc'),
      optional('ghost'),
      'var',
      field('name', $.name),
      ':',
      field('type', $.type),
      optional(seq('=', field('value', $._result))),
    ),

    port_declaration: $ => seq(
      documentation($, '@doc'),
      field('direction', choice('input', 'output')),
      field('name', $.name),
      ':',
      field('type', $.type),
    ),

    state_rule: $ => seq(documentation($, '@doc'), field('rule', $.rule)),

    reaction: $ => seq(
      documentation($, '@doc'),
      'on',
      field('trigger', choice(
        $.start_trigger,
        $.timer_trigger,
        $.interrupt_trigger,
        $.input_trigger,
        $.transfer_trigger,
      )),
      body($, field('body', $.block)),
      optional(field('claims', $.claims)),
    ),

    start_trigger: _ => 'start',

    timer_trigger: $ => seq('every', field('period', $.quantity)),

    interrupt_trigger: $ => seq('interrupt', field('line', $.name)),

    input_trigger: $ => seq(
      'input',
      field('port', $.name),
      '(',
      field('value', $.pattern),
      ')',
    ),

    transfer_trigger: $ => seq(
      'dma',
      choice('half', 'full'),
      field('token', $.name),
      '(',
      // _ drops the half.
      field('value', choice($.bound_name, $.wildcard)),
      ')',
    ),

    interrupt_declaration: $ => seq(
      documentation($, '@doc'),
      'interrupt',
      field('line', $.name),
      body($, field('body', alias($._interrupt_body, $.block))),
      optional(field('claims', $.claims)),
    ),

    _interrupt_body: $ => seq(
      opening($),
      repeat(seq('\n', choice(
        $.owns_declaration,
        alias($.output_declaration, $.port_declaration),
      ))),
      repeat(seq('\n', $._statement)),
      '\n',
      '}',
    ),

    output_declaration: $ => seq(
      field('direction', 'output'),
      field('name', $.name),
      ':',
      field('type', $.type),
    ),

    // Types

    type: $ => choice(
      $._simple_type,
      alias(choice('none', 'never', 'type', ...looseTypes), $.basic_type),
      alias($._quoted_splice, $.splice),
      $.array_type,
      $.view_type,
      $.tuple_type,
    ),

    _simple_type: $ => choice(
      $.basic_type,
      $._built_type,
      $.type_name,
      $.name,
      $.scoped_type,
      alias($._named_generic, $.generic_type),
      alias($._named_measured, $.measured_type),
      alias($._named_state, $.state_type),
    ),

    basic_type: _ => token(prec(1, choice(...firmTypes))),

    scoped_type: $ => seq(
      repeat1(seq(field('scope', $.type_name), '::')),
      field('name', $.type_name),
    ),

    _type_sum: $ => {
      const sum = (level, operator) => prec.left(level, seq(
        field('left', choice($.integer, $.name, alias($._type_sum, $.binary_expression))),
        field('operator', alias(operator, $.operator)),
        field('right', $.expression),
      ));
      return choice(sum(LEVEL.sum, $._sum_operator), sum(LEVEL.product, $._product_operator));
    },

    // Types that start with a basic type are values too, and those with a name are not.

    _basic_generic: $ => generic($, choice($.basic_type, alias('fresh', $.basic_type))),

    _named_generic: $ => generic($, choice($.name, $.type_name, $.scoped_type)),

    _basic_base: $ => choice($.basic_type, alias($._basic_generic, $.generic_type)),

    _named_base: $ => choice(
      $.name,
      $.type_name,
      $.scoped_type,
      alias($._named_generic, $.generic_type),
    ),

    // Basic types have no states, so a capital name behind in is a frame there.

    _basic_measured: $ => measured($, $._basic_base, $._measure),

    _named_measured: $ => choice(
      measured($, alias('vector3', $.basic_type), $._measure),
      measured($, $._named_base, $.name),
    ),

    _named_state: $ => stated($, $._named_base),

    type_arguments: $ => seq(
      alias($._type_list_open, '<'),
      oneOrMore(choice(
        $.integer,
        $.quantity,
        $.type,
        alias($._module_member, $.member),
        alias($._type_sum, $.binary_expression),
        alias($._quotient, $.unit),
      )),
      alias($._type_list_close, '>'),
    ),

    unit: $ => seq($._measure, repeat(seq('per', $._measure))),

    _quotient: $ => seq($._measure, repeat1(seq('per', $._measure))),

    array_type: $ => seq('[', field('item', $.type), ';', field('length', $.expression), ']'),

    view_type: $ => seq(
      '[',
      field('item', $.type),
      ';',
      '..',
      field('length', $.expression),
      ']',
    ),

    tuple_type: $ => seq('(', $._type_items, ')'),

    _type_items: $ => seq(tuple($.type), optional(',')),

    function_type: $ => seq(
      '(',
      optional(choice(seq($.type, optional(',')), $._type_items)),
      ')',
      '->',
      field('result', $.type),
    ),

    qualified_type: $ => seq(
      field('qualifier', choice('untrusted', 'secret', 'atomic', 'dma')),
      field('type', $.type),
    ),

    // Statements

    block: $ => block($, $._statement),

    _statement: $ => choice(
      $.local_declaration,
      alias($._typed_local, $.local_declaration),
      $._plain_statement,
    ),

    _plain_statement: $ => choice(
      $.pattern_binding,
      $.assignment,
      $.dropped_result,
      $.assembly_block,
      $._result,
    ),

    _typed_local: $ => seq(
      optional('var'),
      field('name', $._local_name),
      ':',
      field('type', $.type),
      '=',
      field('value', $._result),
    ),

    local_declaration: $ => seq(
      'var',
      field('name', $._local_name),
      '=',
      field('value', $._result),
    ),

    pattern_binding: $ => seq(
      choice(
        seq($._binding_start, field('pattern', choice($.case_pattern, $.record_pattern))),
        $._bracket_binding,
      ),
      '=',
      field('value', $._result),
    ),

    item_binding: $ => seq(
      documentation($, '@doc'),
      choice(
        seq($._binding_start, field('pattern', $.record_pattern)),
        $._bracket_binding,
      ),
      '=',
      field('value', $._result),
    ),

    _bracket_binding: $ => field('pattern', choice(
      alias($._bound_tuple, $.tuple_pattern),
      alias($._bound_array, $.array_pattern),
    )),

    _bound_tuple: $ => seq(alias($._binding_round_open, '('), tuple($.pattern), ')'),

    _bound_array: $ => seq(alias($._binding_square_open, '['), optional($._array_items), ']'),

    assignment: $ => seq(field('place', $._place), '=', field('value', $._result)),

    _place: $ => choice(
      $.name,
      alias($.basic_type, $.name),
      $._loose_name,
      alias($._quoted_splice, $.splice),
      $.field_access,
      $.index,
    ),

    dropped_result: $ => seq('_', '=', field('value', $._result)),

    assembly_block: $ => seq(
      'asm',
      'touches',
      oneOrMore(field('register', $.name)),
      body($, field('body', $.assembly_body)),
    ),

    assembly_body: $ => seq(
      alias($._assembly_open, '{'),
      repeat(seq('\n', $.assembly_line)),
      '\n',
      '}',
    ),

    assembly_line: $ => seq(
      choice(field('instruction', $.assembly_word), $._assembly_part),
      repeat($._assembly_part),
    ),

    _assembly_part: $ => choice(
      prec(-1, $.assembly_word),
      $.assembly_number,
      $.text,
      $._assembly_mark,
      seq('(', repeat($._assembly_part), ')'),
      seq('[', repeat($._assembly_part), ']'),
      seq(alias($._record_open, '{'), repeat($._assembly_part), '}'),
    ),

    assembly_word: _ => /[A-Za-z_.][A-Za-z0-9_.]*(::[A-Za-z_][A-Za-z0-9_]*)*/,

    assembly_number: _ => /[0-9][A-Za-z0-9_]*(\.[0-9]+)?/,

    _assembly_mark: _ => /[^\sA-Za-z0-9_.()\[\]{}"]/,

    // Expressions

    expression: $ => choice(
      $.binary_expression,
      $.not_expression,
      $.range,
      $.cast,
      $.negation,
      $.reference,
      $._part,
    ),

    _result: $ => choice($.expression, $._leaving),

    // ret takes all that follows it as its value, so nothing stands behind it.
    _leaving: $ => choice(
      $.return_expression,
      alias($._leaving_binary, $.binary_expression),
      alias($._leaving_not, $.not_expression),
      alias($._leaving_negation, $.negation),
      alias($._leaving_range, $.range),
    ),

    return_expression: $ => seq('ret', optional(field('value', $._result))),

    _leaving_binary: $ => operations($, $._leaving),

    _leaving_not: $ => without($._leaving),

    _leaving_negation: $ => minus($._leaving),

    _leaving_range: $ => rangeTo($, $._leaving),

    binary_expression: $ => operations($, $.expression),

    not_expression: $ => without($.expression),

    range: $ => rangeTo($, $.expression),

    cast: $ => prec(LEVEL.cast, seq(field('value', $.expression), 'as', field('type', $.type))),

    negation: $ => minus($.expression),

    reference: $ => prec(LEVEL.negation, seq('ref', field('place', $._part))),

    _part: $ => choice($.field_access, $.index, $._primary),

    field_access: $ => seq(field('value', $._part), '.', field('field', $._name)),

    index: $ => seq(field('value', $._part), '[', field('index', $._result), ']'),

    _primary: $ => choice(
      $._literal,
      $.none,
      $.name,
      $._loose_name,
      $.member,
      $.call,
      $.case_value,
      $.record_value,
      $.group,
      $.tuple,
      $.array,
      $.when_expression,
      $.for_expression,
      $.wait_expression,
      $.quote_expression,
      $.splice,
      alias($._quoted_splice, $.splice),
      // The word of a type is a type only as a whole argument.
      alias($.basic_type, $.name),
      $._built_type,
    ),

    _built_type: $ => choice(
      alias($._basic_generic, $.generic_type),
      alias($._basic_measured, $.measured_type),
      $.qualified_type,
    ),

    group: $ => seq('(', $._result, ')'),

    tuple: $ => seq('(', tuple($._result), optional(','), ')'),

    array: $ => seq('[', list($._result), ']'),

    member: $ => choice(
      scoped($),
      seq(field('scope', $.basic_type), '::', field('name', $._name)),
    ),

    // The word of a type can't stand in front of :: here, as it can in a member.
    _module_member: $ => scoped($),

    call: $ => seq(
      field('function', choice(
        $.name,
        alias($.basic_type, $.name),
        $._loose_name,
        $.member,
        alias($._quoted_splice, $.splice),
      )),
      field('arguments', $.arguments),
    ),

    arguments: $ => seq(
      '(',
      list(choice($._result, $.anonymous_function, $._argument_type)),
      ')',
    ),

    // The types that are no expression by themselves.
    _argument_type: $ => choice(
      prec(1, $.basic_type),
      alias($._argument_array, $.array_type),
      alias($._named_generic, $.generic_type),
      alias($._named_state, $.state_type),
    ),

    _argument_array: $ => seq(
      '[',
      field('item', choice($._simple_type, alias($._argument_array, $.array_type))),
      ';',
      field('length', $.expression),
      ']',
    ),

    anonymous_function: $ => seq(
      field('parameters', alias($._function_patterns, $.patterns)),
      '->',
      field('body', $._result),
    ),

    _function_patterns: $ => seq(alias($._function_open, '('), list($.pattern), ')'),

    case_value: $ => prec.right(seq(
      repeat(seq(field('scope', $.type_name), '::')),
      field('name', $.type_name),
      optional(seq('(', optional(field('value', $._result)), ')')),
    )),

    record_value: $ => seq(
      repeat(seq(field('scope', $.type_name), '::')),
      field('name', $.type_name),
      alias($._record_open, '{'),
      list($.field_value),
      '}',
    ),

    field_value: $ => seq(field('name', $._name), '=', field('value', $._result)),

    when_expression: $ => seq(
      'when',
      field('subject', $._result),
      body($, field('rows', $.row_list)),
    ),

    row_list: $ => block($, $.row),

    row: $ => seq(
      field('pattern', $.pattern),
      optional(field('guard', $.guard)),
      '->',
      choice(
        field('result', choice($._result, $.assignment)),
        body($, field('result', $.block)),
      ),
    ),

    guard: $ => seq('if', $.expression),

    for_expression: $ => seq(
      'for',
      field('pattern', $.pattern),
      'in',
      field('list', $._result),
      optional(seq(',', choice(field('total', $.reduction), 'collect'))),
      body($, field('body', $.block)),
    ),

    reduction: $ => seq(
      'reduce',
      field('name', $.name),
      ':',
      field('type', $.type),
      '=',
      field('value', $._result),
    ),

    wait_expression: $ => seq(
      'wait',
      field('condition', $._result),
      'within',
      field('limit', $.expression),
      'cycles',
    ),

    quote_expression: $ => seq('quote', body($, field('body', $.quoted_code))),

    quoted_code: $ => seq(
      alias($._quote_open, '{'),
      repeat(seq('\n', $._quoted_entry)),
      '\n',
      '}',
    ),

    _quoted_entry: $ => choice(
      $.value_declaration,
      $.placement_declaration,
      $.type_declaration,
      $.function_declaration,
      $.reactor_declaration,
      $.interrupt_declaration,
      $.connect_declaration,
      $.local_declaration,
      $._plain_statement,
    ),

    splice: $ => seq(alias($._splice_mark, '~'), $._spliced),

    _quoted_splice: $ => seq(alias($._quoted_splice_mark, '~'), $._spliced),

    _spliced: $ => choice($.name, $.group),

    // Patterns

    pattern: $ => choice(
      $._literal,
      alias($._negative_literal, $.negation),
      $.range_pattern,
      $.wildcard,
      $.bound_name,
      $.held_value,
      $.case_pattern,
      $.record_pattern,
      $.tuple_pattern,
      $.array_pattern,
    ),

    _negative_literal: $ => seq('-', field('value', $._literal)),

    _end: $ => choice($._literal, alias($._negative_literal, $.negation)),

    range_pattern: $ => seq(field('low', $._end), '..', field('high', $._end)),

    wildcard: _ => '_',

    bound_name: $ => $._name,

    held_value: $ => seq('^', choice($.name, $.member)),

    case_pattern: $ => seq(
      repeat(seq(field('scope', $.type_name), '::')),
      field('name', $.type_name),
      optional(seq('(', field('value', $.pattern), ')')),
    ),

    record_pattern: $ => seq(
      repeat(seq(field('scope', $.type_name), '::')),
      field('name', $.type_name),
      alias($._record_open, '{'),
      oneOrMore($.bound_name),
      '}',
    ),

    tuple_pattern: $ => seq('(', tuple($.pattern), ')'),

    array_pattern: $ => seq('[', optional($._array_items), ']'),

    _array_items: $ => {
      const fromRest = seq($.rest, repeat(seq(',', $.pattern)));
      return choice(
        seq(oneOrMore($.pattern), optional(seq(',', fromRest)), optional(',')),
        seq(fromRest, optional(',')),
      );
    },

    rest: $ => seq('..', optional($.bound_name)),

    // Literals

    _literal: $ => choice($.integer, $.decimal, $.quantity, $.text, $.boolean),

    integer: _ => token(choice(digits, /0x[0-9A-Fa-f](_?[0-9A-Fa-f])*/)),

    decimal: _ => token(choice(seq(decimal, optional(power)), seq(digits, power))),

    quantity: _ => token(seq(choice(digits, decimal), choice(...words.suffixes))),

    boolean: _ => choice('true', 'false'),

    none: _ => 'none',

    text: $ => seq(
      '"',
      repeat(choice(
        $._text_part,
        $.escape_sequence,
        $.text_value,
        alias($._text_splice, $.splice),
      )),
      '"',
    ),

    escape_sequence: _ => token.immediate(/\\./),

    text_value: $ => seq(
      alias($._value_open, '{'),
      $._text_path,
      alias($._value_close, '}'),
    ),

    _text_path: $ => choice(
      $._name,
      alias($._module_member, $.member),
      alias($._text_field, $.field_access),
    ),

    _text_field: $ => seq(field('value', $._text_path), '.', field('field', $._name)),

    _text_splice: $ => seq(alias($._quoted_splice_mark, '~'), $.name),
  },
});
