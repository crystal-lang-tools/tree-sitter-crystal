const
  const_start = /[\p{Uppercase_Letter}\p{Titlecase_Letter}]/u,
  ident_start = /[a-z_\u{00a0}-\u{10ffff}]/u,
  ident_part = /[0-9A-Za-z_\u{00a0}-\u{10ffff}]/u

// All the operators that can used as unquoted symbols or in dot calls.
// A few operators like '&&', '||', and '..' are not included here.
const operator_tokens = [
  '+',
  '-',
  '*',
  '/',
  '//',
  '%',
  '&',
  '|',
  '^',
  '**',
  '>>',
  '<<',
  '==',
  '!=',
  '<',
  '<=',
  '>',
  '>=',
  '<=>',
  '===',
  '[]',
  '[]?',
  '[]=',
  '!',
  '~',
  '!~',
  '=~',
  '&+',
  '&-',
  '&*',
  '&**',
]

// A constant assignment in an argument must end at the next comma.
function visibilityModifier($, constantAssignment) {
  return seq(
    field('visibility', choice($.private, $.protected)),
    choice($.call, $._declaration_argument, $.lib_def, constantAssignment),
  )
}

module.exports = grammar({
  name: 'crystal',

  externals: $ => [
    $._line_break,
    $._line_continuation,

    $._start_of_brace_block,
    $._start_of_hash_or_tuple,
    $._start_of_named_tuple,
    $._start_of_tuple_type,
    $._start_of_named_tuple_type,
    $._trailing_delimited_comma,

    $._start_of_index_operator,

    // To help the parser deal with a state like
    //   with foo yield yield
    // we insert an invisible token just before the first yield, which signals
    // the end of the "with" expression.
    $._end_of_with_expression,

    $.unary_plus,
    $.unary_minus,
    $._binary_additive,
    $._unary_wrapping_sign,

    $._pointer_star,
    $._unary_star,
    $._binary_multiplicative,
    $._unary_double_star,
    $._binary_double_star,

    $._block_ampersand,
    $.binary_ampersand,

    $._beginless_range_operator,

    $._regex_start,

    $._regular_if_keyword,
    $._modifier_if_keyword,

    $._regular_unless_keyword,
    $._modifier_unless_keyword,

    $._regular_rescue_keyword,
    $._modifier_rescue_keyword,

    $._regular_ensure_keyword,
    $._modifier_ensure_keyword,

    $._start_of_symbol,
    $.unquoted_symbol_content,

    // Represents the /\s:\s/ token that comes before param and return types.
    // The main reason for moving this token to the external scanner is a
    // workaround for https://github.com/tree-sitter/tree-sitter/issues/4091.
    // A literal like `/\s:\s/` or `' : '` in the grammar causes problems with
    // other leading whitespace.
    $._type_field_colon,
    $._method_return_colon,
    $._keyword_type_name,
    $._keyword_argument_name,
    $._keyword_external_name,
    $._named_argument_colon,
    $._start_of_pseudo_call_arguments,

    $._string_literal_start,
    $._delimited_string_contents,
    $._macro_string_contents,
    $._string_literal_end,
    $._nested_macro_string_start,
    $._macro_interpolation_start,
    $._macro_interpolation_end,
    $._macro_interpolation_eval_start,
    $._macro_interpolation_eval_end,

    $._command_literal_start,
    $._command_literal_end,

    $._string_percent_literal_start,
    $._continued_percent_string_start,
    $._continued_string_start,
    $._command_percent_literal_start,
    $._string_array_percent_literal_start,
    $._symbol_array_percent_literal_start,
    $._percent_literal_end,
    $._delimited_array_element_start,
    $._delimited_array_element_end,

    $.heredoc_start,
    $._heredoc_body_start,
    $.heredoc_content,
    $.heredoc_end,

    $.regex_modifier,

    // signal to reset the macro state
    $._macro_start,
    // The same after a macro's parameters, consuming the separator Crystal drops there
    $._macro_start_after_params,
    $._macro_whitespace_trim,

    // Special versions of the `{%` token that look ahead for the next keyword.
    // These are required so the grammar can distingush between `{% else %}` and
    // `{% end %}` while keeping `{%` as a separate token.
    $._macro_delimiter_end,
    $._macro_delimiter_else,
    $._macro_delimiter_elsif,

    $.macro_content,
    $.macro_content_nesting,

    // These symbols are never actually returned. They signal the current scope
    // to the scanner.
    $._start_of_parenless_args,
    $._end_of_range,
    $._start_of_macro_var_exps,

    // This symbol is not used in the grammar. It signals to the scanner when
    // error recovery mode is active.
    $._error_recovery,
  ],

  extras: $ => [
    /\s/,
    $._line_continuation,
    $.loc_pragma_push,
    $.loc_pragma_pop,
    $.loc_pragma_location,
    $.comment,
    $.heredoc_body,
  ],

  word: $ => $.identifier,

  // Keep the next declaration visible after an unfinished parameter list.
  // Keywords are still legal as external parameter names.
  reserved: {
    global: $ => [],
    parameter: $ => ['def', 'end'],
  },

  inline: $ => [
    $._argument,
    $._statement,
    $._terminator,
    $._string_literal_content,
    $._type_field_separator,
  ],

  precedences: $ => [
    // Operator precedence, as defined by
    // https://crystal-lang.org/reference/1.4/syntax_and_semantics/operators.html#operator-precedence
    [
      'index_operator',
      'dot_operator',
      'unary_operator',
      'exponential_operator',
      'multiplicative_operator',
      'additive_operator',
      'shift_operator',
      'binary_and_operator',
      'binary_or_operator',
      'equality_operator',
      'comparison_operator',
      'logical_and_operator',
      'logical_or_operator',
      'range_operator',
      'ternary_operator',
      'block_ampersand',
      'assignment_operator',
      'splat_operator',
      $.named_expr,
      'comma',
    ],

    // In `wrap private a().b`, visibility applies to the chained call.
    [
      $._expression,
      $._declaration_visibility_argument,
    ],

    // Operator precedence for the type grammar
    // Most type operators bind tighter than splat or proc types
    [
      'atomic_type',
      'union_type',
      'splat_type',
    ],
    [
      'atomic_type',
      'union_type',
      'proc_type',
    ],
    // Ensure most type parsing happens before $._type is upgraded to $._splattable_type
    [
      'atomic_type',
      'union_type',
      $._splattable_type,
    ],

    // Ensure `*a = b` parses as `(*a) = b`, when encountered as a standalone statement
    [
      $.lhs_splat,
      'assignment_operator',
    ],

    // Ensure `a b { 1 }` parses as `a(b { 1 })`
    [
      'brace_block_call',
      $._expression,
    ],

    // Ensure `a b do 1 end` parses as `a(b) do 1 end`
    [
      $._expression,
      'do_end_block_call',
    ],

    // Ensure `a b() { 1 }` parses as `a(b() { 1 })`
    [
      'brace_block_call',
      'no_block_call',
      'parenless_call',
    ],

    // Ensure `a b() do 1 end` parses as `a(b()) do 1 end`
    [
      'no_block_call',
      'do_end_block_call',
      'parenless_call',
    ],

    // Ensure `a b &c` parses as `a b(&c)`
    [
      'ampersand_block_call',
      $._expression,
    ],

    // Ensure `a b! &c` parses as `a b!(&c)`
    [
      'ampersand_block_call',
      'no_block_call',
      'parenless_call',
    ],

    // Ensure `[] of A | B` parses as `[] of (A | B)`
    [
      $.union_type,
      $.array,
    ],

    // Ensure `[ [] of Int32, Int32 -> String ]` resolves to ` [ [] of (Int32, Int32 -> String) ]`
    [
      $.proc_type,
      $.array,
    ],

    // Ensure `{} of K => A | B` parses as `{} of K => (A | B)`
    [
      $.union_type,
      $.hash,
    ],

    // Ensure `foo ? a : Int32` parses as `foo ? (a) : Int32` instead of a type declaration
    [
      $._expression,
      $.type_declaration,
    ],
    // In `cond ? render String : fallback`, the colon ends the then branch.
    [
      $._expression,
      $._constant_assignment_argument,
    ],
    // Ensure `fun foo() end` parses `()` as empty params instead of a nil body.
    [
      $.top_level_fun_def,
      $.empty_parens,
    ],

    // Ensure `a &.b.c` is parsed as `a(&.b.c)` instead of `a(&.b).c`
    [
      $.implicit_object_call_chainable,
      $.implicit_object_call_unchainable,
      'block_ampersand',
    ],

    // Ensure implicit object calls chain before the wrapper rule is applied
    [
      $.implicit_object_call_chainable,
      $._implicit_object_call,
    ],

  ],

  conflicts: $ => [
    [$.tuple, $.implicit_object_tuple],
    // When the parser is in this state:
    //   { {} of A => B,
    //                 ^
    // we need to consider both of these interpretations as legitimate:
    //   { {} of A => B, 77 }
    // and
    //   { {} of A => B, C -> D }
    // (which is equivalent to)
    //   { {} of A => Proc(B, C, D) }
    [
      $._bare_type, $.proc_type,
    ],

    // When the parser is in this state:
    //   -> : ( A ,
    //            ^
    // we need to consider each of these interpretations as legitimate:
    //   -> : ( A ,) -> do ... end
    //   -> : ( A , B -> ) do ... end
    //   -> : ( A , B ) -> do ... end
    [
      $._bare_type, $.proc_type, $._proc_type_params,
    ],

    // Determining when to end a proc type is very complex. For instance, when
    // the parser is in this state:
    //   def foo : Int32 -> (
    //                      ^
    // we need to consider both of these interpretations as legitimate:
    //   def foo : Int32 -> ( Int32 )
    //     Proc(Int32, Int32).new{7}
    //   end
    // and:
    //   def foo : Int32 -> ( "a"; Proc(Int32, Nil).new{}) end
    // The external scanner contains some logic to make this decision (see
    // `lookahead_start_of_type`) but some parsing decisions don't invoke the
    // scanner. The way tree-sitter resolves this conflict may not exactly
    // match the behavior of Crystal's parser, but hopefully it's good enough.
    [$._proc_type_tail],

    // When the parser is in this state:
    //   lib Foo
    //     fun bar
    //            ^
    // we need to consider both of these possibilities:
    //   lib Foo
    //     fun bar
    //     fun baz
    // and
    //   lib Foo
    //     fun bar
    //     (UInt32) : UInt32
    [$.fun_def],


    // A sequence like `foo ? a! : Int32` should parse as a conditional with `a!` as a call,
    // but a sequence like `a! : Int32` outside of a ternary is a type declaration.
    [
      $.call,
      $.type_declaration,
    ],
  ],

  rules: {
    expressions: $ => seq(
      optional($._statements),
    ),

    _macro_def_literal_content: $ => {
      const nesting_constructs = [
        /abstract\sclass/,
        /abstract\sstruct/,
        'annotation',
        'begin',
        'case',
        'class',
        'def',
        'do',
        'enum',
        'fun',
        'if',
        'lib',
        'macro',
        'module',
        'select',
        'struct',
        'union',
        'unless',
        'until',
        'while',
      ]

      return choice(
        alias($.macro_string, $.macro_content),
        alias($.macro_content_nesting, $.macro_content),
        seq(
          alias(choice(...nesting_constructs), $.macro_content),
          repeat($._macro_def_content),
          alias('end', $.macro_content),
        ),
      )
    },

    _macro_literal_content: $ => {
      return choice(
        alias($.macro_string, $.macro_content),
        $.macro_content,
      )
    },


    _terminator: $ => choice($._line_break, ';'),

    _statements: $ => choice(
      seq(
        repeat1(
          choice(
            seq($._statement, $._terminator),
            prec(-1, ';'),
          ),
        ),
        optional($._statement),
      ),
      $._statement,
    ),

    _lib_statements: $ => choice(
      seq(
        repeat1(
          choice(
            seq($._lib_statement, $._terminator),
            prec(-1, ';'),
          ),
        ),
        optional($._lib_statement),
      ),
      $._lib_statement,
    ),

    _enum_statements: $ => choice(
      seq(
        repeat1(
          choice(
            seq($._enum_statement, $._terminator),
            prec(-1, ';'),
          ),
        ),
        optional($._enum_statement),
      ),
      $._enum_statement,
    ),

    // A void value statement that may be used dynamically.
    // In other words, `c = [b if a]` isn't valid syntax, but `c = "#{b if a}"` is okay.
    _inline_statement: $ => choice(
      $.modifier_if,
      $.modifier_unless,
      $.modifier_rescue,
      $.modifier_ensure,
      $._control_transfer,
    ),

    _control_transfer: $ => choice(
      $.return,
      $.next,
      $.break,
    ),

    _statement: $ => choice(
      $._expression,
      $._inline_statement,
      $._non_inline_statement,
    ),

    _non_inline_statement: $ => choice(
      $.const_assign,
      alias($.multi_assign, $.assign),
      $.annotation,
      $.annotation_def,
      $.module_def,
      $.class_def,
      $.struct_def,
      $.enum_def,
      $.lib_def,
      $.alias,
      $.method_def,
      $.abstract_method_def,
      $.macro_def,
      alias($.top_level_fun_def, $.fun_def),
      $.visibility_modifier,
      $.require,
      $.include,
      $.extend,
    ),

    _lib_statement: $ => choice(
      $._macro_node,
      $.alias,
      $.fun_def,
      $.type_def,
      $.c_struct_def,
      $.union_def,
      $.enum_def,
      $.global_var,
      $.const_assign,
      $.annotation,
      $.visibility_modifier,
    ),

    _enum_statement: $ => choice(
      $._macro_node,
      $.constant,
      $.const_assign,
      $.method_def,
      $.macro_def,
      $.class_var,
      alias($.class_var_assign, $.assign),
      $.annotation,
      $.visibility_modifier,
    ),

    // Wrap multiple expressions/statements into a single node, if necessary
    parenthesized_expressions: $ => seq(
      '(', $._statements, ')',
    ),

    _expression: $ => choice(
      $._macro_node,

      // Literals
      $.nil,
      $.true,
      $.false,
      $.integer,
      $.float,
      $.char,
      $.array,
      $.hash,
      $.string,
      $.chained_string,
      alias($.string_percent_literal, $.string),
      alias($.string_array_percent_literal, $.array),
      alias($.operator_symbol, $.symbol),
      alias($.unquoted_symbol, $.symbol),
      alias($.quoted_symbol, $.symbol),
      alias($.symbol_array_percent_literal, $.array),
      $.heredoc_start,
      $.range,
      alias($.beginless_range, $.range),
      $.tuple,
      $.named_tuple,
      $.proc,
      $.method_proc,
      $.command,
      alias($.command_percent_literal, $.command),
      $.regex,

      // Groupings
      alias($.empty_parens, $.nil),
      alias($.parenthesized_expressions, $.expressions),
      $.begin,

      // Symbols
      $.self,
      $.constant,
      $.generic_instance_type,
      $.nilable_constant,
      $.pseudo_constant,
      $.special_variable,
      alias($.global_match_data_index, $.special_variable),
      $.identifier,
      $.instance_var,
      $.class_var,
      $.macro_var,
      $.type_declaration,

      // Control structures
      $.while,
      $.until,
      $.if,
      $.unless,
      $.conditional,
      $.case,
      alias($.exhaustive_case, $.case),
      $.select,

      // Methods
      $.call,

      alias($.additive_operator, $.call),
      alias($.unary_additive_operator, $.call),
      alias($.multiplicative_operator, $.call),
      alias($.exponential_operator, $.call),
      alias($.shift_operator, $.call),
      alias($.complement_operator, $.call),
      alias($.binary_and_operator, $.call),
      alias($.binary_or_operator, $.call),
      alias($.equality_operator, $.call),
      alias($.comparison_operator, $.call),
      alias($.index_operator, $.index_call),
      alias($.pseudo_call, $.call),
      $.index_call,
      $.array_like,
      $.hash_like,
      $.assign,
      alias($.uninitialized_assign, $.assign),
      alias($.operator_assign, $.op_assign),

      // Logical operators
      $.not,
      $.and,
      $.or,

      $.asm,

      // Keywords and special methods
      $.yield,
      $.typeof,
      $.pointerof,
      $.sizeof,
      $.instance_sizeof,
      $.alignof,
      $.instance_alignof,
      $.offsetof,
      // TODO
      // super
      // previous_def
      // uninitialized
    ),

    comment: $ => /#.*/,

    empty_parens: $ => seq('(', ')'),

    nil: $ => 'nil',

    true: $ => 'true',
    false: $ => 'false',

    integer: $ => {
      const binary_literal = seq('0b', repeat(/[01_]/))
      const octal_literal = seq('0o', repeat(/[0-7_]/))
      const hex_literal = seq('0x', repeat(/[0-9a-fA-F_]/))

      const decimal = seq(/[1-9]/, repeat(/[0-9_]/))
      const leading_zero_decimal = choice(
        '0',
        seq('0_', repeat(/[0-9_]/)),
      )

      const type_suffix = choice(
        'u8', 'u16', 'u32', 'u64', 'u128', 'i8', 'i16', 'i32', 'i64', 'i128',
      )

      const numeric_component = seq(
        choice(
          binary_literal,
          octal_literal,
          hex_literal,
          leading_zero_decimal,
          decimal,
        ),
        optional(type_suffix),
      )

      const sign = choice(alias($.unary_minus, '-'), alias($.unary_plus, '+'))

      return choice(
        seq(sign, token.immediate(numeric_component)),
        token(numeric_component),
      )
    },

    float: $ => {
      const digit_or_underscore = /[0-9_]/

      const leading_non_zero_value = seq(/[1-9]/, repeat(digit_or_underscore))
      const leading_zero_value = choice(
        '0',
        seq('0_', repeat(/[0-9_]/)),
      )
      const leading_number = choice(
        leading_non_zero_value,
        leading_zero_value,
      )

      const decimal_and_trailing_value = seq(/\.[0-9]/, repeat(digit_or_underscore))

      const exponent = seq(/[eE]/, optional(seq(optional(/[+-]/), repeat1(digit_or_underscore))))

      const float_suffix = choice('f32', 'f64')

      // A float must contain at least one of {decimal point, exponent, suffix}
      const numeric_component = choice(
        seq(leading_number, decimal_and_trailing_value, optional(exponent), optional(float_suffix)),
        seq(leading_number, optional(decimal_and_trailing_value), exponent, optional(float_suffix)),
        seq(leading_number, optional(decimal_and_trailing_value), optional(exponent), float_suffix),
      )

      const sign = choice(alias($.unary_minus, '-'), alias($.unary_plus, '+'))

      return choice(
        seq(sign, token.immediate(numeric_component)),
        token(numeric_component),
      )
    },

    char: $ => seq(
      '\'',
      choice(
        alias(token.immediate(prec(1, /[^\\']/)), $.literal_content),
        alias($.char_escape_sequence, $.escape_sequence),
      ),
      token.immediate('\''),
    ),

    char_escape_sequence: $ => {
      const char_unicode_escape = seq('u', choice(
        /[0-9a-fA-F]{4}/,
        /\{[0-9a-fA-F]{1,6}\}/,
      ))

      return token.immediate(seq('\\', choice(
        '0', '\\', '\'', 'a', 'b', 'e', 'f', 'n', 'r', 't', 'v', char_unicode_escape,
      )))
    },

    string: $ => choice(
      seq(
        alias($._string_literal_start, '"'),
        optional($._string_literal_content),
        alias($._string_literal_end, '"'),
      ),
      seq(
        alias($._nested_macro_string_start, '"'),
        optional($._macro_string_content),
        alias($._string_literal_end, '"'),
      ),
    ),

    _string_literal_content: $ => repeat1(choice(
      $._line_continuation,
      alias($._delimited_string_contents, $.literal_content),
      alias($.string_escape_sequence, $.escape_sequence),
      alias($.ignored_backslash, $.escape_sequence),
      $.interpolation,
    )),

    macro_string: $ => seq(
      alias($._string_literal_start, '"'),
      optional($._macro_string_content),
      alias($._string_literal_end, '"'),
    ),

    _macro_string_content: $ => repeat1(choice(
      $._line_continuation,
      alias($._macro_string_contents, $.literal_content),
      alias($.string_escape_sequence, $.escape_sequence),
      alias(token.immediate('\\#{'), $.escape_sequence),
      alias($.ignored_backslash, $.escape_sequence),
      alias($.macro_interpolation, $.interpolation),
      $._macro_node,
    )),

    // Represents multiple strings joined by line continuations. $._line_continuation is
    // not actually included here because it doesn't play with `extras`, see
    // https://github.com/tree-sitter/tree-sitter/issues/1950
    chained_string: $ => choice(
      seq($.string, repeat1(alias($._continued_string, $.string))),
      seq(
        alias($.string_percent_literal, $.string),
        repeat1(alias($._continued_percent_string, $.string)),
      ),
    ),

    _continued_string: $ => seq(
      alias($._continued_string_start, '"'),
      optional($._string_literal_content),
      alias($._string_literal_end, '"'),
    ),

    _continued_percent_string: $ => seq(
      alias($._continued_percent_string_start, '"'),
      optional($._string_percent_literal_content),
      alias($._percent_literal_end, '"'),
    ),

    ignored_backslash: $ => {
      return token.immediate(seq('\\',
        /[^\n\\"abefnrtuvx0-7]/,
      ))
    },

    string_escape_sequence: $ => {
      const octal_escape = /[0-7]{1,3}/
      const hex_escape = seq('x', /[0-9a-fA-F]{2}/)

      const long_unicode_character = /[0-9a-fA-F]{1,6}/
      const unicode_escape = seq('u', choice(
        /[0-9a-fA-F]{4}/,
        seq('{', long_unicode_character, repeat(seq(' ', long_unicode_character)), '}'),
      ))

      const single_character_escape = choice(
        '\\', '"', 'a', 'b', 'e', 'f', 'n', 'r', 't', 'v',
      )

      return token.immediate(seq('\\', choice(
        single_character_escape, octal_escape, hex_escape, unicode_escape,
      )))
    },

    interpolation: $ => seq(
      token(prec(1, '#{')), choice($._expression, $._inline_statement), '}',
    ),

    macro_interpolation: $ => seq(
      alias($._macro_interpolation_start, '#{'),
      choice($._expression, $._inline_statement, $.generated_identifier),
      alias($._macro_interpolation_end, '}'),
    ),

    generated_identifier: $ => seq(
      $.macro_expression,
      alias(token.immediate(seq(ident_start, repeat(ident_part))), $.identifier),
      repeat(seq('.', $.identifier, optional(alias($.argument_list_with_parens, $.argument_list)))),
    ),

    string_percent_literal: $ => seq(
      alias($._string_percent_literal_start, '"'),
      optional($._string_percent_literal_content),
      alias($._percent_literal_end, '"'),
    ),

    _string_percent_literal_content: $ => repeat1(choice(
      alias($._delimited_string_contents, $.literal_content),
      $.interpolation,
      alias($.string_escape_sequence, $.escape_sequence),
      alias($.ignored_backslash, $.escape_sequence),
    )),

    string_array_percent_literal: $ => seq(
      alias($._string_array_percent_literal_start, '['),
      repeat(choice(
        alias($.percent_literal_array_word, $.string),
        alias($._word_array_splat, $.splat),
      )),
      alias($._percent_literal_end, ']'),
    ),

    // A splat must occupy the entire interpolated word.
    _word_array_splat: $ => seq(
      $._delimited_array_element_start,
      token(prec(1, '#{')),
      alias($._unary_star, '*'),
      $._expression,
      '}',
      $._delimited_array_element_end,
    ),

    symbol_array_percent_literal: $ => seq(
      alias($._symbol_array_percent_literal_start, '['),
      repeat(
        alias($.percent_literal_array_word, $.symbol),
      ),
      alias($._percent_literal_end, ']'),
    ),

    percent_literal_array_word: $ => seq(
      $._delimited_array_element_start,
      // The scanner treats interpolation and general escapes as raw text in %w and %i.
      repeat(choice(
        alias($._delimited_string_contents, $.literal_content),
        $.interpolation,
        alias($.string_escape_sequence, $.escape_sequence),
        alias($.ignored_backslash, $.escape_sequence),
        alias(token.immediate(/\\\r?\n/), $.escape_sequence),
        $._line_continuation,
      )),
      $._delimited_array_element_end,
    ),

    heredoc_body: $ => seq(
      $._heredoc_body_start,
      repeat(choice(
        alias($.heredoc_content, $.literal_content),
        $.interpolation,
        seq(/\s*/, alias($.string_escape_sequence, $.escape_sequence)),
        seq(/\s*/, alias($.ignored_backslash, $.escape_sequence)),
        $._line_continuation,
      )),
      $.heredoc_end,
    ),

    operator_symbol: $ => {
      const symbol_content = alias(
        token.immediate(choice(...operator_tokens)),
        $.literal_content,
      )

      return seq(
        alias($._start_of_symbol, ':'),
        symbol_content,
      )
    },

    unquoted_symbol: $ => {
      const symbol_content = alias(
        $.unquoted_symbol_content,
        $.literal_content,
      )

      return seq(
        alias($._start_of_symbol, ':'),
        symbol_content,
      )
    },

    quoted_symbol: $ => {
      const symbol_content = alias(
        token.immediate(prec(1, /[^\\"]+/)),
        $.literal_content,
      )

      return seq(
        ':"',
        seq(
          repeat(choice(
            symbol_content,
            alias($.string_escape_sequence, $.escape_sequence),
            alias($.ignored_backslash, $.escape_sequence),
          )),
          token.immediate('"'),
        ),
      )
    },

    command: $ => seq(
      alias($._command_literal_start, '`'),
      optional($._string_literal_content),
      alias($._command_literal_end, '`'),
    ),

    command_percent_literal: $ => seq(
      alias($._command_percent_literal_start, '`'),
      optional($._string_percent_literal_content),
      alias($._percent_literal_end, '`'),
    ),

    regex: $ => seq(
      alias($._regex_start, '/'),
      optional($._regex_content),
      alias($._percent_literal_end, '/'),
      optional($.regex_modifier),
    ),

    _regex_content: $ => repeat1(choice(
      $.interpolation,
      alias($._delimited_string_contents, $.literal_content),
    )),

    _trailing_comma: $ => choice(',', alias($._trailing_delimited_comma, ',')),

    _trailing_square_end: $ => seq(optional($._trailing_comma), ']'),

    _trailing_curly_end: $ => seq(optional($._trailing_comma), '}'),

    array: $ => {
      const of_type = field('of', seq('of', $._bare_type))
      const element = choice($._expression, $.splat)

      return choice(
        seq(
          '[',
          element,
          repeat(seq(',', element)),
          $._trailing_square_end,
          optional(of_type),
        ),
        seq(
          '[',
          ']',
          of_type,
        ),
      )
    },

    _hash_entries: $ => seq(
      $.hash_entry,
      repeat(seq(',', $.hash_entry)),
      optional($._trailing_comma),
    ),

    hash: $ => {
      const of_type = seq(
        'of',
        field('of_key', $._bare_type),
        '=>',
        field('of_value', $._bare_type),
      )

      return choice(
        seq(
          alias($._start_of_hash_or_tuple, '{'),
          $._hash_entries,
          '}',
          optional(of_type),
        ),
        seq(
          alias($._start_of_hash_or_tuple, '{'),
          '}',
          of_type,
        ),
      )
    },

    hash_entry: $ => seq($._expression, '=>', $._expression),

    tuple: $ => {
      const element = choice($._expression, $.splat)

      return seq(
        alias($._start_of_hash_or_tuple, '{'),
        element,
        repeat(seq(',', element)),
        $._trailing_curly_end,
      )
    },

    named_tuple: $ => seq(
      alias($._start_of_named_tuple, '{'),
      $.named_expr,
      repeat(seq(',', $.named_expr)),
      $._trailing_curly_end,
    ),

    range: $ => {
      const begin = field('begin', $._expression)
      const range_op = field('operator', alias(token(choice('..', '...')), $.operator))
      const end = field('end', $._expression)

      return prec.left('range_operator', seq(
        begin,
        range_op,
        optional($._end_of_range),
        optional(end),
      ))
    },

    beginless_range: $ => {
      const range_op = field('operator', alias($._beginless_range_operator, $.operator))
      const end = field('end', $._expression)

      return prec.left('range_operator', seq(
        range_op,
        optional($._end_of_range),
        optional(end),
      ))
    },

    _proc_head: $ => seq(
      '->',
      optional(seq('(', field('params', optional(alias($.proc_param_list, $.param_list))), ')')),
      optional(field('type', seq(/:\s/, $._bare_type))),
    ),

    proc: $ => seq(
      $._proc_head,
      field('block', choice(alias($.do_end_block, $.block), alias($.brace_block, $.block))),
    ),

    proc_param_list: $ => seq(
      $.param,
      repeat(seq(',', $.param)),
      optional(','),
    ),

    _method_proc_target: $ => {
      const receiver = field('receiver', choice(
        $.identifier,
        $.instance_var,
        $.class_var,
        $.self,
        $.constant,
      ))

      const method = field('method', choice(
        $.identifier,
        alias($.identifier_method_call, $.identifier),
        alias($.identifier_assign, $.identifier),
        alias($._operator_token, $.operator),
      ))

      const plain_method = choice(
        $._global_method,
        field('method', choice(
          $.identifier,
          alias($.identifier_method_call, $.identifier),
          alias($.identifier_assign, $.identifier),
        )),
      )

      return prec.right(choice(seq(receiver, '.', method), plain_method))
    },

    method_proc: $ => {
      const param_types = seq(
        '(',
        field('params', alias($.type_instance_param_list, $.param_list)),
        ')',
      )

      return prec.right(seq(
        '->',
        $._method_proc_target,
        optional(param_types),
      ))
    },

    annotation_def: $ => seq(
      'annotation',
      field('name', $.constant),
      repeat($._terminator),
      'end',
    ),

    annotation: $ => {
      return seq(
        '@[',
        $.constant,

        optional(
          field('arguments',
            alias($.annotation_argument_list, $.argument_list),
          ),
        ),
        ']',
      )
    },

    // An annotation allows whitespace before the opening parenthesis.
    annotation_argument_list: $ => seq(
      '(',
      optional(seq(
        $._argument,
        repeat(seq(',', $._argument)),
        optional(','),
      )),
      ')',
    ),

    module_def: $ => seq(
      'module',
      field('name', choice($.constant, $.generic_type)),
      $._statement_body_end,
    ),

    _class_body_end: $ => seq(
      field('name', choice($.constant, $.generic_type)),
      optional(seq(
        '<', field('superclass', choice($.constant, $.generic_instance_type, $.self)),
      )),
      $._statement_body_end,
    ),

    class_def: $ => seq(
      optional('abstract'),
      'class',
      $._class_body_end,
    ),

    struct_def: $ => seq(
      optional('abstract'),
      'struct',
      $._class_body_end,
    ),

    enum_def: $ => seq(
      'enum',
      field('name', $.constant),
      optional(field('type', seq(/:\s/, $._bare_type))),
      field('body', seq(optional(alias($._enum_statements, $.expressions)))),
      'end',
    ),

    lib_def: $ => seq(
      'lib',
      field('name', choice($.constant, $.generic_type)),
      field('body', seq(optional(alias($._lib_statements, $.expressions)))),
      'end',
    ),

    _statement_body_end: $ => seq(
      field('body', optional(alias($._statements, $.expressions))),
      'end',
    ),

    _fun_name: $ => field('name', choice(
      $.identifier,
      alias($.identifier_method_call, $.identifier),
    )),

    _fun_real_name: $ => seq('=', field('real_name', choice($.identifier, $.constant, $.string))),

    _fun_params: $ => seq(
      '(',
      optional(field('params', alias($.fun_param_list, $.param_list))),
      ')',
    ),

    _base_fun_def: $ => prec.right(seq(
      'fun',
      $._fun_name,
      optional($._fun_real_name),
      optional($._fun_params),
      optional(field('type', seq($._type_field_separator, $._bare_type))),
    )),

    top_level_fun_def: $ => seq($._base_fun_def, $._statement_body_end),

    _lib_fun_params: $ => seq(
      optional($._line_break),
      '(',
      optional(choice('...', field('params', alias($.fun_type_param_list, $.param_list)))),
      ')',
    ),

    fun_def: $ => seq(
      'fun',
      choice($._fun_name, field('name', $.constant)),
      optional($._fun_real_name),
      optional($._lib_fun_params),
      optional(field('type', seq($._type_field_separator, $._bare_type))),
    ),

    fun_param_list: $ => {
      return seq(
        $.fun_param,
        repeat(seq(',', $.fun_param)),
        optional(seq(
          ',', optional('...'),
        )),
      )
    },

    fun_type_param_list: $ => {
      const param = choice($.fun_param, $._type, alias($._fun_proc_type, $.proc_type))
      return seq(
        param,
        repeat(seq(',', param)),
        optional(seq(
          ',', optional('...'),
        )),
      )
    },

    _fun_proc_type: $ => prec('proc_type', seq(
      $._parenthesized_type,
      $._proc_type_tail,
    )),

    fun_param: $ => {
      const name = field('name', choice(
        $.identifier,
        alias($.identifier_method_call, $.identifier),
        alias($.self, $.identifier),
        $.constant,
      ))
      const type = field('type', seq($._type_field_separator, $._bare_type))

      return seq(
        name,
        type,
      )
    },

    // A separator between a parameter and its type, or a method signature and its return type.
    // Must have whitespace on both sides, e.g.
    //   param : Type
    //        ^^^
    _type_field_separator: $ => alias($._type_field_colon, ':'),

    type_def: $ => seq(
      'type',
      field('name', $.constant),
      '=',
      field('type', $._bare_type),
    ),

    c_struct_def: $ => {
      const name = field('name', $.constant)

      return seq(
        'struct',
        name,
        field('body', alias($._c_struct_expressions, $.expressions)),
        'end',
      )
    },

    _c_struct_expressions: $ => choice(
      seq(
        repeat1(
          choice(
            seq($._c_struct_expression, $._terminator),
            prec(-1, ';'),
          ),
        ),
        optional($._c_struct_expression),
      ),
      $._c_struct_expression,
    ),

    _c_struct_expression: $ => choice(
      $._macro_node,
      $.include,
      $.c_struct_fields,
    ),

    c_struct_fields: $ => {
      const names = seq($.identifier, repeat(seq(',', $.identifier)))

      return seq(
        field('name', names),
        $._type_field_separator,
        field('type', $._bare_type),
      )
    },

    union_def: $ => {
      const name = field('name', $.constant)

      return seq(
        'union',
        name,
        field('body', alias($._union_expressions, $.expressions)),
        'end',
      )
    },

    _union_expressions: $ => choice(
      seq(
        repeat1(
          choice(
            seq($._union_expression, $._terminator),
            prec(-1, ';'),
          ),
        ),
        optional($._union_expression),
      ),
      $._union_expression,
    ),

    _union_expression: $ => choice(
      $.include,
      $.union_fields,
    ),

    union_fields: $ => {
      const names = seq($.identifier, repeat(seq(',', $.identifier)))

      return seq(
        field('name', names),
        $._type_field_separator,
        field('type', $._bare_type),
      )
    },

    global_var: $ => {
      const name = field('name', seq('$', $.identifier))
      const real_name = field('real_name', choice($.identifier, $.constant))
      const return_type = field('type', seq($._type_field_separator, $._bare_type))

      return seq(
        name,
        optional(seq('=', real_name)),
        return_type,
      )
    },

    _operator_token: $ => choice(...operator_tokens),

    // Prefer a receiver in `def self.foo`, while still allowing `def self`.
    _method_name: $ => prec.right(field('name', choice(
      $.identifier,
      alias($.self, $.identifier),
      alias($.identifier_method_call, $.identifier),
      alias($.identifier_assign, $.identifier),
      alias($._operator_token, $.operator),
      alias('`', $.operator),
    ))),

    _method_params: $ => seq('(', field('params', optional($.param_list)), ')'),

    // Crystal 1.22 advances one token after def before reading the
    // method name. Normally that token is whitespace. A location pragma
    // is transparent to the lexer, so the token can be an identifier.
    _def_separator: $ => token.immediate(choice(
      /\s+/,
      seq(ident_start, repeat(ident_part)),
      ...operator_tokens,
    )),

    _method_head: $ => {
      const klass = field('class', seq(
        choice($.constant, $.self, $.identifier),
        '.',
      ))
      return seq(
        'def',
        choice($._def_separator, $._line_continuation),
        optional(klass),
        $._method_name,
      )
    },

    _method_return_type: $ => field('type', seq(alias($._method_return_colon, ':'), $._bare_type)),

    // Without parameters or a return type, a method name must be followed
    // by a statement separator. After a signature the body may start inline.
    _base_method_def: $ => prec.right(seq(
      $._method_head,
      choice(
        seq($._method_params, optional($._method_return_type)),
        $._method_return_type,
      ),
      optional(field('forall', $.forall)),
    )),

    method_def: $ => seq(
      choice(
        seq($._method_head, $._terminator),
        seq($._base_method_def, optional($._terminator)),
      ),
      $._exception_handled_block_end,
    ),

    // The enclosing statement list consumes the separator after the signature.
    abstract_method_def: $ => prec.left(seq(
      'abstract',
      choice($._method_head, $._base_method_def),
    )),

    _macro_signature: $ => {
      const name = field('name', choice(
        $.identifier,
        alias($.identifier_method_call, $.identifier),
        alias($.identifier_assign, $.identifier),
        alias($._operator_token, $.operator),
        alias('`', $.operator),
      ))
      const params = seq(
        '(',
        field('params', optional($.param_list)),
        ')',
      )

      return seq(
        'macro',
        name,
        choice(
          seq(params, $._macro_start_after_params),
          seq($._terminator, $._macro_start),
        ),
      )
    },

    macro_def: $ => {
      return seq(
        $._macro_signature,
        field('body', optional(alias(
          repeat($._macro_def_content),
          $.expressions,
        ))),
        'end',
      )
    },

    include: $ => {
      return seq(
        'include',
        choice(
          $.constant,
          $.self,
          $.generic_instance_type,
        ),
      )
    },

    extend: $ => {
      return seq(
        'extend',
        choice(
          $.constant,
          $.self,
          $.generic_instance_type,
        ),
      )
    },

    forall: $ => {
      const constant = alias($._constant_segment, $.constant)

      return prec.right(seq(
        'forall',
        constant,
        repeat(seq(',', constant)),
      ))
    },

    param_list: $ => {
      // Splat and double splat params have restrictions on where they can appear in the parameter
      // list: https://crystal-lang.org/reference/1.4/syntax_and_semantics/default_values_named_arguments_splats_tuples_and_overloading.html
      // However, it's much simpler for the grammar to treat them interchangably. (Otherwise the
      // repeats and comma placement would be ugly.) We'll leave the rest up to the compiler.
      const param = choice($.param, $.splat_param, $.double_splat_param)

      return choice(
        seq(
          param,
          repeat(seq(',', param)),
          optional(seq(',', optional($.block_param))),
        ),
        $.block_param,
      )
    },

    param: $ => {
      const extern_name = field('extern_name', choice(
        $.identifier, $.string, alias($._keyword_external_name, $.identifier),
      ))
      const name = field('name', choice(
        reserved('parameter', $.identifier),
        alias($.identifier_method_call, $.identifier),
        $.instance_var,
        $.class_var,
        $.macro_var,
      ))
      const type = field('type', seq($._type_field_separator, $._bare_type))
      const default_value = field('default', seq('=', $._expression))

      return seq(
        repeat($.annotation),
        optional(extern_name),
        name,
        optional(type),
        optional(default_value),
      )
    },

    splat_param: $ => {
      const name = field('name', choice(
        $.identifier, $.instance_var, $.class_var, $.macro_var,
      ))
      const type = field('type', seq($._type_field_separator, $._bare_type))

      return seq(
        repeat($.annotation),
        '*',
        optional(name),
        optional(type),
      )
    },

    double_splat_param: $ => {
      const name = field('name', choice(
        $.identifier, $.instance_var, $.class_var, $.macro_var,
      ))
      const type = field('type', seq($._type_field_separator, $._bare_type))

      return seq(
        repeat($.annotation),
        '**',
        name,
        optional(type),
      )
    },

    block_param: $ => {
      const name = field('name', choice(
        $.identifier, $.instance_var, $.class_var, $.macro_var,
      ))
      const type = field('type', seq(/:\s/, $._bare_type))

      return seq(
        repeat($.annotation),
        '&',
        optional(name),
        optional(type),
      )
    },

    _control_expressions: $ => choice(
      alias($.argument_list_with_parens, $.argument_list),
      alias($.argument_list_no_parens, $.argument_list),
    ),

    return: $ => seq('return', optional($._control_expressions)),

    next: $ => seq('next', optional($._control_expressions)),

    break: $ => seq('break', optional($._control_expressions)),

    yield: $ => {
      const with_expr = field('with', $._expression)

      return seq(
        optional(seq('with', with_expr, $._end_of_with_expression)),
        'yield',
        optional($._control_expressions),
      )
    },

    _expression_list: $ => seq(
      $._expression,
      repeat(seq(',', $._expression)),
      optional(','),
    ),

    typeof: $ => seq('typeof', '(', $._expression_list, ')'),

    pointerof: $ => seq(
      'pointerof',
      '(',
      $._expression,
      ')',
    ),

    sizeof: $ => seq(
      'sizeof',
      '(',
      $._bare_type,
      ')',
    ),

    instance_sizeof: $ => seq(
      'instance_sizeof',
      '(',
      $._bare_type,
      ')',
    ),

    alignof: $ => seq(
      'alignof',
      '(',
      $._bare_type,
      ')',
    ),

    instance_alignof: $ => seq(
      'instance_alignof',
      '(',
      $._bare_type,
      ')',
    ),

    offsetof: $ => seq(
      'offsetof',
      '(',
      $._bare_type,
      ',',
      choice(
        $.instance_var,
        $.integer,
      ),
      ')',
    ),

    _constant_segment: $ => token(seq(const_start, repeat(ident_part))),

    constant: $ => {
      return prec.right(seq(
        optional('::'),
        $._constant_segment,
        repeat(
          seq('::', choice($._constant_segment, $.macro_expression)),
        ),
      ))
    },

    nilable_constant: $ => {
      const base = choice(
        $.constant,
        $.nilable_constant,
        $.generic_instance_type,
      )

      return seq(
        base,
        token.immediate('?'),
      )
    },

    pseudo_constant: $ => choice(
      '__LINE__',
      '__END_LINE__',
      '__FILE__',
      '__DIR__',
    ),

    special_variable: $ => token(choice(
      '$?',
      '$~',
    )),

    global_match_data_index: $ => token(choice(
      /\$[0-9]+/,
      /\$[0-9]+\?/,
    )),

    identifier: $ => token(seq(ident_start, repeat(ident_part))),
    identifier_method_call: $ => token(seq(ident_start, repeat(ident_part), /[?!]/)),
    identifier_assign: $ => token(seq(ident_start, repeat(ident_part), /[=]/)),

    instance_var: $ => token(seq('@', choice(ident_start, const_start), repeat(ident_part))),
    class_var: $ => token(seq('@@', choice(ident_start, const_start), repeat(ident_part))),

    macro_var: $ => {
      const name = token(seq('%', ident_part, repeat(ident_part)))
      const exp = seq(
        optional($._start_of_macro_var_exps),
        token.immediate('{'),
        optional($._expression_list),
        '}',
      )

      return seq(
        field('name', alias(name, $.identifier)),
        optional(exp),
      )
    },

    self: $ => 'self',

    // Here is a rough definition of how the Crystal parser handles types, in
    // EBNF form. This is extracted from
    // https://github.com/crystal-lang/crystal/blob/master/src/compiler/crystal/syntax/parser.cr

    // bare_proc_type = proc_type | splat_type ;
    // proc_type = splat_type, { ",", splat_type }, "->", [ union_type ] ;
    // splat_type = "*", union_type | union_type ;
    // splat_arg_type = "*", type_arg | type_arg ;
    // union_type = atomic_suffix_type, { "|", atomic_suffix_type } ;
    // atomic_suffix_type = metaclass_type
    //                    | nilable_type
    //                    | pointer_type
    //                    | double_pointer_type
    //                    | static_array_type
    //                    | atomic_type ;
    // metaclass_type = atomic_type, ".class" ;
    // nilable_type = atomic_type, "?" ;
    // pointer_type = atomic_type, "*" ;
    // double_pointer_type = atomic_type, "**" ;
    // static_array_type = atomic_type, "[", type_arg, "]" ;
    // type_arg = number | sizeof | instance_sizeof | offsetof | union_type ;
    // atomic_type = "self"
    //             | "self?"
    //             | typeof
    //             | "_"
    //             | generic_type
    //             | tuple_type
    //             | named_tuple_type
    //             | proc_output_type
    //             | paren_type ;
    // proc_output_type = "->", union_type ;
    // paren_type = "(", bare_proc_type, ")" | paren_proc_type ;
    // paren_proc_type = "(", splat_type, { ",", splat_type },  [ "," ], ")", "->", [ union_type ] ;
    // generic_type = constant
    //              | constant, "(", ")"
    //              | constant, "(", bare_proc_type, ")"
    //              | constant, "(", splat_arg_type, { ",", splat_arg_type }, [ "," ], ")"
    //              | constant, "(", named_type_arg, { ",", named_type_arg }, [ "," ], ")" ;
    // tuple_type = "{", splat_type, { ",", splat_type }, [ "," ], "}" ;
    // named_type_arg = name, ":", bare_proc_type ;
    // named_tuple_type = "{", named_type_arg, { ",", named_type_arg }, [ "," ], "}" ;
    // fun_pointer = "->", identifier, "(", union_type, { ",", union_type }, [ "," ], ")" ;
    // typeof = "typeof", "(", expression, { "," expression }, ")" ;
    // sizeof = "sizeof", "(", bare_proc_type, ")" ;
    // instance_sizeof = "instance_sizeof", "(", bare_proc_type, ")" ;
    // offsetof = "offsetof", "(", bare_proc_type, ",", instance_var, ")"
    //          | "offsetof", "(", bare_proc_type, ",", number, ")" ;
    // is_a = "is_a?", "(", bare_proc_type, ")" |
    //      | "is_a?", union_type ;
    //
    // as = "as", "(", bare_proc_type, ")" |
    //    | "as", union_type ;
    // fun = "fun", name, "(", { union_type }, ")" ;
    // uninitialized = "uninitialized", bare_proc_type ;
    //
    // type_decl = name, ":", bare_proc_type


    // _bare_type is the main entry point for type parsing. The full type grammar is valid here.
    _bare_type: $ => choice(
      $.proc_type,
      $._splattable_type,
    ),

    // _splattable_type contains all types except the full proc type. It is
    // used in places where type splats are valid, but the full proc notation
    // is not. For example, inside tuple types this is valid:
    //   alias Foo = {*SomeAlias}
    // but this is not:
    //   alias Foo = {A, B -> C}
    _splattable_type: $ => choice(
      $.double_splat_type,
      $.splat_type,
      $._type,
    ),

    // _type contains the majority of the type grammar.
    _type: $ => choice(
      $._parenthesized_type,
      $.constant,
      $.generic_instance_type,
      $.union_type,
      $.tuple_type,
      $.named_tuple_type,
      alias($._proc_type_tail, $.proc_type),
      alias($.parenthesized_proc_type, $.proc_type),
      $.class_type,
      $.underscore,
      $.nilable_type,
      $.pointer_type,
      $.self,
      $.typeof,
      $.static_array_type,
    ),

    // _numeric_type represents an expression in the type grammar that resolves
    // to a number. Mostly used for StaticArrays, e.g. UInt8[sizeof(String)].
    _numeric_type: $ => choice(
      $.integer,
      $.float,
      $.sizeof,
      $.instance_sizeof,
      $.alignof,
      $.instance_alignof,
      $.offsetof,
    ),

    class_type: $ => prec('atomic_type', seq(
      $._type,
      '.',
      'class',
    )),

    union_type: $ => prec.right('union_type', seq(
      $._type,
      repeat1(
        prec.left('union_type', seq('|', $._type)),
      ),
    )),

    _parenthesized_type: $ => seq('(', $._bare_type, ')'),

    proc_type: $ => prec('proc_type', seq(
      $._splattable_type,
      repeat(seq(',', $._splattable_type)),
      $._proc_type_tail,
    )),

    // All proc forms share the arrow and prefer a return type when one parses.
    _proc_type_tail: $ => prec('proc_type', seq(
      '->',
      optional(prec.dynamic(10, field('return', $._type))),
    )),

    _proc_type_params: $ => seq(
      '(',
      optional(choice(
        seq($._splattable_type, repeat1(seq(',', $._splattable_type)), optional(',')),
        seq($._bare_type, ','),
      )),
      ')',
    ),

    parenthesized_proc_type: $ => prec('proc_type', seq(
      $._proc_type_params,
      $._proc_type_tail,
    )),

    splat_type: $ => prec('splat_type', seq(
      '*', $._type,
    )),

    double_splat_type: $ => prec('splat_type', seq(
      alias($._unary_double_star, '**'), $._type,
    )),

    tuple_type: $ => seq(alias($._start_of_tuple_type, '{'), $._tuple_types, '}'),

    _tuple_types: $ => seq(
      $._splattable_type,
      repeat(seq(',', $._splattable_type)),
      optional(','),
    ),

    named_type: $ => {
      const name = field('name', choice(
        $.identifier,
        alias($._constant_segment, $.identifier),
        alias($.identifier_method_call, $.identifier),
        $.string,
        alias($.string_percent_literal, $.string),
      ))

      return seq(
        name,
        token.immediate(':'),
        $._bare_type,
      )
    },

    named_tuple_type: $ => seq(alias($._start_of_named_tuple_type, '{'), $._named_types, '}'),

    _named_types: $ => seq(
      $.named_type,
      repeat(seq(',', $.named_type)),
      optional(','),
    ),

    // `generic_type` is used for generic class/module/struct definitions, e.g.
    //   class Foo(T, U); end
    // `generic_instance_type` is used for instances of generic types, where
    // the parameters are filled in with concrete types, e.g.
    //   Foo(Int32, String).new
    generic_type: $ => seq(
      $.constant,
      token.immediate('('),
      optional(field('params', alias($.type_param_list, $.param_list))),
      ')',
    ),

    type_param_splat: $ => seq('*', $.constant),

    type_param_list: $ => {
      const type_param = choice(
        $.constant,
        $._numeric_type,
        alias($.type_param_splat, $.splat),
      )

      return seq(
        type_param,
        repeat(seq(',', type_param)),
        optional(','),
      )
    },

    generic_instance_type: $ => seq(
      $.constant,
      token.immediate('('),
      field('params', optional(alias($.type_instance_param_list, $.param_list))),
      ')',
    ),

    type_instance_param_list: $ => seq(
      choice(
        seq(
          choice($._bare_type, $._numeric_type),
          repeat(seq(',', choice($._bare_type, $._numeric_type))),
        ),
        seq(
          $.named_type,
          repeat(seq(',', $.named_type)),
        ),
      ),
      optional(','),
    ),

    underscore: $ => '_',

    nilable_type: $ => prec('atomic_type', seq($._type, '?')),

    pointer_type: $ => prec('atomic_type', seq($._type, alias($._pointer_star, '*'))),

    static_array_type: $ => prec('atomic_type', seq(
      $._type, alias($._start_of_index_operator, '['), choice($.constant, $._numeric_type), ']',
    )),

    _dot_call: $ => {
      const receiver = field('receiver', $._expression)

      const method = field('method', choice(
        $.identifier,
        $.constant,
        alias($.identifier_method_call, $.identifier),
        alias($._operator_token, $.operator),
        $.macro_expression,
        $.instance_var,
      ))

      return prec('dot_operator', seq(receiver, '.', method))
    },

    bracket_argument_list: $ => seq(
      $._argument,
      repeat(seq(',', $._argument)),
      optional(','),
    ),

    _macro_node: $ => choice(
      $.macro_expression,
      $.macro_statement,
      $.macro_begin,
      $.macro_if,
      $.macro_unless,
      $.macro_for,
      $.macro_verbatim,
    ),

    macro_expression: $ => seq(
      choice('{{', alias($._macro_interpolation_eval_start, '{{')),
      $._macro_expression_body,
      choice('}}', alias($._macro_interpolation_eval_end, '}}')),
    ),

    _macro_expression_body: $ => choice(
      $.splat,
      $.double_splat,
      $._expression,
      $._inline_statement,
      alias($._macro_nil_call, $.call),
    ),

    // Within a macro, nil? can be an ordinary method with arguments.
    _macro_nil_call: $ => seq(
      optional(seq(field('receiver', $._expression), '.')),
      field('method', alias('nil?', $.identifier)),
      field('arguments', alias($._macro_nil_args, $.argument_list)),
    ),

    _macro_nil_args: $ => seq('(', $._parenthesized_arguments, ')'),

    macro_statement: $ => seq(
      '{%',
      optional(alias($._statements, $.expressions)),
      '%}',
    ),

    _macro_begin_keyword: $ => seq(
      '{%',
      'begin',
      '%}',
    ),

    _macro_end_keyword: $ => seq(
      alias($._macro_delimiter_end, '{%'),
      'end',
      '%}',
    ),

    _macro_else_keyword: $ => seq(
      alias($._macro_delimiter_else, '{%'),
      'else',
      '%}',
    ),

    _macro_verbatim_keyword: $ => seq(
      '{%',
      'verbatim',
      'do',
      '%}',
    ),

    _macro_if_cond: $ => {
      const cond = field('cond', $._expression)

      return seq(
        '{%',
        alias($._regular_if_keyword, 'if'),
        cond,
        '%}',
      )
    },

    _macro_elsif_cond: $ => {
      const cond = field('cond', $._expression)

      return seq(
        alias($._macro_delimiter_elsif, '{%'),
        'elsif',
        cond,
        '%}',
      )
    },

    _macro_unless_cond: $ => {
      const cond = field('cond', $._expression)

      return seq(
        '{%',
        alias($._regular_unless_keyword, 'unless'),
        cond,
        '%}',
      )
    },

    _macro_for_expr: $ => {
      const var_name = field('var', choice($.underscore, $.identifier))

      return seq(
        '{%',
        'for',
        var_name,
        repeat(seq(',', var_name)),
        'in',
        field('cond', choice($._expression, $.splat, $.double_splat)),
        '%}',
      )
    },

    macro_begin: $ => seq(
      $._macro_begin_keyword,
      optional($._trimmed_macro_body),
      $._macro_end_keyword,
    ),

    _macro_if_branch: $ => choice(
      seq($._trimmed_macro_then, optional(field('else', choice($.macro_elsif, $.macro_else)))),
      field('else', choice($.macro_elsif, $.macro_else)),
    ),

    macro_if: $ => seq($._macro_if_cond, optional($._macro_if_branch), $._macro_end_keyword),

    macro_elsif: $ => seq($._macro_elsif_cond, optional($._macro_if_branch)),

    macro_else: $ => seq(
      $._macro_else_keyword,
      optional($._trimmed_macro_body),
    ),

    macro_unless: $ => seq(
      $._macro_unless_cond,
      optional($._trimmed_macro_then),
      optional(field('else', $.macro_else)),
      $._macro_end_keyword,
    ),

    macro_for: $ => seq(
      $._macro_for_expr,
      optional($._trimmed_macro_body),
      $._macro_end_keyword,
    ),

    macro_verbatim: $ => seq(
      $._macro_verbatim_keyword,
      optional($._trimmed_macro_body),
      $._macro_end_keyword,
    ),

    _trimmed_macro_body: $ => choice(
      $._macro_whitespace_trim,
      seq(
        optional($._macro_whitespace_trim),
        field('body', alias(repeat1($._macro_content), $.expressions)),
      ),
    ),

    _trimmed_macro_then: $ => choice(
      $._macro_whitespace_trim,
      seq(
        optional($._macro_whitespace_trim),
        field('then', alias(repeat1($._macro_content), $.expressions)),
      ),
    ),

    _macro_def_content: $ => choice(
      seq($._macro_node, optional($._macro_whitespace_trim)),
      $.macro_var,
      $._macro_def_literal_content,
      $._terminator,
    ),

    _macro_content: $ => choice(
      seq($._macro_node, optional($._macro_whitespace_trim)),
      $.macro_var,
      $._macro_literal_content,
      $._terminator,
    ),

    private: $ => 'private',
    protected: $ => 'protected',

    visibility_modifier: $ => visibilityModifier($, $.const_assign),

    array_like: $ => seq(
      field('name', choice($.constant, $.generic_instance_type)),
      field('values', $.tuple),
    ),

    hash_like: $ => seq(
      field('name', choice($.constant, $.generic_instance_type)),
      field('values', $.hash),
    ),

    // how do we distingush a method call from a variable?
    // at least one of these is required:
    // - receiver
    // - ends in ? or !
    // - parentheses
    // - arguments
    // - block arg
    call: $ => {
      const explicit_method = choice(
        field('method', alias($.identifier_method_call, $.identifier)),
        $._global_method,
      )
      const receiver_call = choice($._dot_call, explicit_method)
      const ambiguous_call = field('method', $.identifier)

      const argument_list = field('arguments', choice(
        alias($.argument_list_with_parens, $.argument_list),
        alias($.argument_list_no_parens, $.argument_list),
      ))

      const argument_list_with_block = field('arguments', choice(
        alias($.argument_list_with_parens_and_block, $.argument_list),
        alias($.argument_list_no_parens_with_block, $.argument_list),
      ))

      const brace_block = field('block', alias($.brace_block, $.block))
      const do_end_block = field('block', alias($.do_end_block, $.block))
      const special_argument = field('arguments', alias($.special_argument_list, $.argument_list))

      return choice(
        prec('no_block_call', receiver_call),
        prec('no_block_call', seq(
          choice(receiver_call, ambiguous_call),
          field('arguments', alias($.argument_list_with_parens, $.argument_list)),
        )),
        // In a b c do ... end, b receives the block. With a dotted
        // receiver (a b.c d do ... end), the block belongs to a.
        prec('no_block_call', seq(
          $._dot_call,
          field('arguments', alias($.argument_list_no_parens, $.argument_list)),
        )),
        prec('parenless_call', seq(
          choice(ambiguous_call, explicit_method),
          field('arguments', alias($.argument_list_no_parens, $.argument_list)),
        )),
        prec('no_block_call', seq(choice(receiver_call, ambiguous_call), special_argument)),

        prec('brace_block_call',
          seq(receiver_call, optional(argument_list), brace_block),
        ),
        prec('brace_block_call',
          seq(ambiguous_call, optional(argument_list), brace_block),
        ),

        prec('do_end_block_call',
          seq(receiver_call, optional(argument_list), do_end_block),
        ),
        prec('do_end_block_call',
          seq(ambiguous_call, optional(argument_list), do_end_block),
        ),

        prec('ampersand_block_call',
          seq(receiver_call, argument_list_with_block),
        ),
        prec('ampersand_block_call',
          seq(ambiguous_call, argument_list_with_block),
        ),
      )
    },

    // A declaration can be the only argument, as in `memoize def foo`,
    // `memoize private def foo` or `wrap class Foo`.
    special_argument_list: $ => choice(
      $._declaration_argument,
      alias($._declaration_visibility_argument, $.visibility_modifier),
      alias($._constant_assignment_argument, $.const_assign),
    ),

    _declaration_argument: $ => choice(
      $.method_def,
      $.abstract_method_def,
      $.macro_def,
      $.class_def,
      $.struct_def,
      $.module_def,
      $.enum_def,
      $.alias,
    ),

    _declaration_visibility_argument: $ => visibilityModifier(
      $, alias($._constant_assignment_argument, $.const_assign),
    ),

    _constant_assignment_argument: $ => prec.right('assignment_operator', seq(
      field('lhs', $.constant),
      optional(field('type', seq(':', token.immediate(/\s/), $._bare_type))),
      '=',
      field('rhs', $._expression),
    )),

    _global_method: $ => {
      const method = field('method', choice(
        $.identifier,
        alias($.identifier_method_call, $.identifier),
        alias($.identifier_assign, $.identifier),
      ))

      return seq('::', method)
    },

    implicit_object_pseudo_method: $ => token(seq(
      '.',
      /[ \t]*/,
      choice('as', 'as?', 'is_a?'),
    )),

    implicit_object_method_identifier: $ => token(seq(
      '.',
      repeat(/\s/),
      ident_start,
      repeat(ident_part),
      optional(/[?!]/),
    )),

    implicit_object_method_operator: $ => token(seq(
      '.',
      repeat(/\s/),
      choice(...operator_tokens),
    )),

    implicit_object_ivar: $ => token(seq(
      '.',
      repeat(/\s/),
      '@',
      choice(ident_start, const_start),
      repeat(ident_part),
    )),

    implicit_object_index_operator: $ => {
      const args = field('arguments', alias($.bracket_argument_list, $.argument_list))

      return seq(
        '.',
        field('method', alias($._start_of_index_operator, $.operator)),
        args,
        choice(']', ']?'),
      )
    },

    // The primary rule for implicit objects
    _implicit_object_call: $ => alias(
      choice(
        $.implicit_object_call_chainable,
        $.implicit_object_call_unchainable,
      ),
      $.implicit_object_call,
    ),

    // An implicit object call that may not be chained
    // E.g. `&.foo 5`
    implicit_object_call_unchainable: $ => {
      const chained_receiver = field('receiver',
        alias($.implicit_object_call_chainable, $.implicit_object_call),
      )

      const method_name = field('method', choice(
        alias($.implicit_object_method_identifier, $.identifier),
        alias($.implicit_object_method_operator, $.operator),
      ))

      const argument_list = field('arguments',
        alias($.argument_list_no_parens, $.argument_list),
      )

      const argument_list_with_block = field('arguments',
        alias($.argument_list_no_parens_with_block, $.argument_list),
      )

      return seq(
        optional(chained_receiver),
        choice(
          seq(method_name, argument_list),
          seq(method_name, argument_list_with_block),
        ),
      )
    },

    // An implicit object call that could be immediately followed by another implicit object call
    // E.g. `&.foo(5)`
    implicit_object_call_chainable: $ => {
      const chained_receiver = field('receiver',
        alias($.implicit_object_call_chainable, $.implicit_object_call),
      )

      const method_name = field('method', choice(
        alias($.implicit_object_method_identifier, $.identifier),
        alias($.implicit_object_method_operator, $.operator),
      ))

      const argument_list = field('arguments', choice(
        alias($.argument_list_with_parens, $.argument_list),
        alias($.argument_list_no_parens, $.argument_list),
      ))

      const argument_list_with_block = field('arguments',
        alias($.argument_list_with_parens_and_block, $.argument_list),
      )

      const brace_block = field('block', alias($.brace_block, $.block))

      const do_end_block = field('block', alias($.do_end_block, $.block))

      return choice(
        seq(
          optional(chained_receiver),
          choice(
            prec.right(seq(method_name, optional(
              field('arguments', alias($.argument_list_with_parens, $.argument_list)),
            ))),
            seq(method_name, optional(argument_list), brace_block),
            seq(method_name, optional(argument_list), do_end_block),
            seq(method_name, argument_list_with_block),
            seq(
              field('method', alias($.implicit_object_pseudo_method, $.identifier)),
              field('arguments', alias($.pseudo_call_argument_list, $.argument_list)),
            ),
            alias($.implicit_object_ivar, $.instance_var),
            alias($.implicit_object_index_operator, $.index_call),
          ),
        ),
        prec('index_operator', seq(
          chained_receiver,
          field('method', alias($._start_of_index_operator, $.operator)),
          optional(field('arguments', alias($.bracket_argument_list, $.argument_list))),
          choice(']', ']?'),
        )),
      )
    },

    implicit_object_assign: $ => prec('assignment_operator', seq(
      field('lhs', alias($.implicit_object_call_chainable, $.implicit_object_call)),
      '=',
      field('rhs', $._expression),
    )),

    implicit_object_tuple: $ => seq(
      alias($._start_of_hash_or_tuple, '{'),
      optional(seq(
        $._expression,
        repeat(seq(',', $._expression)),
        ',',
      )),
      choice($._implicit_object_call, $.underscore),
      repeat(seq(',', choice($._expression, $._implicit_object_call, $.underscore))),
      optional(','),
      '}',
    ),

    // A subset of method calls that can be the LHS of an assignment
    assign_call: $ => {
      const receiver = field('receiver', $._expression)
      const method_identifier = field('method', $.identifier)

      return prec('dot_operator', seq(receiver, '.', method_identifier))
    },

    index_operator: $ => {
      const receiver = field('receiver', $._expression)
      const operator = field('method', alias($._start_of_index_operator, $.operator))
      const args = field('arguments', alias($.bracket_argument_list, $.argument_list))

      return prec('index_operator', seq(
        receiver,
        operator,
        optional(args),
        choice(']', ']?'),
      ))
    },

    index_call: $ => {
      const receiver = field('receiver', $._expression)
      const operator = field('method', alias('[', $.operator))
      const args = field('arguments', alias($.bracket_argument_list, $.argument_list))

      return seq(
        receiver,
        '.',
        operator,
        args,
        choice(']', ']?'),
      )
    },

    not: $ => prec('unary_operator', seq(
      alias('!', $.operator),
      $._expression,
    )),
    and: $ => prec.left('logical_and_operator', seq(
      $._expression,
      alias('&&', $.operator),
      choice($._expression, $._control_transfer),
    )),
    or: $ => prec.left('logical_or_operator', seq(
      $._expression,
      alias('||', $.operator),
      choice($._expression, $._control_transfer),
    )),

    additive_operator: $ => {
      const operator = $._binary_additive
      const receiver = field('receiver', $._expression)
      const method = field('method', alias(operator, $.operator))
      const arg = field('arguments', alias($._expression, $.argument_list))

      return prec.left('additive_operator',
        seq(receiver, method, arg),
      )
    },

    unary_additive_operator: $ => {
      const operator = choice(
        $.unary_plus,
        $.unary_minus,
        $._unary_wrapping_sign,
      )

      return prec('unary_operator', seq(
        field('method', alias(operator, $.operator)),
        field('receiver', $._expression),
      ))
    },

    multiplicative_operator: $ => {
      const operator = choice($._binary_multiplicative, '&*')
      const receiver = field('receiver', $._expression)
      const method = field('method', alias(operator, $.operator))
      const arg = field('arguments', alias($._expression, $.argument_list))

      return prec.left('multiplicative_operator', seq(
        receiver, method, arg,
      ))
    },

    exponential_operator: $ => {
      const operator = choice($._binary_double_star, '&**')

      const receiver = field('receiver', $._expression)
      const method = field('method', alias(operator, $.operator))
      const arg = field('arguments', alias($._expression, $.argument_list))

      return prec.right('exponential_operator', seq(
        receiver, method, arg,
      ))
    },

    shift_operator: $ => {
      const operator = choice('<<', '>>')

      const receiver = field('receiver', $._expression)
      const method = field('method', alias(operator, $.operator))
      const arg = field('arguments', alias($._expression, $.argument_list))

      return prec.left('shift_operator', seq(
        receiver, method, arg,
      ))
    },

    complement_operator: $ => {
      const operator = '~'

      return prec('unary_operator', seq(
        field('method', alias(operator, $.operator)),
        field('receiver', $._expression),
      ))
    },

    binary_and_operator: $ => {
      const operator = $.binary_ampersand
      const receiver = field('receiver', $._expression)
      const method = field('method', alias(operator, $.operator))
      const arg = field('arguments', alias($._expression, $.argument_list))

      return prec.left('binary_and_operator', seq(
        receiver, method, arg,
      ))
    },

    binary_or_operator: $ => {
      const operator = token(choice('|', '^'))
      const receiver = field('receiver', $._expression)
      const method = field('method', alias(operator, $.operator))
      const arg = field('arguments', alias($._expression, $.argument_list))

      return prec.left('binary_or_operator', seq(
        receiver, method, arg,
      ))
    },

    equality_operator: $ => {
      const operator = token(choice('==', '!=', '=~', '!~', '==='))
      const receiver = field('receiver', $._expression)
      const method = field('method', alias(operator, $.operator))
      const arg = field('arguments', alias($._expression, $.argument_list))

      return prec.left('equality_operator', seq(
        receiver, method, arg,
      ))
    },

    comparison_operator: $ => {
      // Keep < separate for error recovery at malformed <<- heredoc openers.
      const operator = choice('<', token(choice('<=', '>', '>=', '<=>')))
      const receiver = field('receiver', $._expression)
      const method = field('method', alias(operator, $.operator))
      const arg = field('arguments', alias($._expression, $.argument_list))

      return prec.left('comparison_operator', seq(
        receiver, method, arg,
      ))
    },

    pseudo_call: $ => {
      const receiver = seq(field('receiver', $._expression), '.')

      return choice(
        seq(
          optional(receiver),
          field('method', alias(choice('as', 'as?', 'is_a?'), $.identifier)),
          field('arguments', alias($.pseudo_call_argument_list, $.argument_list)),
        ),
        seq(
          optional(receiver),
          field('method', alias('nil?', $.identifier)),
          optional(seq('(', ')')),
        ),
        seq(
          optional(receiver),
          field('method', alias('responds_to?', $.identifier)),
          field('arguments', alias($.pseudo_responds_to_argument_list, $.argument_list)),
        ),
      )
    },

    pseudo_call_argument_list: $ => choice(
      seq(alias($._start_of_pseudo_call_arguments, '('), $._bare_type, ')'),
      // Bare casts parse a union type. Let type suffixes bind before reducing the argument.
      prec.right(-1, $._type),
    ),

    pseudo_responds_to_argument_list: $ => {
      const symbol = alias(
        choice($.quoted_symbol, $.unquoted_symbol, $.operator_symbol), $.symbol,
      )

      return choice(
        seq('(', symbol, ')'),
        symbol,
      )
    },

    splat: $ => prec('splat_operator', seq(alias($._unary_star, '*'), $._expression)),

    double_splat: $ => prec('splat_operator', seq(
      alias($._unary_double_star, '**'),
      $._expression,
    )),

    _named_argument_key: $ => seq(
      field('name', choice(
        $.identifier,
        alias($._keyword_argument_name, $.identifier),
        alias($._constant_segment, $.identifier),
        alias($.identifier_method_call, $.identifier),
        $.string,
        alias($.string_percent_literal, $.string),
      )),
      alias($._named_argument_colon, ':'),
    ),

    named_expr: $ => seq($._named_argument_key, choice($._expression, $.out)),

    argument_list_no_parens: $ => prec.right(seq(
      optional($._start_of_parenless_args),
      $._argument,
      repeat(prec('comma', seq(',', $._argument))),
    )),

    argument_list_no_parens_with_block: $ => prec.right(seq(
      optional($._start_of_parenless_args),
      optional(seq(
        $._argument,
        repeat(prec('comma', seq(',', $._argument))),
        ',',
      )),
      $.block_argument,
    )),

    _argument: $ => choice(
      $._expression,
      $.splat,
      $.double_splat,
      $.named_expr,
      $.out,
      $.underscore,
    ),

    _parenthesized_argument: $ => choice(
      $._argument,
      alias($._constant_assignment_argument, $.const_assign),
      // A method definition can be an argument, as in `memoize(def foo ... end)`.
      $.method_def,
    ),

    // Reduce the list before the closing delimiter so its states can be
    // shared across call sites. A block argument requires a literal comma.
    _parenthesized_arguments: $ => seq(
      $._parenthesized_argument,
      repeat(seq(',', $._parenthesized_argument)),
      optional($._trailing_comma),
    ),

    _arguments_before_block: $ => seq(
      $._parenthesized_argument,
      repeat(seq(',', $._parenthesized_argument)),
      ',',
    ),

    argument_list_with_parens: $ => prec.right(seq(
      token.immediate('('),
      optional($._parenthesized_arguments),
      ')',
    )),

    argument_list_with_parens_and_block: $ => prec.right(seq(
      token.immediate('('),
      optional($._arguments_before_block),
      $.block_argument,
      ')',
    )),

    out: $ => seq(
      'out',
      choice(
        $.identifier,
        $.instance_var,
        $.underscore,
        $.macro_var,
      ),
    ),

    _empty_index_target: $ => seq(
      field('receiver', $._expression), '.', field('method', alias('[]', $.operator)),
    ),

    assign: $ => {
      const lhs = field('lhs', choice(
        $.underscore,
        $.identifier,
        $.instance_var,
        $.class_var,
        $.macro_var,
        $.assign_call,
        $.index_call,
        alias($.index_operator, $.index_call),
        $.special_variable,
        alias($._empty_index_target, $.index_call),
      ))
      const splat = field('rhs', $.splat)
      return prec('assignment_operator', choice(
        seq(lhs, '=', field('rhs', $._expression)),
        seq(field('lhs', $.assign_call), '=', choice(splat, seq('(', splat, ')'))),
      ))
    },

    const_assign: $ => {
      const lhs = field('lhs', $.constant)
      const type = field('type', seq($._type_field_separator, $._bare_type))
      const rhs = field('rhs', choice($._expression, $._control_transfer, $._non_inline_statement))

      return prec.right('assignment_operator', seq(
        lhs, optional(type), '=', rhs,
      ))
    },

    // This is only relevant for enum statements
    class_var_assign: $ => {
      const lhs = field('lhs', $.class_var)
      const rhs = field('rhs', $._statement)

      return prec.right('assignment_operator', seq(
        lhs, '=', rhs,
      ))
    },

    operator_assign: $ => {
      // https://crystal-lang.org/reference/1.5/syntax_and_semantics/operators.html#combined-assignments
      const operator = token(choice(
        '+=',
        '&+=',
        '-=',
        '&-=',
        '*=',
        '&*=',
        '/=',
        '//=',
        '%=',
        '|=',
        '&=',
        '^=',
        '**=',
        '<<=',
        '>>=',
        '||=',
        '&&=',
      ))

      const lhs = field('lhs', choice(
        $.identifier,
        $.instance_var,
        $.class_var,
        $.macro_var,
        $.assign_call,
        $.index_call,
        alias($.index_operator, $.index_call),
      ))
      const rhs = field('rhs', $._expression)

      return prec('assignment_operator', seq(
        lhs, alias(operator, $.operator), rhs,
      ))
    },

    lhs_splat: $ => seq('*', choice(
      $.underscore,
      $.identifier,
      $.instance_var,
      $.class_var,
      $.macro_var,
      $.assign_call,
      $.index_call,
      alias($.index_operator, $.index_call),
    )),

    multi_assign: $ => {
      const lhs_basic = choice(
        $.underscore,
        $.identifier,
        $.instance_var,
        $.class_var,
        $.macro_var,
        $.assign_call,
        $.index_call,
        alias($.index_operator, $.index_call),
      )
      const lhs_splat = field('lhs', alias($.lhs_splat, $.splat))
      const lhs = field('lhs', choice(lhs_basic, alias($.lhs_splat, $.splat)))
      const multi_lhs = seq(repeat1(seq(lhs, ',')), lhs)

      const rhs = field('rhs', $._expression)
      const multi_rhs = seq(repeat1(seq(rhs, ',')), rhs)

      return choice(
        seq(lhs_splat, '=', rhs),
        seq(multi_lhs, '=', rhs),
        seq(lhs_splat, '=', multi_rhs),
        seq(multi_lhs, '=', multi_rhs),
      )
    },

    uninitialized_assign: $ => {
      return seq(
        field('lhs', choice($.identifier, $.instance_var, $.class_var, $.global_var, $.macro_var)),
        '=',
        field('rhs', $.uninitialized_var),
      )
    },

    uninitialized_var: $ => seq('uninitialized', $._bare_type),

    type_declaration: $ => {
      const variable = field('var', choice(
        $.identifier,
        alias($.nil, $.identifier),
        alias($.identifier_method_call, $.identifier),
        alias($._keyword_type_name, $.identifier),
        $.instance_var,
        $.class_var,
        $.macro_var,
      ))
      const type = field('type', $._bare_type)
      const value = field('value', $._expression)

      return prec('assignment_operator', seq(
        variable,
        ':',
        token.immediate(/\s/),
        type,
        optional(seq(
          '=',
          value,
        )),
      ))
    },

    alias: $ => seq(
      'alias',
      field('name', $.constant),
      '=',
      field('type', $._bare_type),
    ),

    block_body_param: $ => field('name', choice($.identifier, $.underscore)),

    block_body_splat_param: $ => seq(
      '*',
      field('name', choice($.identifier, $.underscore)),
    ),

    _block_body_nested_param: $ => {
      const param = choice(
        alias($.block_body_param, $.param),
        alias($.block_body_splat_param, $.splat_param),
        $._block_body_nested_param,
      )

      return seq(
        '(',
        param,
        repeat(seq(',', param)),
        optional(','),
        ')',
      )
    },

    block_param_list: $ => {
      const param = choice(
        alias($.block_body_param, $.param),
        alias($.block_body_splat_param, $.splat_param),
        $._block_body_nested_param,
      )

      return seq(
        param,
        repeat(seq(',', param)),
        optional(','),
      )
    },

    _block_params: $ => seq('|', field('params', alias($.block_param_list, $.param_list)), '|'),

    do_end_block: $ => seq('do', optional($._block_params), $._exception_handled_block_end),

    brace_block: $ => seq(
      alias($._start_of_brace_block, '{'),
      optional($._block_params),
      field('body', optional(alias($._statements, $.expressions))),
      '}',
    ),

    block_argument: $ => {
      return prec('block_ampersand', seq(
        alias($._block_ampersand, '&'),
        choice(
          $._expression,
          $._implicit_object_call,
          alias($.implicit_object_assign, $.assign),
        ),
      ))
    },

    begin: $ => seq(
      'begin',
      optional($._terminator),
      $._exception_handled_block_end,
    ),

    _exception_handled_block_end: $ => seq(
      field('body', optional(alias($._statements, $.expressions))),
      optional($._rescue_else_ensure),
      'end',
    ),

    rescue: $ => {
      const rescue_variable = field('variable', $.identifier)
      const rescue_type = field('type', $._bare_type)
      const rescue_body = field('body', seq(optional(alias($._statements, $.expressions))))

      return seq(
        alias($._regular_rescue_keyword, 'rescue'),
        optional(choice(
          seq(rescue_variable, alias(/:\s/, ':'), rescue_type),
          rescue_variable,
          rescue_type,
        )),
        $._terminator,
        rescue_body,
      )
    },

    ensure: $ => seq(
      alias($._regular_ensure_keyword, 'ensure'),
      field('body', optional(alias($._statements, $.expressions))),
    ),

    modifier_rescue: $ => seq(
      $._statement,
      alias($._modifier_rescue_keyword, 'rescue'),
      field('rescue', choice($._expression, $._control_transfer)),
    ),

    modifier_ensure: $ => seq(
      $._statement,
      alias($._modifier_ensure_keyword, 'ensure'),
      field('ensure', $._expression),
    ),

    // A block modifier clause containing least one of `rescue`, `else`, or `ensure`.
    // Split to its own rule as a performance improvement.
    _rescue_else_ensure: $ => {
      return choice(
        seq(
          field('rescue', repeat1($.rescue)),
          field('else', optional($.else)),
          field('ensure', optional($.ensure)),
        ),
        seq(
          field('rescue', repeat($.rescue)),
          field('else', $.else),
          field('ensure', optional($.ensure)),
        ),
        seq(
          field('rescue', repeat($.rescue)),
          field('else', optional($.else)),
          field('ensure', $.ensure),
        ),
      )
    },


    _conditional_head: $ => seq(field('cond', $._expression), $._terminator),

    _loop_tail: $ => seq(
      $._conditional_head,
      field('body', optional(alias($._statements, $.expressions))),
      'end',
    ),

    while: $ => seq('while', $._loop_tail),

    until: $ => seq('until', $._loop_tail),

    _if_branch: $ => seq(
      $._conditional_head,
      optional(field('then', $.then)),
      optional(field('else', choice($.elsif, $.else))),
    ),

    if: $ => seq(alias($._regular_if_keyword, 'if'), $._if_branch, 'end'),

    unless: $ => seq(
      alias($._regular_unless_keyword, 'unless'),
      $._conditional_head,
      optional(field('then', $.then)),
      optional(field('else', $.else)),
      'end',
    ),

    then: $ => seq($._statements),

    elsif: $ => seq('elsif', $._if_branch),

    else: $ => seq(
      'else',
      field('body', seq(optional(alias($._statements, $.expressions)))),
    ),

    conditional: $ => prec.right('ternary_operator', seq(
      field('cond', $._expression),
      '?',
      field('then', choice($._expression, $._control_transfer)),
      ':',
      field('else', choice($._expression, $._control_transfer)),
    )),

    modifier_if: $ => seq(
      field('then', $._statement),
      alias($._modifier_if_keyword, 'if'),
      field('cond', $._expression),
    ),

    modifier_unless: $ => seq(
      field('then', $._statement),
      alias($._modifier_unless_keyword, 'unless'),
      field('cond', $._expression),
    ),

    require: $ => seq('require', $.string),

    when: $ => {
      const cond = field('cond', choice(
        $._expression,
        $._implicit_object_call,
        alias($.implicit_object_tuple, $.tuple),
      ))

      return seq(
        'when',
        cond,
        repeat(seq(',', cond)),
        choice('then', $._terminator),
        field('body', seq(optional(alias($._statements, $.expressions)))),
      )
    },

    _case_head: $ => seq('case', repeat(';')),
    _case_condition: $ => seq(field('cond', $._expression), repeat(';')),
    _when_clauses: $ => seq(repeat($.when), optional($.else), 'end'),

    case: $ => seq($._case_head, optional($._case_condition), $._when_clauses),

    select: $ => seq('select', repeat(';'), $._when_clauses),

    in: $ => {
      const cond = field('cond', choice(
        $._expression,
        $._implicit_object_call,
        alias($.implicit_object_tuple, $.tuple),
      ))

      return seq(
        'in',
        cond,
        repeat(seq(',', cond)),
        choice('then', $._terminator),
        field('body', seq(optional(alias($._statements, $.expressions)))),
      )
    },

    exhaustive_case: $ => seq($._case_head, $._case_condition, repeat1($.in), 'end'),

    asm: $ => seq(
      'asm',
      '(',
      field('text', $.string),
      optional($._asm_outputs),
      ')',
    ),

    // Each field is split to a separate rule to optimize tree-sitter parser size
    _asm_outputs: $ => seq(
      ':',
      optional(field('outputs', $.asm_operands)),
      optional($._asm_inputs),
    ),

    _asm_inputs: $ => seq(
      ':',
      optional(field('inputs', $.asm_operands)),
      optional($._asm_clobbers),
    ),

    _asm_clobbers: $ => seq(
      ':',
      optional(field('clobbers', $.asm_clobbers)),
      optional($._asm_options),
    ),

    _asm_options: $ => seq(
      ':',
      optional(field('options', $.asm_options)),
    ),

    asm_operands: $ => seq(
      $.asm_operand,
      repeat(seq(',', $.asm_operand)),
    ),

    asm_operand: $ => seq(
      field('constraint', $.string),
      '(',
      field('expression', $._expression),
      ')',
    ),

    asm_clobbers: $ => seq(
      $.string,
      repeat(seq(',', $.string)),
    ),

    asm_options: $ => seq(
      $.string,
      repeat(seq(',', $.string)),
    ),

    loc_pragma_push: $ => token(prec(1, '#<loc:push>')),
    loc_pragma_pop: $ => token(prec(1, '#<loc:pop>')),
    loc_pragma_location: $ => token(prec(1, seq(
      '#<loc:"',
      optional(/[^"]+/),
      '",',
      optional(/[0-9]+/),
      seq(',', optional(/[0-9]+/)),
      '>',
    ))),
  },
})
