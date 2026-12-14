/// <reference types="tree-sitter-cli/dsl" />

module.exports = grammar({
  name: "lae",

  extras: ($) => [
    /[ \t\r\n]/,
    $.line_comment,
    $.block_comment,
  ],

  externals: ($) => [
    $.block_comment,
  ],

  word: ($) => $.identifier,

  rules: {
    source_file: ($) => repeat($._item),

    _item: ($) =>
      choice(
        $.function_declaration,
        $.record_declaration,
        $.const_declaration,
        $.field_access,
        $.call_expression,
        $.block,
        $.parenthesized,
        $.bracketed,
        $.keyword,
        $.logical_operator,
        $.boolean,
        $.null,
        $.string,
        $.number,
        $.operator,
        $.punctuation,
        $.identifier,
      ),

    block: ($) => seq("{", repeat($._item), "}"),

    parenthesized: ($) => seq("(", repeat($._item), ")"),

    bracketed: ($) => seq("[", repeat($._item), "]"),

    function_declaration: ($) =>
      prec(
        2,
        seq(
          "func",
          field("name", $.identifier),
        ),
      ),

    record_declaration: ($) =>
      prec(
        2,
        seq(
          "registro",
          field("name", $.identifier),
        ),
      ),

    const_declaration: ($) =>
      prec(
        2,
        seq(
          "const",
          field("name", $.identifier),
        ),
      ),

    field_access: ($) =>
      prec(
        2,
        seq(
          "->",
          field("field", $.identifier),
        ),
      ),

    call_expression: ($) =>
      prec(
        1,
        seq(
          field("function", $.identifier),
          $.parenthesized,
        ),
      ),

    keyword: (_) =>
      choice(
        "func",
        "registro",
        "const",
        "se",
        "senao",
        "enquanto",
        "para",
        "em",
        "passo",
        "retorna",
        "pare",
        "continue",
      ),

    logical_operator: (_) => choice("e", "ou", "nega"),

    boolean: (_) => choice("verdadeiro", "falso"),

    null: (_) => "nulo",

    string: ($) =>
      seq(
        '"',
        repeat(
          choice(
            $.escape_sequence,
            /[^"\\\r\n]+/,
          ),
        ),
        '"',
      ),

    escape_sequence: (_) => /\\./,

    number: (_) => /[0-9]+(?:\.[0-9]+)?/,

    operator: (_) =>
      choice(
        "->",
        "..",
        "//=",
        "//",
        "+=",
        "-=",
        "*=",
        "/=",
        "%=",
        "==",
        "!=",
        "<=",
        ">=",
        "+",
        "-",
        "*",
        "/",
        "%",
        "<",
        ">",
        "=",
        "&",
      ),

    punctuation: (_) => choice(",", ":"),

    line_comment: (_) => token(prec(-1, /#[^\r\n]*/)),

    identifier: (_) => /[\p{L}\p{Nl}_][\p{L}\p{Nl}\p{Nd}_]*/u,
  },
});
