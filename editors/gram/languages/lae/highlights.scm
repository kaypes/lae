[
  (line_comment)
  (block_comment)
] @comment

(string) @string
(escape_sequence) @string.escape
(number) @number

[
  (boolean)
  (null)
] @constant.builtin

[
  (keyword)
  "func"
  "registro"
  "const"
] @keyword

(logical_operator) @keyword.operator

[
  (operator)
  "->"
] @operator

[
  "("
  ")"
  "["
  "]"
  "{"
  "}"
] @punctuation.bracket

(punctuation) @punctuation.delimiter

(function_declaration
  name: (identifier) @function)

(record_declaration
  name: (identifier) @type)

(const_declaration
  name: (identifier) @constant)

(field_access
  field: (identifier) @property)

(call_expression
  function: (identifier) @function)

((identifier) @type.builtin
  (#any-of? @type.builtin "Num" "Bool" "String"))

((identifier) @function.builtin
  (#any-of? @function.builtin "imprima" "afirme" "tamanho" "adicionar" "inserir" "remover" "aleatorio"))
