(import (tuna) (test) (javascript) (treesit-install-test installed))

(test "JavaScript and JSX are coloured by nvim-treesitter's queries once the grammar is built"
  (treesit-install-test/installed:runs-become javascript:mode
    "import fs from \"fs\";\n\n// Greets.\nexport function greet(name) {\n  const n = 1;\n  return `hi ${name}`;\n}\nconst el = <div className=\"a\">{greet(1)}</div>;\n"
    '(("import" keyword.import) ("from" keyword.import) ("\"fs\"" string) ("// Greets." comment) ("export" keyword.import)
      ("function" keyword.function) ("greet" function) ("name" variable.parameter) ("const" keyword) ("1" number)
      ("return" keyword.return) ("`hi " string) ("${" punctuation.special) ("}" punctuation.special) ("`" string)
      ("const" keyword) ("<" tag.delimiter) ("div" tag.builtin) ("className" tag.attribute) ("\"a\"" string)
      (">" tag.delimiter) ("1" number) ("</" tag.delimiter) ("div" tag.builtin) (">" tag.delimiter))))
