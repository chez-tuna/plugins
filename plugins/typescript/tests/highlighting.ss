(import (tuna) (test) (typescript) (treesit-install-test installed))

(test "TypeScript is coloured by nvim-treesitter's queries once its grammar is built"
  (treesit-install-test/installed:runs-become typescript:mode
    "interface Point { x: number; }\n\n/** Doubles. */\nexport const double = (p: Point): number => p.x * 2;\nlet s: string = 'a';\n"
    '(("interface" keyword.type) ("Point" type) ("number" type.builtin) ("/** Doubles. */" comment.documentation)
      ("export" keyword.import) ("const" keyword) ("double" function) ("p" variable.parameter) ("Point" type)
      ("number" type.builtin) ("2" number) ("let" keyword) ("string" type.builtin) ("'a'" string))))

(test "TSX is coloured by nvim-treesitter's queries once its grammar is built"
  (treesit-install-test/installed:runs-become typescript:tsx-mode
    "type Props = { name: string };\nexport function Hi({ name }: Props) {\n  return <p className=\"hi\">Hi {name}</p>;\n}\n"
    '(("type" keyword) ("Props" type) ("string" type.builtin) ("export" keyword.import) ("function" keyword.function)
      ("Hi" function) ("name" variable.parameter) ("Props" type) ("return" keyword.return) ("<" tag.delimiter)
      ("p" tag.builtin) ("className" tag.attribute) ("\"hi\"" string) (">" tag.delimiter) ("</" tag.delimiter)
      ("p" tag.builtin) (">" tag.delimiter))))
