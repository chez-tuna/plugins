(import (tuna) (test) (c) (treesit-install-test installed))

(test "C is coloured by nvim-treesitter's queries once its grammar is built"
  (treesit-install-test/installed:runs-become c:mode
    "#include <stdio.h>\n\n/* Says hi. */\nint main(void) {\n  char c = 'x';\n  printf(\"hi %c\\n\", c);\n  return 0;\n}\n"
    '(("#include" keyword.import) ("<stdio.h>" string) ("/* Says hi. */" comment) ("int" type.builtin) ("main" function)
      ("void" type.builtin) ("char" type.builtin) ("'x'" character) ("\"hi %c" string) ("\\n" (string.escape string))
      ("\"" string) ("return" keyword.return) ("0" number))))
