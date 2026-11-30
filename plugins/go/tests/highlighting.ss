(import (tuna) (test) (go) (treesit-install-test installed))

(test "Go is coloured by nvim-treesitter's queries once its grammar is built"
  (treesit-install-test/installed:runs-become go:mode
    "package main\n\nimport \"fmt\"\n\n// Run says hi.\nfunc Run(n int) string {\n\tif n > 0 {\n\t\treturn fmt.Sprint(n)\n\t}\n\treturn \"hi\"\n}\n"
    '(("package" keyword.import) ("import" keyword.import) ("\"fmt\"" string) ("// Run says hi." comment.documentation)
      ("func" keyword.function) ("Run" function) ("n" variable.parameter) ("int" type.builtin) ("string" type.builtin)
      ("if" keyword.conditional) ("0" number) ("return" keyword.return) ("return" keyword.return) ("\"hi\"" string))))

(test "go.mod is coloured once its grammar is built"
  (treesit-install-test/installed:runs-become go:mod-mode "module example.com/m\n\ngo 1.22\n\nrequire example.com/x v1.2.3\n"
    '(("module" keyword) ("example.com/m" string.special.url) ("go" keyword) ("1.22" string.special) ("require" keyword)
      ("example.com/x" string.special.url) ("v1.2.3" string.special))))

(test "go.work is coloured once its grammar is built"
  (treesit-install-test/installed:runs-become go:work-mode "go 1.22\n\nuse ./a\n"
    '(("go" keyword) ("1.22" string) ("use" keyword))))
