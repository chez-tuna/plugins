(import (tuna) (test) (gitattributes) (treesit-install-test installed))

(test "gitattributes files are coloured by nvim-treesitter's queries once their grammar is built"
  (treesit-install-test/installed:runs-become gitattributes:mode
    "# Line endings.\n* text=auto\n*.png binary\n*.sh eol=lf -diff\n\"a b.txt\" filter=lfs\n"
    '(("# Line endings." comment) ("*" character.special) ("text" variable.builtin) ("auto" string) ("*" character.special)
      ("binary" variable.builtin) ("*" character.special) ("eol" variable.builtin) ("lf" string) ("diff" variable.builtin)
      ("\"" punctuation.special) ("\"" punctuation.special) ("filter" variable.builtin) ("lfs" string))))
