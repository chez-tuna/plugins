(import (tuna) (test) (gitignore) (treesit-install-test installed))

(test "gitignore files are coloured by nvim-treesitter's queries once their grammar is built"
  (treesit-install-test/installed:runs-become gitignore:mode "# Build output.\n/build/\n*.o\n!keep.o\nlogs/**/[a-z]*.log\n"
    '(("# Build output." comment) ("build" string.special.path) ("*" character.special) (".o" string.special.path)
      ("!" punctuation.special) ("keep.o" string.special.path) ("logs" string.special.path) ("**" character.special)
      ("a" constant) ("z" constant) ("*" character.special) (".log" string.special.path))))
