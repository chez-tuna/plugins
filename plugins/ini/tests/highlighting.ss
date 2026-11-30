(import (tuna) (test) (ini) (treesit-install-test installed))

(test "INI is coloured by nvim-treesitter's queries once its grammar is built"
  (treesit-install-test/installed:runs-become ini:mode "; Settings.\n[core]\nname = tuna\n# A path.\npath = \"/tmp/x\"\n"
    '(("; Settings.\n" comment) ("core" markup.heading) ("name" property) (" tuna" string) ("# A path.\n" comment)
      ("path" property) (" \"/tmp/x\"" string))))
