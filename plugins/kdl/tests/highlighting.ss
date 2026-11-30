(import (tuna) (test) (kdl) (treesit-install-test installed))

(test "KDL is coloured by nvim-treesitter's queries once its grammar is built"
  (treesit-install-test/installed:runs-become kdl:mode
    "// Layout.\nlayout {\n    gaps 16\n    focus-ring enable=#true width=4 {\n        active-color \"#7fc8ff\"\n    }\n    /- off \"x\"\n}\n"
    '(("// Layout.\n" comment) ("layout" tag) ("gaps" tag) ("16" number) ("focus-ring" tag) ("enable" property)
      ("#true" boolean) ("width" property) ("4" number) ("active-color" tag) ("\"" string) ("#7fc8ff" (string string))
      ("\"" string) ("/- " comment) ("off" tag) ("\"" string) ("x" (string string)) ("\"" string))))
