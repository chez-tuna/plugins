(import (tuna) (test) (cpp) (treesit-install-test installed))

(test "C++ is coloured by nvim-treesitter's queries, which extend C's, once its grammar is built"
  (treesit-install-test/installed:runs-become cpp:mode
    "#include <string>\n\nnamespace app {\n// A name.\nclass Name {\npublic:\n  std::string text = \"x\";\n  bool empty() const { return text.empty(); }\n};\n}\n"
    '(("#include" keyword.import) ("<string>" string) ("namespace" keyword.type) ("// A name." comment)
      ("class" keyword.type) ("Name" type) ("public" keyword.modifier) ("string" type) ("\"x\"" string)
      ("bool" type.builtin) ("empty" function.method) ("const" keyword.modifier) ("return" keyword.return))))
