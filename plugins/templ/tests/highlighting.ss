(import (tuna) (test) (templ) (treesit-install-test installed))

(test "templ is coloured by nvim-treesitter's queries, which extend Go's, once its grammar is built"
  (treesit-install-test/installed:runs-become templ:mode
    "package views\n\n// Hello greets.\ntempl Hello(name string) {\n\t<div class=\"greet\">Hello, { name }! Don't go.</div>\n\tif name == \"\" {\n\t\t<p>none</p>\n\t}\n}\n"
    '(("package" keyword.import) ("// Hello greets." comment) ("templ" keyword) ("Hello" function) ("name" variable.parameter)
      ("string" type.builtin) ("<" (tag.delimiter tag)) ("div " tag) ("class" (tag.attribute tag)) ("=" tag)
      ("\"greet\"" (string tag)) (">" (tag.delimiter tag)) ("Hello, " string.special) ("{ name }" function.method)
      ("! Don't go." string.special) ("</" (tag.delimiter tag)) ("div" tag) (">" (tag.delimiter tag))
      ("if" keyword.conditional) ("\"\"" string) ("<" (tag.delimiter tag)) ("p" tag) (">" (tag.delimiter tag))
      ("none" string.special) ("</" (tag.delimiter tag)) ("p" tag) (">" (tag.delimiter tag)))))
