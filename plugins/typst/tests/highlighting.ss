(import (tuna) (test) (typst) (treesit-install-test installed))

(test "Typst is coloured by nvim-treesitter's queries once its grammar is built"
  (treesit-install-test/installed:runs-become typst:mode
    "#set page(width: 10cm)\n\n= Title\n\nSome *bold* text, `code` and $x^2$. // note\n\n#let name = \"Jay\"\n"
    '(("#" punctuation.special) ("set" keyword) ("10cm" number) ("=" (markup.heading.1 markup.heading.1))
      (" Title" markup.heading.1) ("*bold*" markup.strong) ("`code`" markup.raw) ("$x^" markup.math)
      ("2" (number markup.math)) ("$" markup.math) ("// note" comment) ("#" punctuation.special) ("let" keyword)
      ("name" constant) ("\"Jay\"" string))))
