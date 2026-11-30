(import (tuna) (test) (rust) (treesit-install-test installed))

(test "Rust is coloured by nvim-treesitter's queries once its grammar is built"
  (treesit-install-test/installed:runs-become rust:mode
    "use std::fmt;\n\n/// A point.\nstruct Point<'a> { name: &'a str }\n\nfn main() {\n    let c = 'x';\n    println!(\"{}\", 1);\n}\n"
    '(("use" keyword.import) ("//" comment.documentation) ("/" (comment.documentation comment.documentation))
      (" A point.\n" comment.documentation) ("struct" keyword.type) ("Point" type) ("'" keyword.modifier) ("a" attribute)
      ("'" keyword.modifier) ("a" attribute) ("str" type.builtin) ("fn" keyword.function) ("main" function) ("let" keyword)
      ("'x'" character) ("println!" function.macro) ("\"{}\"" string) ("1" number))))
