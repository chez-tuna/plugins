(import (tuna) (test) (nix) (treesit-install-test installed))

(test "Nix is coloured by nvim-treesitter's queries once its grammar is built"
  (treesit-install-test/installed:runs-become nix:mode
    "# Packages.\n{ pkgs, ... }:\nlet\n  name = \"x-${pkgs.hello.version}\";\n  script = ''\n    echo hi\n  '';\nin {\n  home.packages = [ pkgs.gopls ];\n  enable = true;\n}\n"
    '(("# Packages." comment) ("pkgs" variable.parameter) ("..." variable.parameter.builtin) ("let" keyword) ("\"x-" string)
      ("${" punctuation.special) ("}" punctuation.special) ("\"" string) ("''\n    echo hi\n  ''" string) ("in" keyword)
      ("true" boolean))))
