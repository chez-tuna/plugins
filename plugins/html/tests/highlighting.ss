(import (tuna) (test) (html) (treesit-install-test installed))

(test "HTML is coloured by nvim-treesitter's queries once its grammar is built"
  (treesit-install-test/installed:runs-become html:mode
    "<!DOCTYPE html>\n<html lang=\"en\">\n<!-- Page. -->\n<body>\n  <a href='/x' class=\"y\">Don't &amp; go</a>\n  <br/>\n</body>\n</html>\n"
    '(("<!" (tag.delimiter constant)) ("DOCTYPE html" constant) (">" (tag.delimiter constant)) ("<" tag.delimiter) ("html" tag)
      ("lang" tag.attribute) ("\"en\"" string) (">" tag.delimiter) ("<!-- Page. -->" comment) ("<" tag.delimiter)
      ("body" tag) (">" tag.delimiter) ("<" tag.delimiter) ("a" tag) ("href" tag.attribute) ("'" string)
      ("/x" (string.special.url string)) ("'" string) ("class" tag.attribute) ("\"y\"" string) (">" tag.delimiter)
      ("Don't" markup.link.label) ("&amp;" character.special) ("go" markup.link.label) ("</" tag.delimiter) ("a" tag)
      (">" tag.delimiter) ("<" tag.delimiter) ("br" tag) ("/>" tag.delimiter) ("</" tag.delimiter) ("body" tag)
      (">" tag.delimiter) ("</" tag.delimiter) ("html" tag) (">" tag.delimiter))))
