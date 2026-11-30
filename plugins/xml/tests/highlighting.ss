(import (tuna) (test) (xml) (treesit-install-test installed))

(test "XML is coloured by nvim-treesitter's queries once its grammar is built"
  (treesit-install-test/installed:runs-become xml:mode
    "<?xml version=\"1.0\"?>\n<!-- Feed. -->\n<rss version='2.0'>\n  <title>Don't &amp; go</title>\n  <![CDATA[raw <b>]]>\n</rss>\n"
    '(("<?" tag.delimiter) ("xml" keyword.directive) ("version" tag.attribute) ("1.0" number) ("?>" tag.delimiter)
      ("<!-- Feed. -->" comment) ("<" tag.delimiter) ("rss" tag) ("version" tag.attribute) ("'2.0'" string)
      (">" tag.delimiter) ("<" tag.delimiter) ("title" tag) (">" tag.delimiter) ("&amp;" constant.builtin)
      ("</" tag.delimiter) ("title" tag) (">" tag.delimiter) ("raw <b>" markup.raw) ("</" tag.delimiter) ("rss" tag)
      (">" tag.delimiter))))
