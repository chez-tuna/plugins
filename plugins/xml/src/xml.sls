#!tuna
(import (languages) (modes) (prog) (hooks) (tables))

(tables:define-table keymap "Keys in XML buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on xml:mode.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "XML")
  (keymap keymap)
  (hook mode-hook))

(languages:define-grammar xml
  (git "https://github.com/tree-sitter-grammars/tree-sitter-xml" "5000ae8f22d11fbe93939b05c1e37cf21117162d" "xml"))

;; Quotes delimit attribute values, but the same characters stand alone in
;; a document's text: an apostrophe after a letter, as in don't, opens
;; nothing, and a quote left open ends with its line. A CDATA section's
;; brackets are text, as a string's are.
(languages:define-language "xml"
  (mode mode)
  (file-names "xml" "xsd" "xsl" "xslt" "svg" "rss" "atom" "plist" "csproj" "fsproj" "vbproj" "props" "targets"
              "gpx" "kml" "opml" "wsdl" "xaml" "xliff" "xlf" "ui" "glade")
  (grammar xml)
  (block-comments ("<!--" "-->"))
  (strings ("<![CDATA[" "]]>") ("\"" "\"" line-bound) ("'" "'" word-start line-bound))
  (brackets ("<" ">"))
  (symbol-characters "-_:."))
