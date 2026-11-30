#!tuna
(import (languages) (modes) (prog) (hooks) (tables))

(tables:define-table keymap "Keys in HTML buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on html:mode.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "HTML")
  (keymap keymap)
  (hook mode-hook))

(languages:define-grammar html
  (git "https://github.com/tree-sitter/tree-sitter-html" "73a3947324f6efddf9e17c0ea58d454843590cc0"))

;; Quotes delimit attribute values, but the same characters stand alone in
;; a page's text: an apostrophe after a letter, as in don't, opens
;; nothing, and a quote left open ends with its line.
(languages:define-language "html"
  (mode mode)
  (file-names "html" "htm" "xhtml" "shtml")
  (grammar html)
  (block-comments ("<!--" "-->"))
  (strings ("\"" "\"" line-bound) ("'" "'" word-start line-bound))
  (brackets ("<" ">") ("(" ")") ("[" "]") ("{" "}"))
  (symbol-characters "-_:."))
