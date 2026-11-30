#!tuna
(import (languages) (modes) (prog) (hooks) (tables))

(tables:define-table keymap "Keys in SQL buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on sql:mode.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "SQL")
  (keymap keymap)
  (hook mode-hook))

(languages:define-grammar sql
  (git "https://github.com/derekstride/tree-sitter-sql" "2d088525f3f986108d969dab526a0d7129281e24"))

(languages:define-language "sql"
  (mode mode)
  (file-names "sql")
  (grammar sql)
  (line-comments ("--"))
  (block-comments ("/*" "*/"))
  (strings ("'" "'") ("\"" "\""))
  (brackets ("(" ")"))
  (symbol-characters "_"))
