#!tuna
(import (languages) (modes) (prog) (hooks) (tables))

(tables:define-table keymap "Keys in Clojure buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on clojure:mode.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "Clojure")
  (keymap keymap)
  (hook mode-hook))

(languages:define-grammar clojure
  (git "https://github.com/sogaiu/tree-sitter-clojure" "e43eff80d17cf34852dcd92ca5e6986d23a7040f"))

(languages:define-language "clojure"
  (mode mode)
  (file-names "clj" "cljs" "cljc" "cljd" "edn" "bb")
  (interpreters "bb")
  (grammar clojure)
  (line-comments (";"))
  (strings ("\"" "\"" (escape #\\)))
  (brackets ("(" ")") ("[" "]") ("{" "}"))
  (symbol-characters "*+!-_'?<>=/.:#&%$|"))
