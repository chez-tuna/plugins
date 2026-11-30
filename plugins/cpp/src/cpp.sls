#!tuna
(import (languages) (modes) (prog) (hooks) (tables))

(tables:define-table keymap "Keys in C++ buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on cpp:mode.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "C++")
  (keymap keymap)
  (hook mode-hook))

(languages:define-grammar cpp
  (git "https://github.com/tree-sitter/tree-sitter-cpp" "c009222808634c1014f82438d4883753516a2c24"))

(languages:define-language "cpp"
  (mode mode)
  (file-names "cc" "hh" "cpp" "hpp" "cxx" "hxx" "c++" "h++" "C" "H" "ii" "ipp" "tpp" "inl" "ixx" "cppm")
  (grammar cpp)
  (line-comments ("//"))
  (block-comments ("/*" "*/"))
  (strings ("\"" "\"" (escape #\\) line-bound) ("'" "'" (escape #\\) line-bound))
  (brackets ("(" ")") ("[" "]") ("{" "}"))
  (symbol-characters "_"))
