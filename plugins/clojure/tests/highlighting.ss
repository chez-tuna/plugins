(import (tuna) (test) (clojure) (treesit-install-test installed))

(test "Clojure is coloured by nvim-treesitter's queries once its grammar is built"
  (treesit-install-test/installed:runs-become clojure:mode
    "(ns app.core\n  (:require [clojure.string :as str]))\n\n;; Greets.\n(defn greet\n  \"Says hi.\"\n  [name]\n  (str \"hi \" name \\! 42 :done nil true))\n"
    '(("ns" keyword.import) (":require" string.special.symbol) ("clojure.string" type) (":as" string.special.symbol)
      ("str" function.builtin) (";; Greets.\n" comment) ("defn" keyword.function) ("greet" function) ("\"Says hi.\"" string)
      ("name" function.builtin) ("str" function.builtin) ("\"hi \"" string) ("name" function.builtin) ("\\!" character)
      ("42" number) (":done" string.special.symbol) ("nil" constant.builtin) ("true" boolean))))
