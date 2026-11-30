(import (tuna) (test) (test-user) (clojure) (languages) (modes) (prog) (auto-mode) (syntax) (buffers) (document) (tables) (options)
        (comment) (strict-balance) (lsp) (treesit-test) (syntax-test) (sexp-test scene))

(define (in-clojure marked keys)
  (sexp-test/scene:show-in! clojure:mode marked)
  (test-user:press! keys)
  (sexp-test/scene:shown))

(define (lexemes text)
  (map (lambda (l) (list (syntax:lexeme-class l) (document:text (document:from-datum text) (syntax:lexeme-start l) (syntax:lexeme-end l))))
       (vector->list ((syntax:lexer clojure:mode) (document:from-datum text)))))

(test "clojure:mode derives from prog:mode, with the lighter Clojure, and edits the language clojure"
  (check-equal? (list clojure:mode prog:mode) (modes:ancestry clojure:mode))
  (check-equal? '("Clojure" "clojure") (list (modes:lighter clojure:mode) (languages:of clojure:mode))))

(test "the mode is chosen for Clojure, ClojureScript, ClojureDart, EDN and babashka files, and a #! line naming bb"
  (let ([b (buffers:make (buffers:free-name "n") "")])
    (check-equal? (make-list 6 clojure:mode)
                  (map (lambda (name) (auto-mode:by-file-name b name))
                       '("/p/core.clj" "/p/app.cljs" "/p/x.cljc" "/p/x.cljd" "/p/deps.edn" "/p/tasks.bb"))))
  (check-equal? clojure:mode (auto-mode:by-interpreter (buffers:make (buffers:free-name "s") "#!/usr/bin/env bb\n") "s")))

(test "the grammar is tree-sitter-clojure at the revision nvim-treesitter's queries were written for"
  (let-values ([(url revision) (treesit-test:nvim-treesitter-pin "clojure")])
    (check-equal? (list "clojure" url revision)
                  (list (languages:grammar-name clojure:clojure) (languages:grammar-url clojure:clojure)
                        (languages:grammar-commit clojure:clojure)))))

(test "lists, vectors and maps are brackets; ; starts a comment; a string takes escapes and runs across lines"
  (check-equal? '((open "(") (atom "f") (open "[") (atom "x") (close "]") (open "{") (atom ":a") (string "\"b\\\"\nc\"") (close "}")
                  (close ")") (comment "; d"))
                (lexemes "(f [x] {:a \"b\\\"\nc\"}) ; d")))

(test "the sexp commands read those brackets: C-M-f moves over a form, a vector or a map"
  (check-equal? "(defn f [x] {:a x})| y" (in-clojure "|(defn f [x] {:a x}) y" "C-M-f"))
  (check-equal? "(defn f [x]| {:a x})" (in-clojure "(defn f |[x] {:a x})" "C-M-f"))
  (check-equal? "(defn f [x] {:a x}|)" (in-clojure "(defn f [x] |{:a x})" "C-M-f")))

(test "with strict-balance on, an opening brace inserts its pair, as in Lisp"
  (let ([b (sexp-test/scene:show-in! clojure:mode "(f |)")])
    (buffers:with-buffer b (options:set-local! strict-balance:mode #t))
    (test-user:press! "{")
    (check-equal? "(f {|})" (sexp-test/scene:shown))))

(test "symbols hold Clojure's punctuation, so the symbol at point is a whole qualified name or keyword"
  (let ([b (buffers:make (buffers:free-name "s.clj") "(str/join :as-of x->y?)")])
    (modes:set-major-mode clojure:mode b)
    (check-equal? '("str/join" ":as-of" "x->y?")
                  (map (lambda (p) (call-with-values (lambda () (syntax:symbol-bounds b p))
                                     (lambda (s e) (syntax-test:between b s e))))
                       (list (syntax-test:after b "str/j") (syntax-test:after b ":as") (syntax-test:after b "x-"))))))

(test "M-; on an empty line writes a ; comment"
  (check-equal? "(ns a)\n; |" (in-clojure "(ns a)\n|" "M-;")))

(test "clojure-lsp serves Clojure"
  (check-equal? (list lsp:clojure-lsp) (tables:ref lsp:language-servers "clojure" #f)))
