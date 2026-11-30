(import (tuna) (test) (test-user) (hcl) (languages) (modes) (prog) (auto-mode) (syntax) (buffers) (document) (tables) (comment)
        (lsp) (treesit-test) (sexp-test scene))

(define (lexemes mode text)
  (map (lambda (l) (list (syntax:lexeme-class l) (document:text (document:from-datum text) (syntax:lexeme-start l) (syntax:lexeme-end l))))
       (vector->list ((syntax:lexer mode) (document:from-datum text)))))

(test "hcl:mode edits HCL, its child terraform-mode Terraform, and terraform-vars-mode, below that, Terraform's variable files"
  (check-equal? (list hcl:mode prog:mode) (modes:ancestry hcl:mode))
  (check-equal? (list hcl:terraform-mode hcl:mode prog:mode) (modes:ancestry hcl:terraform-mode))
  (check-equal? (list hcl:terraform-vars-mode hcl:terraform-mode hcl:mode prog:mode) (modes:ancestry hcl:terraform-vars-mode))
  (check-equal? '("HCL" "hcl" "Terraform" "terraform" "Terraform Vars" "terraform-vars")
                (list (modes:lighter hcl:mode) (languages:of hcl:mode) (modes:lighter hcl:terraform-mode)
                      (languages:of hcl:terraform-mode) (modes:lighter hcl:terraform-vars-mode)
                      (languages:of hcl:terraform-vars-mode)))
  (check (eq? hcl:terraform (tables:ref languages:grammar "terraform-vars" #f))))

(test "names ending .hcl and .nomad choose HCL; .tf and .tofu Terraform; .tfvars Terraform's variable files"
  (let ([b (buffers:make (buffers:free-name "n") "")])
    (check-equal? (list hcl:mode hcl:mode hcl:terraform-mode hcl:terraform-vars-mode hcl:terraform-mode)
                  (map (lambda (name) (auto-mode:by-file-name b name))
                       '("/p/a.hcl" "/p/web.nomad" "/p/main.tf" "/p/prod.tfvars" "/p/main.tofu")))))

(test "the grammars are tree-sitter-hcl and its Terraform dialect, in its folder, at the revision nvim-treesitter's queries were written for"
  (for-each
    (lambda (name grammar location)
      (let-values ([(url revision) (treesit-test:nvim-treesitter-pin name)])
        (check-equal? (list name url revision location)
                      (list (languages:grammar-name grammar) (languages:grammar-url grammar) (languages:grammar-commit grammar)
                            (languages:grammar-location grammar)))))
    '("hcl" "terraform")
    (list hcl:hcl hcl:terraform)
    '("." "dialects/terraform")))

(test "#, // and /* */ are comments and a string takes escapes, in every mode"
  (for-each
    (lambda (mode)
      (check-equal? '((comment "# a") (comment "// b") (comment "/* c */") (atom "x") (atom "=") (string "\"d\\\"e\""))
                    (lexemes mode "# a\n// b\n/* c */ x = \"d\\\"e\"")))
    (list hcl:mode hcl:terraform-mode hcl:terraform-vars-mode)))

(test "M-; on an empty line writes a # comment"
  (sexp-test/scene:show-in! hcl:terraform-mode "x = 1\n|")
  (test-user:press! "M-;")
  (check-equal? "x = 1\n# |" (sexp-test/scene:shown)))

(test "terraform-ls serves Terraform and its variable files; no server is named for HCL"
  (check-equal? (list (list lsp:terraform-ls) (list lsp:terraform-ls) #f)
                (map (lambda (language) (tables:ref lsp:language-servers language #f)) '("terraform" "terraform-vars" "hcl"))))
