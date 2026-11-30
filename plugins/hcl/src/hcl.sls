#!tuna
(import (languages) (modes) (prog) (hooks) (tables))

(tables:define-table keymap "Keys in HCL buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on hcl:mode.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "HCL")
  (keymap keymap)
  (hook mode-hook))

(tables:define-table terraform-keymap "Keys in Terraform buffers.")

(hooks:define-hook terraform-mode-hook "Called in each buffer that turns on hcl:terraform-mode.")

(modes:define-major-mode terraform-mode
  (parent mode)
  (lighter "Terraform")
  (keymap terraform-keymap)
  (hook terraform-mode-hook))

(tables:define-table terraform-vars-keymap "Keys in buffers of Terraform variable values.")

(hooks:define-hook terraform-vars-mode-hook "Called in each buffer that turns on hcl:terraform-vars-mode.")

(modes:define-major-mode terraform-vars-mode
  (parent terraform-mode)
  (lighter "Terraform Vars")
  (keymap terraform-vars-keymap)
  (hook terraform-vars-mode-hook))

(languages:define-grammar hcl
  (git "https://github.com/tree-sitter-grammars/tree-sitter-hcl" "64ad62785d442eb4d45df3a1764962dafd5bc98b"))

(languages:define-grammar terraform
  (git "https://github.com/MichaHoffmann/tree-sitter-hcl" "64ad62785d442eb4d45df3a1764962dafd5bc98b" "dialects/terraform"))

(languages:define-language "hcl"
  (mode mode)
  (file-names "hcl" "nomad")
  (grammar hcl)
  (line-comments ("#") ("//"))
  (block-comments ("/*" "*/"))
  (strings ("\"" "\"" (escape #\\) line-bound))
  (brackets ("(" ")") ("[" "]") ("{" "}"))
  (symbol-characters "-_"))

(languages:define-language "terraform"
  (mode terraform-mode)
  (file-names "tf" "tofu")
  (grammar terraform)
  (line-comments ("#") ("//"))
  (block-comments ("/*" "*/"))
  (strings ("\"" "\"" (escape #\\) line-bound))
  (brackets ("(" ")") ("[" "]") ("{" "}"))
  (symbol-characters "-_"))

;; A variable file is a language of its own to servers: terraform-ls
;; reads it as values for a module's variables, not as a module.
(languages:define-language "terraform-vars"
  (mode terraform-vars-mode)
  (file-names "tfvars")
  (grammar terraform)
  (line-comments ("#") ("//"))
  (block-comments ("/*" "*/"))
  (strings ("\"" "\"" (escape #\\) line-bound))
  (brackets ("(" ")") ("[" "]") ("{" "}"))
  (symbol-characters "-_"))
