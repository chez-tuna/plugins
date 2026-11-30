(import (tuna) (test) (hcl) (treesit-install-test installed))

(test "HCL is coloured by nvim-treesitter's queries once its grammar is built"
  (treesit-install-test/installed:runs-become hcl:mode "# Job.\njob \"web\" {\n  count = 2\n  enabled = true\n}\n"
    '(("# Job." comment) ("job" keyword) ("\"web\"" string) ("2" number) ("true" boolean))))

(test "Terraform is coloured by nvim-treesitter's queries, which extend HCL's, once its grammar is built"
  (treesit-install-test/installed:runs-become hcl:terraform-mode
    "# Bucket.\nresource \"aws_s3_bucket\" \"b\" {\n  bucket = \"x-${var.env}\"\n  count  = 1\n}\n\nvariable \"env\" {\n  type = string\n}\n"
    '(("# Bucket." comment) ("resource" keyword) ("\"aws_s3_bucket\"" string) ("\"b\"" string) ("\"x-" string)
      ("${" punctuation.special) ("var" variable.builtin) ("}" punctuation.special) ("\"" string) ("1" number)
      ("variable" keyword) ("\"env\"" string) ("string" type.builtin))))
