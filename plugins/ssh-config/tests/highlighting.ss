(import (tuna) (test) (ssh-config) (treesit-install-test installed))

(test "the SSH configuration is coloured by nvim-treesitter's queries once its grammar is built"
  (treesit-install-test/installed:runs-become ssh-config:mode
    "# Work.\nHost box *.example.com\n  HostName 10.0.0.2\n  User jay\n  Port 2222\n  ForwardAgent yes\n  IdentityFile ~/.ssh/id_ed25519\n"
    '(("# Work." comment) ("Host" keyword) ("*" character.special) ("HostName" keyword) ("10.0.0.2" string) ("User" keyword)
      ("jay" string) ("Port" keyword) ("2222" number) ("ForwardAgent" keyword) ("yes" constant.builtin)
      ("IdentityFile" keyword) ("~/.ssh/id_ed25519" string))))
