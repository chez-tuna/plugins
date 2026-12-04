(import (tuna) (test) (test-runner) (test-user) (hooks) (options) (tables) (buffers) (languages) (modes) (treesit)
        (processes) (plugins) (document) (treesit-install) (treesit-test) (treesit-install-test))

(languages:define-grammar python (git treesit-install-test:vendored treesit-install-test:pinned))

(tables:define-table keymap "Keys.")
(hooks:define-hook hook "Setup.")
(modes:define-major-mode pyish (keymap keymap) (hook hook))
(languages:define-language "pyish" (mode pyish) (grammar python))

(define file (treesit:grammar-file python))
(putenv "CC" "")
(define built-with (processes:program-path (plugins:c-compiler)))
(define path (getenv "PATH"))

;; As Nix's GCC on macOS, which does not search the macOS SDK.
(define other (string-append (getenv "HOME") "/other"))
(treesit-test:write-file! (string-append other "/cc") "#!/bin/sh\necho \"ld: library not found\" >&2\nexit 1\n")
(chmod (string-append other "/cc") #o755)

(define given (string-append (getenv "HOME") "/given-cc"))
(treesit-test:write-file! given
  (format "#!/bin/sh\necho \"$@\" >> ~a.log\nexec ~a \"$@\"\n" given built-with))
(chmod given #o755)

(define (run-text) (document:text (buffers:document (buffers:find "*treesit-install python*"))))

(define (contains? text part)
  (let ([n (string-length text)] [m (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i m) n)
           (or (string=? (substring text i (+ i m)) part) (loop (+ i 1)))))))

(test "with CC unset, a grammar is compiled with the compiler Tuna was built with"
  (treesit-install:grammar "pyish")
  (treesit-install-test:wait-told "Installed the tree-sitter grammar for python")
  (check (file-exists? file))
  (check (contains? (run-text) (string-append "+ " built-with " -O2 -fPIC")))
  (treesit-install-test:take-told!))

(test "with CC set, a grammar is compiled with it, and not with a cc first on PATH"
  (delete-file file)
  (putenv "PATH" (string-append other ":" path))
  (putenv "CC" given)
  (treesit-install:grammar "pyish")
  (treesit-install-test:wait-told "Installed the tree-sitter grammar for python")
  (putenv "CC" "")
  (putenv "PATH" path)
  (check (file-exists? file))
  (check (file-exists? (string-append given ".log")))
  (treesit-install-test:take-told!))
