#!tuna
(import (projects-test trees))

;; projects runs the git it finds on the PATH, and asks its version once
;; per Tuna, so a stand-in first on the PATH, put there before projects
;; first lists, answers for git.
(define %folder (projects-test/trees:path "fake-git"))

(define (use! version)
  (putenv "PATH" (string-append %folder ":" (getenv "PATH")))
  (projects-test/trees:write-file! "fake-git/git"
    (string-append
      "#!/bin/sh\n"
      "echo \"$*\" >> \"$HOME/fake-git/calls\"\n"
      "PATH=${PATH#*:}\n"
      "case \"$1\" in version) echo '" version "'; exit 0;; esac\n"
      "for a; do [ \"$a\" = --sparse ] && { echo \"error: unknown option \\`sparse'\" >&2; exit 129; }; done\n"
      "exec git \"$@\"\n"))
  (projects-test/trees:run! "fake-git" "chmod" "+x" "git")
  (forget-calls!))

(define (forget-calls!)
  (let ([file (string-append %folder "/calls")])
    (when (file-exists? file) (delete-file file))))

(define (calls)
  (let ([file (string-append %folder "/calls")])
    (if (file-exists? file)
        (call-with-input-file file
          (lambda (p)
            (let loop ([lines '()])
              (let ([line (get-line p)])
                (if (eof-object? line) (list-sort string<? lines) (loop (cons line lines)))))))
        '())))
