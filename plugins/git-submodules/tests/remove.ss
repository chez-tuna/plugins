(import (tuna) (test) (test-user) (test-runner) (options) (hooks) (commands) (buffers) (views) (layout) (ui) (files) (transient)
        (git) (git-mode) (git-status) (git-submodules) (transient-test) (git-status-test) (git-submodules-test) (git-test repositories))

(options:set! git:command-log-size 1000)

(define repo (git-submodules-test:repository!))

(define git! git-submodules-test:git!)

(define (asked) (git-status-test:take-asked!))

(define answer! git-status-test:answer!)

(define (said) (git-status-test:take-said!))

;; A checked-out module is at its recorded commit with no branch, as git
;; submodule update leaves it.
(git-submodules-test:git-in "repo/lib" "checkout" "-q" "--detach")

(hooks:add! git-status:sections git-submodules:section 85)

(define (status-lines) (git-status-test:short "repo"))

(test "o k on a module with changes, without --force, leaves it out and says so"
  (git-test/repositories:write-file! "repo/lib/lib.txt" "changed\n")
  (answer! "lib")
  (let ([n (git-submodules-test:command-count repo)])
    (git-status-test:press! "o k")
    (check-equal? '("Remove module: ") (asked))
    (check-equal? '() (git-submodules-test:commands-since repo n)))
  (check (member "Omitting module lib, it has uncommitted changes" (said))))

(test "o -f k on a module with changes asks Remove dirty module M?; n leaves it"
  (answer! "lib" #f)
  (let ([n (git-submodules-test:command-count repo)])
    (git-status-test:press! "o - f k")
    (check-equal? '("Remove module: " "Remove dirty module lib? ") (asked))
    (check-equal? '() (git-submodules-test:commands-since repo n)))
  (check (git-submodules-test:populated? "lib")))

(test "o -f k, y: stashes the module's changes inside it, then absorbs, deinits and removes it with --force"
  (answer! "lib" #t)
  (git-status-test:press! "o - f k")
  (asked)
  (check-equal? "On (no branch): backup before removal of this module"
                (git-submodules-test:trimmed (utf8->string (git-submodules-test:git-in "repo/.git/modules/lib" "log" "-g" "--format=%gs" "refs/stash"))))
  (check-equal? '(("submodule" "absorbgitdirs" "--" "lib") ("submodule" "deinit" "--force" "--" "lib") ("rm" "--force" "--" "lib"))
                (git-submodules-test:commands-since repo (- (git-submodules-test:command-count repo) 3)))
  (check-equal? "M  .gitmodules\nD  lib\n" (status-lines))
  (git! "reset" "-q" "--hard")
  (git! "submodule" "update" "-q" "--init")
  (git-submodules-test:refresh! repo))

(test "o k on a clean module absorbs its git folder, deinits it and removes it, staging .gitmodules and the deletion"
  (answer! "lib2")
  (git-status-test:press! "o k")
  (asked)
  (check-equal? '(("submodule" "absorbgitdirs" "--" "lib2") ("submodule" "deinit" "--" "lib2") ("rm" "--" "lib2"))
                (git-submodules-test:commands-since repo (- (git-submodules-test:command-count repo) 3)))
  (check-equal? "M  .gitmodules\nD  lib2\n" (status-lines))
  (check (file-exists? (git-submodules-test:path "repo/.git/modules/lib2")))
  (git! "reset" "-q" "--hard")
  (git! "submodule" "update" "-q" "--init")
  (git-submodules-test:refresh! repo))

(test "o C-u k asks Trash gitdir of module M? after removing it; y removes its git folder"
  (answer! "lib2" #t)
  (git-status-test:press! "o C-u k")
  (check-equal? '("Remove module: " "Trash gitdir of module lib2? ") (asked))
  (check (not (file-exists? (git-submodules-test:path "repo/.git/modules/lib2"))))
  (git! "reset" "-q" "--hard")
  (git! "submodule" "update" "-q" "--init")
  (git-submodules-test:refresh! repo))

(test "with git-submodules:offer-trash-gitdirs?, o k offers it without C-u; n keeps the git folder"
  (options:set! git-submodules:offer-trash-gitdirs? #t)
  (answer! "lib2" #f)
  (git-status-test:press! "o k")
  (check-equal? '("Remove module: " "Trash gitdir of module lib2? ") (asked))
  (check (file-exists? (git-submodules-test:path "repo/.git/modules/lib2")))
  (options:unset! git-submodules:offer-trash-gitdirs?)
  (git! "reset" "-q" "--hard")
  (git! "submodule" "update" "-q" "--init")
  (git-submodules-test:refresh! repo))

(test "a removal git refuses at a step stops there, offering no trash"
  (git-test/repositories:write-file! "repo/.gitmodules"
    (string-append (git-status-test:read-file "repo/.gitmodules") "# edited\n"))
  (said)
  (answer! "lib2")
  (let ([n (git-submodules-test:command-count repo)])
    (git-status-test:press! "o C-u k")
    (check-equal? '("Remove module: ") (asked))
    (check-equal? '(("submodule" "absorbgitdirs" "--" "lib2") ("submodule" "deinit" "--" "lib2")) (git-submodules-test:commands-since repo n)))
  (check (exists (lambda (s) (git-status-test:contains? s "Git error")) (said)))
  (check (file-exists? (git-submodules-test:path "repo/.git/modules/lib2")))
  (git! "checkout" "--" ".gitmodules")
  (git! "submodule" "update" "-q" "--init")
  (git-submodules-test:refresh! repo))

(test "a region over two module rows: o k asks Remove 2 modules?, which remove-modules in git-mode:no-confirm skips"
  (git-submodules-test:show-modules! repo)
  (git-status-test:go-to-section! '(module . "lib") '(modules-overview . #f) '(modules . #f))
  (views:set-mark! (git-status-test:view) (views:point (git-status-test:view)))
  (git-status-test:go-to-section! '(module . "lib2") '(modules-overview . #f) '(modules . #f))
  (answer! #f)
  (check-equal? '((git-mode:confirm "Abort")) (git-status-test:press-reporting! "o k"))
  (check-equal? '("lib\nlib2\n\nRemove 2 modules? ") (asked))
  (options:set! git-mode:no-confirm (list (git-mode:confirmation remove-modules)))
  (git-status-test:press! "o k")
  (check-equal? '() (asked))
  (check-equal? "M  .gitmodules\nD  lib\nD  lib2\n" (status-lines))
  (options:unset! git-mode:no-confirm)
  (views:set-mark! (git-status-test:view) #f)
  (git! "reset" "-q" "--hard")
  (git! "submodule" "update" "-q" "--init")
  (git-submodules-test:refresh! repo))
