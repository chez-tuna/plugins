(import (tuna) (test) (test-user) (test-runner) (options) (hooks) (views) (ui) (git) (git-mode) (git-status) (git-submodules)
        (git-status-test) (git-submodules-test) (git-test repositories))

(define repo (git-submodules-test:repository!))

(define git! git-submodules-test:git!)

(define (asked) (git-status-test:take-asked!))

(define answer! git-status-test:answer!)

(hooks:add! git-status:sections git-submodules:section 85)

(define (select-both!)
  (git-submodules-test:refresh! repo)
  (ui:show-section! (git-status-test:view) (git-status-test:section '(modules . #f)))
  (ui:show-section! (git-status-test:view) (git-status-test:section '(modules-overview . #f) '(modules . #f)))
  (git-status-test:settle!)
  (git-status-test:go-to-section! '(module . "lib") '(modules-overview . #f) '(modules . #f))
  (views:set-mark! (git-status-test:view) (views:point (git-status-test:view)))
  (git-status-test:go-to-section! '(module . "lib2") '(modules-overview . #f) '(modules . #f)))

(test "o -f C-u k over two dirty modules asks Remove 2 dirty modules? and Trash gitdirs of 2 modules?, with the modules listed; n to the first keeps both"
  (git-test/repositories:write-file! "repo/lib/lib.txt" "changed\n")
  (git-test/repositories:write-file! "repo/lib2/lib2.txt" "changed\n")
  (select-both!)
  (answer! #t #f)
  (git-status-test:press! "o - f C-u k")
  (check-equal? '("lib\nlib2\n\nRemove 2 modules? " "lib\nlib2\n\nRemove 2 dirty modules? ") (asked))
  (check (file-exists? (git-submodules-test:path "repo/lib/lib.txt")))
  (views:set-mark! (git-status-test:view) #f)
  (select-both!)
  (answer! #t #t #t)
  (git-status-test:press! "o - f C-u k")
  (check-equal? '("lib\nlib2\n\nRemove 2 modules? " "lib\nlib2\n\nRemove 2 dirty modules? " "lib\nlib2\n\nTrash gitdirs of 2 modules? ")
                (asked))
  (check (not (file-exists? (git-submodules-test:path "repo/.git/modules/lib"))))
  (check (not (file-exists? (git-submodules-test:path "repo/.git/modules/lib2")))))
