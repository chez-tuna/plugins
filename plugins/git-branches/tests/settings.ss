(import (tuna) (test) (test-user) (test-runner) (options) (buffers) (views) (layout) (git) (git-mode) (git-status) (with-editor)
        (git-branches) (transient-test) (git-status-test) (git-branches-test) (git-test repositories))

(define repo (git-branches-test:refs! "repo"))

(define (config key) (git-branches-test:config "repo" key))

(define (choices-of key)
  (let ([entry (find (lambda (e) (equal? key (test-user:element-text (car (test-user:elements e "transient-key")))))
                     (test-user:elements (test-user:screen) "transient-entry"))])
    (and entry (let ([c (test-user:elements entry "transient-choices")]) (and (pair? c) (test-user:element-text (car c)))))))

;; A setting's key runs git config, after which the repository's
;; settings are read again, so this waits for the menu to show them.
(define (press-until! keys key shown)
  (git-status-test:press! keys)
  (test-runner:wait-until (lambda () (equal? shown (choices-of key)))))

(define (menu-shows! keys heading)
  (git-status-test:press! keys)
  (test-runner:wait-until (lambda () (let ([m (transient-test:menu)]) (and m (pair? (cdr m)) (equal? heading (car (cadr m))))))))

(test "r in b typed before the menu's settings are read sets the current branch's rebase, never a branch named …"
  (git-status-test:press! "b r")
  (test-runner:wait-until (lambda () (equal? "true" (config "branch.main.rebase"))))
  (check-equal? #f (config "branch.\x2026;.rebase"))
  (git-status-test:press! "C-g")
  (git-test/repositories:git! "repo" "config" "--unset" "branch.main.rebase"))

(test "r cycles branch.main.rebase through true and false and unsets it; the fallback shows while unset"
  (menu-shows! "b" "Configure main")
  (check-equal? "[true|false|default:false]" (choices-of "r"))
  (press-until! "r" "r" "[true|false|default:false]")
  (check-equal? "true" (config "branch.main.rebase"))
  (git-status-test:press! "r")
  (test-runner:wait-until (lambda () (equal? "false" (config "branch.main.rebase"))))
  (git-status-test:press! "r")
  (test-runner:wait-until (lambda () (not (config "branch.main.rebase"))))
  (git-test/repositories:git! "repo" "config" "pull.rebase" "true")
  (git-status-test:press! "C-g")
  (menu-shows! "b" "Configure main")
  (check-equal? "[true|false|pull.rebase:true]" (choices-of "r")))

(test "C-u r reads the value among the choices and (unset)"
  (git-branches-test:answer! "false")
  (git-status-test:press! "C-u r")
  (check-equal? '("branch.main.rebase: ") (git-branches-test:take-asked!))
  (test-runner:wait-until (lambda () (equal? "false" (config "branch.main.rebase")))))

(test "p cycles branch.main.pushRemote through the remotes, its fallback remote.pushDefault; R and P set the repository's defaults"
  (git-status-test:press! "p")
  (test-runner:wait-until (lambda () (equal? "fork" (config "branch.main.pushRemote"))))
  (git-status-test:press! "P")
  (test-runner:wait-until (lambda () (equal? "fork" (config "remote.pushDefault"))))
  (test-runner:wait-until (lambda () (equal? "[fork|origin|remote.pushDefault:fork]" (choices-of "p"))))
  (git-status-test:press! "R")
  (test-runner:wait-until (lambda () (equal? "false" (config "pull.rebase")))))

(test "u unsets an upstream that is set; with none it asks Upstream and sets it"
  (git-status-test:press! "u")
  (test-runner:wait-until (lambda () (not (config "branch.main.merge"))))
  (git-branches-test:answer! "")
  (git-status-test:press! "u")
  (check-equal? '("Upstream (default origin/main): ") (git-branches-test:take-asked!))
  (test-runner:wait-until (lambda () (equal? "refs/heads/main" (config "branch.main.merge")))))

(test "d edits the branch's description in a message buffer through with-editor"
  (git-status-test:press-done! "d")
  (let ([b (git-status-test:wait-until-shown "EDIT_DESCRIPTION")])
    (buffers:replace! b 1 1 "The main line\n")
    (git-status-test:press! "C-c C-c")
    (test-runner:wait-until (lambda () (equal? "The main line" (config "branch.main.description"))))
    ))

(test "C asks which branch to configure and shows its menu, with how branches are made"
  (git-status-test:press! "C-g")
  (git-branches-test:answer! "topic")
  (menu-shows! "b C" "Configure topic")
  (check-equal? '("Configure branch (default main): ") (git-branches-test:take-asked!))
  (check-equal? '("Configure branch creation" ("a m" "branch.autoSetupMerge") ("a r" "branch.autoSetupRebase")) (list-ref (transient-test:menu) 3))
  (check-equal? "[always|true|false|default:true]" (choices-of "a m"))
  (git-status-test:press! "a r")
  (test-runner:wait-until (lambda () (equal? "always" (config "branch.autoSetupRebase"))))
  (git-status-test:press! "r")
  (test-runner:wait-until (lambda () (equal? "true" (config "branch.topic.rebase"))))
  (git-status-test:press! "C-g"))

(test "the menu shows no settings on a detached HEAD, nor while git-branches:show-configuration? is off"
  (git-test/repositories:git! "repo" "checkout" "-q" "--detach")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (git-status-test:press! "b")
  (test-runner:wait-until (lambda () (let ([m (transient-test:menu)]) (and m (equal? "Checkout" (car (cadr m)))))))
  (git-status-test:press! "C-g")
  (git-test/repositories:git! "repo" "checkout" "-q" "main")
  (options:set! git-branches:show-configuration? #f)
  (git-status-test:press! "b")
  (check-equal? "Checkout" (car (cadr (transient-test:menu))))
  (options:unset! git-branches:show-configuration?)
  (git-status-test:press! "C-g"))
