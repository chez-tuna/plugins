(import (tuna) (test) (test-user) (test-runner) (options) (hooks) (commands) (buffers) (views) (layout) (ui) (files) (transient)
        (git) (git-mode) (git-status) (git-submodules) (transient-test) (git-status-test) (git-submodules-test) (git-test repositories))

(options:set! git:command-log-size 1000)

(define repo (git-submodules-test:repository!))

(define git! git-submodules-test:git!)

(define (asked) (git-status-test:take-asked!))

(define answer! git-status-test:answer!)

(hooks:add! git-status:sections git-submodules:section 85)

(test "with git-submodules:section added, Modules (N) holds the overview: each module's path, branch and version, or (unpopulated)"
  (git-submodules-test:git-in "repo/lib2" "checkout" "-q" "--detach")
  (git! "submodule" "deinit" "-q" "--" "lib")
  (git-submodules-test:show-modules! repo)
  (let ([lines (git-status-test:status)])
    (check (member "Modules (2)" lines))
    (check (member "Modules overview (2)" lines))
    (check (member "lib  (unpopulated)" lines))
    (check (member (string-append "lib2 (detached)                " (git-submodules-test:trimmed (utf8->string (git-test/repositories:git! "repo/lib2" "log" "-1" "--format=%h"))))
                   lines)))
  (git! "submodule" "update" "-q" "--init" "--" "lib")
  (git-submodules-test:git-in "repo/lib2" "checkout" "-q" "main")
  (git-submodules-test:git-in "repo/lib2" "tag" "v1.0")
  (git-submodules-test:show-modules! repo)
  (let ([lines (git-status-test:status)])
    (check (member "lib  (detached)                " (map (lambda (l) (if (>= (string-length l) 31) (substring l 0 31) l)) lines)))
    (check (member "lib2 main                      v1.0" lines))))

(test "a region over two module rows: o u asks Update 2 modules? over them, which no option skips"
  (git-status-test:go-to-section! '(module . "lib") '(modules-overview . #f) '(modules . #f))
  (views:set-mark! (git-status-test:view) (views:point (git-status-test:view)))
  (git-status-test:go-to-section! '(module . "lib2") '(modules-overview . #f) '(modules . #f))
  (answer! #t)
  (git-status-test:press! "o u")
  (check-equal? '("lib\nlib2\n\nUpdate 2 modules? ") (asked))
  (check-equal? '("submodule" "update" "--" "lib" "lib2") (git-submodules-test:last-command repo))
  (views:set-mark! (git-status-test:view) #f))

(test "a region over module rows none of which the command applies to says No modules selected"
  (git-status-test:go-to-section! '(module . "lib") '(modules-overview . #f) '(modules . #f))
  (views:set-mark! (git-status-test:view) (views:point (git-status-test:view)))
  (git-status-test:go-to-section! '(module . "lib2") '(modules-overview . #f) '(modules . #f))
  (check-equal? '((git-submodules "No modules selected")) (git-status-test:press-reporting! "o p"))
  (views:set-mark! (git-status-test:view) #f))

(test "on a module row, o d offers that module by default"
  (git-status-test:go-to-section! '(module . "lib2") '(modules-overview . #f) '(modules . #f))
  (answer! "")
  (git-status-test:press! "o d")
  (check-equal? '("Unpopulate module (default lib2): ") (asked))
  (check-equal? '("submodule" "deinit" "--" "lib2") (git-submodules-test:last-command repo)))

(test "RET on a module not checked out asks Initialize submodule 'M' first?; y checks it out and shows its status"
  (git-submodules-test:show-modules! repo)
  (git-status-test:go-to-section! '(module . "lib2") '(modules-overview . #f) '(modules . #f))
  (answer! #t)
  (git-status-test:press! "RET")
  (check-equal? '("Initialize submodule 'lib2' first? ") (asked))
  (check-equal? '("submodule" "update" "--init" "--" "lib2") (git-submodules-test:last-command repo))
  (test-runner:wait-until (lambda () (equal? "*git: lib2*" (git-status-test:shown-buffer))))
  (git-submodules-test:back! repo))

(test "RET on a checked-out module's row shows its status; C-u RET in another view"
  (git-submodules-test:show-modules! repo)
  (git-status-test:go-to-section! '(module . "lib") '(modules-overview . #f) '(modules . #f))
  (git-status-test:press! "RET")
  (check-equal? "*git: lib*" (git-status-test:shown-buffer))
  (git-submodules-test:back! repo)
  (git-submodules-test:show-modules! repo)
  (git-status-test:go-to-section! '(module . "lib") '(modules-overview . #f) '(modules . #f))
  (let ([before (layout:selected-view)])
    (git-status-test:press! "C-u RET")
    (check-equal? "*git: lib*" (git-status-test:shown-buffer))
    (check (not (eq? before (layout:selected-view)))))
  (layout:select! (car (filter (lambda (v) (equal? "*git: repo*" (buffers:name (views:buffer v)))) (layout:views))))
  (git-submodules-test:back! repo))

(test "n to Initialize submodule first? on a module whose folder exists shows the folder in its parent's listing"
  (git! "submodule" "deinit" "-q" "--" "lib2")
  (git-submodules-test:show-modules! repo)
  (git-status-test:go-to-section! '(module . "lib2") '(modules-overview . #f) '(modules . #f))
  (answer! #f)
  (git-status-test:press! "RET")
  (check-equal? '("Initialize submodule 'lib2' first? ") (asked))
  (check-equal? "~/repo/" (git-status-test:shown-buffer))
  (check (git-status-test:contains? (git-status-test:point-line) "lib2"))
  (git-submodules-test:back! repo)
  (git! "submodule" "update" "-q" "--init" "--" "lib2"))
