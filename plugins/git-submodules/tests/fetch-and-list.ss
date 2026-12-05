(import (tuna) (test) (test-user) (test-runner) (options) (hooks) (commands) (buffers) (views) (layout) (ui) (files) (transient)
        (git) (git-mode) (git-status) (git-submodules) (transient-test) (git-status-test) (git-submodules-test) (git-test repositories))

(options:set! git:command-log-size 1000)

(define repo (git-submodules-test:repository!))

(hooks:add! git-status:sections git-submodules:section 85)

(test "f m and o f fetch the repository and its modules with --verbose --jobs=4; C-u f m shows the menu of arguments first"
  (git-status-test:press! "f m")
  (check-equal? '("fetch" "--recurse-submodules" "--verbose" "--jobs=4") (git-submodules-test:last-command repo))
  (git-status-test:press! "o f")
  (check-equal? '("fetch" "--recurse-submodules" "--verbose" "--jobs=4") (git-submodules-test:last-command repo))
  (git-status-test:press! "f C-u m")
  (check-equal? '(("Arguments" ("- v" "verbose" "*--verbose") ("- j" "number of jobs" "*--jobs=4")) ("Action" ("m" "fetch modules")))
                (transient-test:menu))
  (git-status-test:press! "- v m")
  (check-equal? '("fetch" "--recurse-submodules" "--jobs=4") (git-submodules-test:last-command repo)))

(test "o l shows the checked-out modules as a table sorted by path; RET visits a row's module"
  (git-test/repositories:run! "" "sh" "-c"
    "git init -q -b main lib3 && cd lib3 && echo 3 > 3.txt && git add . && git commit -qm three && cd ../repo && git submodule -q add \"$HOME/lib3\" vendor/lib3 2>/dev/null && git commit -qm lib3")
  (git-submodules-test:refresh! repo)
  (git-status-test:press! "o l")
  (check-equal? "*git-modules: repo*" (git-status-test:shown-buffer))
  (let ([lines (git-status-test:status)])
    (check-equal? "Path                      Version                   Branch               B<P B<U B>P B>U S   B" (car lines))
    (check-equal? '("lib" "lib2" "vendor/lib3") (map (lambda (l) (let find ([i 0]) (if (char=? (string-ref l i) #\space) (substring l 0 i) (find (+ i 1))))) (cdr lines)))
    (check (git-status-test:contains? (cadr lines) (git-submodules-test:trimmed (utf8->string (git-submodules-test:git-in "repo/lib" "log" "-1" "--format=%h"))))))
  (git-status-test:go-to! "lib2")
  (git-status-test:press! "RET")
  (check-equal? "*git: lib2*" (git-status-test:shown-buffer))
  (git-submodules-test:back! repo))

(test "the module sections list modules with commits to pull from or push to their upstream, each module's commits under it"
  (git-submodules-test:git-in "repo/lib" "checkout" "-q" "main")
  (git-submodules-test:git-in "lib" "commit" "-q" "--allow-empty" "-m" "Upstream work")
  (git-submodules-test:git-in "repo/lib" "fetch" "-q")
  (git-submodules-test:git-in "repo/lib" "commit" "-q" "--allow-empty" "-m" "Local work")
  (git-submodules-test:show-modules! repo)
  (let ([lines (git-status-test:status)])
    (check (member "Modules unpulled from @{upstream} (1)" lines))
    (check (member "Modules unmerged into @{upstream} (1)" lines))
    (check (member "lib (1)…" lines)))
  (ui:show-section! (git-status-test:view) (git-status-test:section '(module . "lib") '(modules-unpulled-from-upstream . #f) '(modules . #f)))
  (git-status-test:settle!)
  (check (member (string-append (git-submodules-test:trimmed (utf8->string (git-submodules-test:git-in "repo/lib" "log" "-1" "--format=%h" "origin/main"))) " Upstream work")
                 (git-status-test:status))))
