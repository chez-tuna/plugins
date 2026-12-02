(import (tuna) (test) (test-user) (test-runner) (options) (hooks) (commands) (buffers) (views) (layout) (ui) (files) (transient)
        (git) (git-mode) (git-status) (git-submodules) (transient-test) (git-status-test) (git-submodules-test) (git-test repositories))

(options:set! git:command-log-size 1000)

(define repo (git-submodules-test:repository!))

(define git! git-submodules-test:git!)

(define (asked) (git-status-test:take-asked!))

(define answer! git-status-test:answer!)

(define (said) (git-status-test:take-said!))

(define (last-command) (git:command-arguments (car (reverse (git:commands repo)))))

(define (commands-since n) (map git:command-arguments (list-tail (git:commands repo) n)))

(define (count) (length (git:commands repo)))

(define (git folder . arguments) (apply git-test/repositories:git! folder arguments))

(define (back!)
  (git-status:show repo)
  (git-status-test:settle!)
  (git-status-test:go-to! "Head:"))

(test "o shows the submodule menu, each action described by the git command it runs"
  (git-status-test:press! "o")
  (check-equal? '("Submodule"
                  ("Arguments" ("- f" "Force" "--force") ("- r" "Recursive" "--recursive") ("- N" "Do not fetch" "--no-fetch")
                               ("- C" "Checkout tip" "--checkout") ("- R" "Rebase onto tip" "--rebase") ("- M" "Merge tip" "--merge")
                               ("- U" "Use upstream tip" "--remote"))
                  ("One module actions" ("a" "Add            git submodule add [--force]") ("r" "Register       git submodule init")
                                        ("p" "Populate       git submodule update --init [--recursive]")
                                        ("u" "Update         git submodule update [--force] [--no-fetch] [--remote] [--recursive] [--checkout|--rebase|--merge]")
                                        ("s" "Synchronize    git submodule sync [--recursive]") ("d" "Unpopulate     git submodule deinit [--force]")
                                        ("k" "Remove"))
                  ("Populated modules actions" ("l" "List modules") ("f" "Fetch modules")))
                (transient-test:menu))
  (git-status-test:press! "C-g"))

(test "the fetch menu offers m, fetching the modules"
  (git-status-test:press! "f")
  (check (member '("m" "submodules") (assoc "Fetch" (cdr (transient-test:menu)))))
  (git-status-test:press! "C-g"))

(test "o d asks Unpopulate module among every module and runs git submodule deinit"
  (answer! "lib")
  (git-status-test:press! "o d")
  (check-equal? '("Unpopulate module: ") (asked))
  (check-equal? '("submodule" "deinit" "--" "lib") (last-command))
  (check (not (git-submodules-test:populated? "lib"))))

(test "o r and o p ask among the modules not checked out, and run git submodule init and update --init"
  (answer! "" "")
  (git-status-test:press! "o r")
  (git-status-test:press! "o p")
  (check-equal? '("Register module: " "Populate module: ") (asked))
  (check-equal? '(("submodule" "init" "--" "lib") ("submodule" "update" "--init" "--" "lib")) (commands-since (- (count) 2)))
  (check (git-submodules-test:populated? "lib")))

(test "o u and o s ask among the checked-out modules; the menu's arguments go to git"
  (answer! "lib2" "lib")
  (git-status-test:press! "o - f - N - r u")
  (git-status-test:press! "o s")
  (check-equal? '("Update module: " "Synchronize module: ") (asked))
  (check-equal? '(("submodule" "update" "--force" "--no-fetch" "--recursive" "--" "lib2") ("submodule" "sync" "--" "lib"))
                (commands-since (- (count) 2))))

(test "C-u o u asks Update N modules? over every checked-out module; n updates nothing"
  (answer! #f)
  (let ([n (count)])
    (check-equal? '((git-submodules "Abort")) (git-status-test:press-reporting! "o C-u u"))
    (check-equal? '("lib\nlib2\n\nUpdate 2 modules? ") (asked))
    (check-equal? '() (commands-since n)))
  (answer! #t)
  (git-status-test:press! "o C-u u")
  (asked)
  (check-equal? '("submodule" "update" "--" "lib" "lib2") (last-command)))

(test "o C-u r with one module that applies asks about it by name"
  (git! "submodule" "deinit" "-q" "--" "lib")
  (git-submodules-test:refresh! repo)
  (answer! #t)
  (git-status-test:press! "o C-u r")
  (check-equal? '("Register module lib? ") (asked))
  (check-equal? '("submodule" "init" "--" "lib") (last-command))
  (git! "submodule" "update" "-q" "--init" "--" "lib")
  (git-submodules-test:refresh! repo))

(test "C-u o p with every module checked out says No modules available"
  (check-equal? '((git-submodules "No modules available")) (git-status-test:press-reporting! "o C-u p"))
  (check-equal? '() (asked)))

(hooks:add! git-status:sections git-submodules:section 85)

(define (show-modules!)
  (git-submodules-test:refresh! repo)
  (ui:show-section! (git-status-test:view) (git-status-test:section '(modules . #f)))
  (ui:show-section! (git-status-test:view) (git-status-test:section '(modules-overview . #f) '(modules . #f)))
  (git-status-test:settle!))

(test "with git-submodules:section added, Modules (N) holds the overview: each module's path, branch and version, or (unpopulated)"
  (git "repo/lib2" "checkout" "-q" "--detach")
  (git! "submodule" "deinit" "-q" "--" "lib")
  (show-modules!)
  (let ([lines (git-status-test:status)])
    (check (member "Modules (2)" lines))
    (check (member "Modules overview (2)" lines))
    (check (member "lib  (unpopulated)" lines))
    (check (member (string-append "lib2 (detached)                " (git-submodules-test:trimmed (utf8->string (git-test/repositories:git! "repo/lib2" "log" "-1" "--format=%h"))))
                   lines)))
  (git! "submodule" "update" "-q" "--init" "--" "lib")
  (git "repo/lib2" "checkout" "-q" "main")
  (git "repo/lib2" "tag" "v1.0")
  (show-modules!)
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
  (check-equal? '("submodule" "update" "--" "lib" "lib2") (last-command))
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
  (check-equal? '("submodule" "deinit" "--" "lib2") (last-command)))

(test "RET on a module not checked out asks Initialize submodule 'M' first?; y checks it out and shows its status"
  (show-modules!)
  (git-status-test:go-to-section! '(module . "lib2") '(modules-overview . #f) '(modules . #f))
  (answer! #t)
  (git-status-test:press! "RET")
  (check-equal? '("Initialize submodule 'lib2' first? ") (asked))
  (check-equal? '("submodule" "update" "--init" "--" "lib2") (last-command))
  (test-runner:wait-until (lambda () (equal? "*git: lib2*" (git-status-test:shown-buffer))))
  (back!))

(test "RET on a checked-out module's row shows its status; C-u RET in another view"
  (show-modules!)
  (git-status-test:go-to-section! '(module . "lib") '(modules-overview . #f) '(modules . #f))
  (git-status-test:press! "RET")
  (check-equal? "*git: lib*" (git-status-test:shown-buffer))
  (back!)
  (show-modules!)
  (git-status-test:go-to-section! '(module . "lib") '(modules-overview . #f) '(modules . #f))
  (let ([before (layout:selected-view)])
    (git-status-test:press! "C-u RET")
    (check-equal? "*git: lib*" (git-status-test:shown-buffer))
    (check (not (eq? before (layout:selected-view)))))
  (layout:select! (car (filter (lambda (v) (equal? "*git: repo*" (buffers:name (views:buffer v)))) (layout:views))))
  (back!))

(test "n to Initialize submodule first? on a module whose folder exists shows the folder in its parent's listing"
  (git! "submodule" "deinit" "-q" "--" "lib2")
  (show-modules!)
  (git-status-test:go-to-section! '(module . "lib2") '(modules-overview . #f) '(modules . #f))
  (answer! #f)
  (git-status-test:press! "RET")
  (check-equal? '("Initialize submodule 'lib2' first? ") (asked))
  (check-equal? "~/repo/" (git-status-test:shown-buffer))
  (check (git-status-test:contains? (git-status-test:point-line) "lib2"))
  (back!)
  (git! "submodule" "update" "-q" "--init" "--" "lib2"))

(define (short folder) (git-submodules-test:trimmed (utf8->string (git folder "--no-optional-locks" "status" "--short"))))

(define (status-lines) (git-status-test:short "repo"))

(test "o k on a module with changes, without --force, leaves it out and says so"
  (git-test/repositories:write-file! "repo/lib/lib.txt" "changed\n")
  (answer! "lib")
  (let ([n (count)])
    (git-status-test:press! "o k")
    (check-equal? '("Remove module: ") (asked))
    (check-equal? '() (commands-since n)))
  (check (member "Omitting module lib, it has uncommitted changes" (said))))

(test "o -f k on a module with changes asks Remove dirty module M?; n leaves it"
  (answer! "lib" #f)
  (let ([n (count)])
    (git-status-test:press! "o - f k")
    (check-equal? '("Remove module: " "Remove dirty module lib? ") (asked))
    (check-equal? '() (commands-since n)))
  (check (git-submodules-test:populated? "lib")))

(test "o -f k, y: stashes the module's changes inside it, then absorbs, deinits and removes it with --force"
  (answer! "lib" #t)
  (git-status-test:press! "o - f k")
  (asked)
  (check-equal? "On (no branch): backup before removal of this module"
                (git-submodules-test:trimmed (utf8->string (git "repo/.git/modules/lib" "log" "-g" "--format=%gs" "refs/stash"))))
  (check-equal? '(("submodule" "absorbgitdirs" "--" "lib") ("submodule" "deinit" "--force" "--" "lib") ("rm" "--force" "--" "lib"))
                (commands-since (- (count) 3)))
  (check-equal? "M  .gitmodules\nD  lib\n" (status-lines))
  (git! "reset" "-q" "--hard")
  (git! "submodule" "update" "-q" "--init")
  (git-submodules-test:refresh! repo))

(test "o k on a clean module absorbs its git folder, deinits it and removes it, staging .gitmodules and the deletion"
  (answer! "lib2")
  (git-status-test:press! "o k")
  (asked)
  (check-equal? '(("submodule" "absorbgitdirs" "--" "lib2") ("submodule" "deinit" "--" "lib2") ("rm" "--" "lib2"))
                (commands-since (- (count) 3)))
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
  (let ([n (count)])
    (git-status-test:press! "o C-u k")
    (check-equal? '("Remove module: ") (asked))
    (check-equal? '(("submodule" "absorbgitdirs" "--" "lib2") ("submodule" "deinit" "--" "lib2")) (commands-since n)))
  (check (exists (lambda (s) (git-status-test:contains? s "Git error")) (said)))
  (check (file-exists? (git-submodules-test:path "repo/.git/modules/lib2")))
  (git! "checkout" "--" ".gitmodules")
  (git! "submodule" "update" "-q" "--init")
  (git-submodules-test:refresh! repo))

(test "a region over two module rows: o k asks Remove 2 modules?, which remove-modules in git-mode:no-confirm skips"
  (show-modules!)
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

(test "o a asks the URL, the path with the URL's last name filled in, and the name, then adds the module and absorbs its git folder"
  (git-test/repositories:run! "" "sh" "-c" "git init -q -b main lib3 && cd lib3 && echo 3 > 3.txt && git add . && git commit -qm three")
  (answer! (git-submodules-test:path "lib3.git") (git-submodules-test:path "repo/vendor/lib3") "")
  (git-test/repositories:run! "" "mv" "lib3" "lib3.git")
  (git-status-test:take-folders!)
  (let ([n (count)])
    (git-status-test:press! "o a")
    (check-equal? '("Add submodule (remote url): " "Add submodules at path: " "Submodule name (default vendor/lib3): ") (asked))
    (check-equal? (list (list (git-submodules-test:path "repo/") "lib3")) (git-status-test:take-folders!))
    (test-runner:wait-until (lambda () (= (count) (+ n 2))))
    (git-status-test:settle!)
    (check-equal? (list (list "submodule" "add" "--name" "vendor/lib3" "--" (git-submodules-test:path "lib3.git") "vendor/lib3")
                        '("submodule" "absorbgitdirs" "vendor/lib3"))
                  (commands-since n)))
  (check (file-exists? (git-submodules-test:path "repo/.git/modules/vendor/lib3"))))

(test "o a whose git submodule add git refuses runs no absorbgitdirs"
  (answer! (git-submodules-test:path "nowhere.git") (git-submodules-test:path "repo/nowhere") "")
  (let ([n (count)])
    (git-status-test:press! "o a")
    (asked)
    (check-equal? (list (list "submodule" "add" "--name" "nowhere" "--" (git-submodules-test:path "nowhere.git") "nowhere")) (commands-since n))))

(test "o a asks for a URL and a module name with no whitespace"
  (answer! "a url")
  (check-equal? '((git-mode:read-word "Input contains whitespace")) (git-status-test:press-reporting! "o a"))
  (asked)
  (answer! (git-submodules-test:path "lib3.git") (git-submodules-test:path "repo/named") "a name")
  (let ([n (count)])
    (check-equal? '((git-mode:read-word "Input contains whitespace")) (git-status-test:press-reporting! "o a"))
    (check-equal? '() (commands-since n)))
  (asked))

(test "o a where the module's git folder is left from before asks whether to use, rename or trash it; t clones again"
  (git! "commit" "-qm" "Add lib3")
  (git! "submodule" "deinit" "-q" "-f" "--" "vendor/lib3")
  (git! "rm" "-qf" "--" "vendor/lib3")
  (git! "commit" "-qm" "Drop lib3")
  (git-submodules-test:refresh! repo)
  (answer! (git-submodules-test:path "lib3.git") (git-submodules-test:path "repo/vendor/lib3") "" "t")
  (let ([n (count)])
    (git-status-test:press! "o a")
    (check-equal? (list "Add submodule (remote url): " "Add submodules at path: " "Submodule name (default vendor/lib3): "
                        (string-append (git-submodules-test:path "repo/.git/modules/vendor/lib3") " already exists. "))
                  (asked))
    (test-runner:wait-until (lambda () (= (count) (+ n 2))))
    (git-status-test:settle!))
  (check (git-submodules-test:populated? "vendor/lib3")))

(test "f m and o f fetch the repository and its modules with --verbose --jobs=4; C-u f m shows the menu of arguments first"
  (git-status-test:press! "f m")
  (check-equal? '("fetch" "--recurse-submodules" "--verbose" "--jobs=4") (last-command))
  (git-status-test:press! "o f")
  (check-equal? '("fetch" "--recurse-submodules" "--verbose" "--jobs=4") (last-command))
  (git-status-test:press! "f C-u m")
  (check-equal? '(("Arguments" ("- v" "verbose" "*--verbose") ("- j" "number of jobs" "*--jobs=4")) ("Action" ("m" "fetch modules")))
                (transient-test:menu))
  (git-status-test:press! "- v m")
  (check-equal? '("fetch" "--recurse-submodules" "--jobs=4") (last-command)))

(test "o l shows the checked-out modules as a table sorted by path; RET visits a row's module"
  (git-status-test:press! "o l")
  (check-equal? "*git-modules: repo*" (git-status-test:shown-buffer))
  (let ([lines (git-status-test:status)])
    (check-equal? "Path                      Version                   Branch               B<P B<U B>P B>U S   B" (car lines))
    (check-equal? '("lib" "lib2" "vendor/lib3") (map (lambda (l) (let find ([i 0]) (if (char=? (string-ref l i) #\space) (substring l 0 i) (find (+ i 1))))) (cdr lines)))
    (check (git-status-test:contains? (cadr lines) (git-submodules-test:trimmed (utf8->string (git "repo/lib" "log" "-1" "--format=%h"))))))
  (git-status-test:go-to! "lib2")
  (git-status-test:press! "RET")
  (check-equal? "*git: lib2*" (git-status-test:shown-buffer))
  (back!))

(test "the module sections list modules with commits to pull from or push to their upstream, each module's commits under it"
  (git "repo/lib" "checkout" "-q" "main")
  (git "lib" "commit" "-q" "--allow-empty" "-m" "Upstream work")
  (git "repo/lib" "fetch" "-q")
  (git "repo/lib" "commit" "-q" "--allow-empty" "-m" "Local work")
  (show-modules!)
  (let ([lines (git-status-test:status)])
    (check (member "Modules unpulled from @{upstream} (1)" lines))
    (check (member "Modules unmerged into @{upstream} (1)" lines))
    (check (member "lib (1)…" lines)))
  (ui:show-section! (git-status-test:view) (git-status-test:section '(module . "lib") '(modules-unpulled-from-upstream . #f) '(modules . #f)))
  (git-status-test:settle!)
  (check (member (string-append (git-submodules-test:trimmed (utf8->string (git "repo/lib" "log" "-1" "--format=%h" "origin/main"))) " Upstream work")
                 (git-status-test:status))))

(define (drop-lib3!)
  (git! "commit" "-qm" "Add lib3 again")
  (git! "submodule" "deinit" "-q" "-f" "--" "vendor/lib3")
  (git! "rm" "-qf" "--" "vendor/lib3")
  (git! "commit" "-qm" "Drop lib3 again")
  (git-submodules-test:refresh! repo))

(test "o a where the module's git folder is left: r renames that folder aside and clones again"
  (drop-lib3!)
  (answer! (git-submodules-test:path "lib3.git") (git-submodules-test:path "repo/vendor/lib3") "" "r")
  (let ([n (count)])
    (git-status-test:press! "o a")
    (asked)
    (test-runner:wait-until (lambda () (= (count) (+ n 2))))
    (git-status-test:settle!))
  (check (exists (lambda (f) (and (> (string-length f) 5) (string=? "lib3-" (substring f 0 5))))
                 (directory-list (git-submodules-test:path "repo/.git/modules/vendor"))))
  (check (git-submodules-test:populated? "vendor/lib3")))

(test "o a where the module's git folder is left: u makes the working tree from it, then adds the module"
  (drop-lib3!)
  (answer! (git-submodules-test:path "lib3.git") (git-submodules-test:path "repo/vendor/lib3") "" "u")
  (let ([n (count)])
    (git-status-test:press! "o a")
    (asked)
    (test-runner:wait-until (lambda () (>= (count) (+ n 2))))
    (git-status-test:settle!))
  (check-equal? "gitdir: ../../.git/modules/vendor/lib3\n" (git-status-test:read-file "repo/vendor/lib3/.git"))
  (check-equal? "3\n" (git-status-test:read-file "repo/vendor/lib3/3.txt")))

(test "the dispatch menu lists o Submodule"
  (git-status:show repo)
  (git-status-test:settle!)
  (git-status-test:press! "?")
  (let ([groups (cdr (transient-test:menu))])
    (check (member '("o" "Submodule") (apply append (map (lambda (g) (if (string? (car g)) (cdr g) g)) groups)))))
  (git-status-test:press! "C-g"))
