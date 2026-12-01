(import (tuna) (test) (test-runner) (test-user) (options) (keys) (commands) (buffers) (views) (layout) (files)
        (completion) (completion-list) (file-picker) (buffer-picker) (command-picker) (dired) (runs) (shell-commands)
        (projects) (project-commands) (completion-test picking) (shell-commands-test) (projects-test trees))

(projects-test/trees:make!)

(define path projects-test/trees:path)

(define (view) (layout:selected-view))

(define (shown) (views:buffer (view)))

(define (shown-path) (files:path (shown)))

(define (question)
  (let ([shown (test-user:elements (test-user:screen) "minibuffer-question")])
    (and (pair? shown) (test-user:element-text (car shown)))))

(define (visit! name) (layout:switch-to-buffer (files:visit (path name))))

(test "C-x p is project-commands:keymap, whose keys run the project commands"
  (for-each
    (lambda (key command) (check (eq? command (keys:lookup (test-user:client) (string-append "C-x p " key)))))
    '("f" "b" "c" "!" "&" "x" "d" "D" "r")
    (list project-commands:find-file project-commands:switch-to-buffer project-commands:compile
          project-commands:shell-command project-commands:async-shell-command project-commands:execute-extended-command
          project-commands:find-folder project-commands:visit-root project-commands:query-replace-regexp))
  (check (eq? project-commands:keymap (keys:lookup (test-user:client) "C-x p"))))

(test "C-x p f reads a file of the project by its path from the root, and visits it in the selected view"
  (visit! "src/app/lib/a.ss")
  (test-user:press! "C-x p f")
  (check-equal? "Find file in ~/src/app/: " (question))
  (check-equal? (list completion:relative-file-category) (completion:session-categories (completion-test/picking:session)))
  (check (member "libs/lib/vendor/inner/inner.ss" (completion-test/picking:choices)))
  (test-user:type! "deep/b")
  (check-equal? '("lib/deep/b.ss") (completion-test/picking:choices))
  (completion-test/picking:press-until-ended! "RET" project-commands:find-file)
  (check-equal? (path "src/app/lib/deep/b.ss") (shown-path)))

(test "C-x p f matches as its category's default styles say, substring, until the user chooses styles"
  (visit! "src/app/lib/a.ss")
  (options:set! completion:styles (list completion:prefix))
  (test-user:press! "C-x p f")
  (test-user:type! "deep/b")
  (check-equal? '() (completion-test/picking:choices))
  (check-equal? '(cancelled) (completion-test/picking:quit!))
  (options:unset! completion:styles))

(test "C-x p f previews the selected file in the selected view, and a quit puts the view back"
  (visit! "src/app/lib/a.ss")
  (let ([v (view)])
    (test-user:press! "C-x p f")
    (test-user:type! "deep/b")
    (check-equal? '("lib/deep/b.ss") (completion-test/picking:choices))
    (test-runner:wait-until (lambda () (equal? (path "src/app/lib/deep/b.ss") (files:path (views:buffer v)))))
    (check (views:previewing? v)))
  (check-equal? '(cancelled) (completion-test/picking:quit!))
  (check-equal? (path "src/app/lib/a.ss") (shown-path)))

(test "what code passes is checked"
  (let ([app (projects:find (path "src/app"))])
    (check (completion:source? (project-commands:files app #f)))
    (check-raises assertion-violation? (project-commands:files "app" #f))
    (check-raises assertion-violation? (project-commands:buffers app 'view))
    (for-each (lambda (command) (check-raises assertion-violation? (command "app")))
              (list project-commands:compile project-commands:shell-command project-commands:async-shell-command
                    project-commands:execute-extended-command project-commands:visit-root))))

(test "a source of project-commands:file-sources may offer buffers, and C-x p f shows the buffer chosen"
  (let* ([notes (buffers:make "project notes" "n\n")]
         [offer (lambda (project display-view)
                  (completion:source (candidates (vector (cons (string-append (projects:name project) " notes") notes)))))])
    (visit! "src/app/lib/a.ss")
    (options:set! project-commands:file-sources (list project-commands:files offer))
    (test-user:press! "C-x p f")
    (test-user:type! "app notes")
    (check-equal? '("app notes") (completion-test/picking:choices))
    (completion-test/picking:press-until-ended! "RET" project-commands:find-file)
    (options:unset! project-commands:file-sources)
    (check (eq? notes (shown)))))

(test "C-x p b offers the project's buffers alone, the current one last, and shows the one chosen"
  (for-each (lambda (name) (files:visit (path name))) '("hg-thing/a.txt" "src/app/README"))
  (visit! "src/app/lib/a.ss")
  (test-user:press! "C-x p b")
  (check-equal? "Switch to buffer: " (question))
  (let ([choices (completion-test/picking:choices)])
    (check-equal? "a.ss" (car (last-pair choices)))
    (check-equal? '("README" "b.ss") (list-sort string<? (remove "a.ss" choices))))
  (test-user:type! "READ")
  (completion-test/picking:press-until-ended! "RET" project-commands:switch-to-buffer)
  (check-equal? (path "src/app/README") (shown-path)))

(define (compile-pwd! keys)
  (visit! "src/app/lib/a.ss")
  (test-user:press! keys)
  (test-user:press! "C-a C-k")
  (test-user:type! "pwd")
  (test-user:press! "RET"))

(test "C-x p c compiles in the project's root, in *compilation* unless project-commands:compile-buffer-name names one"
  (compile-pwd! "C-x p c")
  (let ([b (buffers:find "*compilation*")])
    (shell-commands-test:ended b)
    (check-equal? (path "src/app") (shell-commands-test:output b)))
  (options:set! project-commands:compile-buffer-name (lambda (project) (string-append "*compile " (projects:name project) "*")))
  (compile-pwd! "C-x p c")
  (options:unset! project-commands:compile-buffer-name)
  (let ([b (buffers:find "*compile app*")])
    (shell-commands-test:ended b)
    (check-equal? (path "src/app") (shell-commands-test:output b))))

(test "C-x p ! runs a shell command in the project's root"
  (visit! "src/app/lib/a.ss")
  (test-user:press! "C-x p !")
  (test-user:type! "pwd")
  (test-user:press! "RET")
  (test-runner:wait-until (lambda () (equal? (path "src/app") (shell-commands-test:message)))))

(test "C-x p & runs an async shell command in the project's root"
  (visit! "src/app/lib/a.ss")
  (test-user:press! "C-x p &")
  (test-user:type! "pwd")
  (test-user:press! "RET")
  (let ([b (buffers:find "*Async Shell Command*")])
    (shell-commands-test:ended b)
    (check-equal? (path "src/app") (shell-commands-test:output b))))

(define read-folder #f)

(commands:define-command (note-folder)
  "Notes files:directory of the current buffer."
  (set! read-folder (files:directory)))

(test "C-x p x runs a command with M-x, the project's root its folder"
  (visit! "src/app/lib/a.ss")
  (test-user:press! "C-x p x")
  (test-user:type! "note-folder")
  (test-user:press! "RET")
  (test-runner:wait-until (lambda () read-folder))
  (check-equal? (path "src/app/") read-folder))

(test "C-x p d visits a folder of the project, chosen by its path from the root"
  (visit! "src/app/lib/a.ss")
  (test-user:press! "C-x p d")
  (check-equal? "Find folder in ~/src/app/: " (question))
  (check-equal? (list completion:relative-file-category) (completion:session-categories (completion-test/picking:session)))
  (let ([choices (completion-test/picking:choices)])
    (check (for-all (lambda (folder) (member folder choices)) '("./" "lib/" "lib/deep/" "libs/lib/vendor/" "libs/lib/vendor/inner/"))))
  (test-user:type! "lib/deep/")
  (completion-test/picking:press-until-ended! "RET" project-commands:find-folder)
  (check-equal? (path "src/app/lib/deep/") (files:directory (shown))))

(test "C-x p D visits the project's root"
  (visit! "src/app/lib/deep/b.ss")
  (completion-test/picking:press-until-ended! "C-x p D" project-commands:visit-root)
  (check-equal? (path "src/app/") (files:directory (shown))))

(test "outside a project a command asks for a folder, and a folder in no project is a project of itself, listed with find, whose buffers are those under it"
  (visit! "notes/n.txt")
  (test-user:press! "C-x p D")
  (check-equal? "Project folder: " (question))
  (completion-test/picking:press-until-ended! "RET" project-commands:visit-root)
  (check-equal? (path "notes/") (files:directory (shown)))
  (visit! "notes/n.txt")
  (test-user:press! "C-x p f")
  (test-user:press! "RET")
  (check-equal? "Find file in ~/notes/: " (question))
  (check-equal? '("n.txt" "proj/.project" "proj/p.txt") (list-sort string<? (completion-test/picking:choices)))
  (check-equal? '(cancelled) (completion-test/picking:quit!))
  (files:visit (path "notes/proj/p.txt"))
  (visit! "notes/n.txt")
  (test-user:press! "C-x p b")
  (test-user:press! "RET")
  (check-equal? "Switch to buffer: " (question))
  (check-equal? '("~/notes/" "p.txt" "n.txt") (completion-test/picking:choices))
  (test-user:type! "p.txt")
  (completion-test/picking:press-until-ended! "RET" project-commands:switch-to-buffer)
  (check-equal? (path "notes/proj/p.txt") (shown-path)))
