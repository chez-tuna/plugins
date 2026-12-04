(import (tuna) (test) (test-runner) (options) (processes) (projects) (projects-test trees))

(projects-test/trees:make!)

(define app-files
  '(".gitignore" ".gitmodules" ".hidden" "README" "lib/a.ss" "lib/deep/b.ss" "notes.txt" "odd\nname" "pkg/go.mod" "pkg/main.go"
    "libs/lib/.gitmodules" "libs/lib/lib.ss" "libs/lib/vendor/inner/inner.ss"))

(define (app-files-but . left-out)
  (list-sort string<? (remp (lambda (path) (member path left-out)) app-files)))

(define (app-listing) (projects-test/trees:listed-in "src/app"))

(test "with projects:include-untracked? off, a git listing leaves untracked files out and keeps the tracked ones"
  (check-equal? (app-files-but) (app-listing))
  (options:with ([projects:include-untracked? #f])
    (check-equal? (app-files-but "notes.txt") (app-listing))))

(test "a pattern of projects:extra-ignores leaves out the files of that name at any depth, in merged submodules too"
  (options:with ([projects:extra-ignores (list "*.ss")])
    (check-equal? (app-files-but "lib/a.ss" "lib/deep/b.ss" "libs/lib/lib.ss" "libs/lib/vendor/inner/inner.ss") (app-listing))))

(test "a pattern ending in / leaves out the files under a folder of that name, in the path from the root, so a merged submodule under one goes"
  (options:with ([projects:extra-ignores (list "lib/")])
    (check-equal? (app-files-but "lib/a.ss" "lib/deep/b.ss" "libs/lib/.gitmodules" "libs/lib/lib.ss" "libs/lib/vendor/inner/inner.ss")
                  (app-listing))))

(test "a name without / leaves out the files and the folders of that name, a merged submodule's included"
  (options:with ([projects:extra-ignores (list "deep")])
    (check-equal? (app-files-but "lib/deep/b.ss") (app-listing)))
  (options:with ([projects:extra-ignores (list "inner")])
    (check-equal? (app-files-but "libs/lib/vendor/inner/inner.ss") (app-listing)))
  (options:with ([projects:extra-ignores (list "sub")])
    (check-equal? '("a.txt" "link-to-file") (projects-test/trees:listed-in "hg-thing"))))

(test "a pattern with a / inside matches the path from the root across a merged submodule's own path"
  (options:with ([projects:extra-ignores (list "lib/vendor/")])
    (check-equal? (app-files-but "libs/lib/vendor/inner/inner.ss") (app-listing)))
  (options:with ([projects:extra-ignores (list "lib/lib.ss")])
    (check-equal? (app-files-but "libs/lib/lib.ss") (app-listing))))

(test "a pattern starting with ./ is anchored at the root, inside a merged submodule only for a path under it, and at a root an extra marker makes"
  (projects-test/trees:write-file! "src/app/lib/README" "r\n")
  (projects-test/trees:write-file! "src/app/libs/lib/README" "r\n")
  (let ([with-readmes (lambda (left-out) (list-sort string<? (append '("lib/README" "libs/lib/README") left-out)))])
    (options:with ([projects:extra-ignores (list "./README")])
      (check-equal? (with-readmes (app-files-but "README")) (app-listing)))
    (options:with ([projects:extra-ignores (list "./libs/lib/lib.ss" "./libs/lib/vendor/")])
      (check-equal? (with-readmes (app-files-but "libs/lib/lib.ss" "libs/lib/vendor/inner/inner.ss")) (app-listing)))
    (options:with ([projects:extra-ignores (list "./libs/")])
      (check-equal? (remove "libs/lib/README" (with-readmes (app-files-but "libs/lib/.gitmodules" "libs/lib/lib.ss" "libs/lib/vendor/inner/inner.ss")))
                    (app-listing))))
  (projects-test/trees:run! "src/app" "rm" "lib/README" "libs/lib/README")
  (options:with ([projects:extra-root-markers (list "go.mod")] [projects:extra-ignores (list "./main.go")])
    (check-equal? '("go.mod") (projects-test/trees:listed-in "src/app/pkg"))))

(test "a find listing leaves out projects:extra-ignores with projects:ignores"
  (options:with ([projects:extra-ignores (list "*.txt")])
    (check-equal? '("link-to-file") (projects-test/trees:listed-in "hg-thing"))))

(test "the options take only what they describe"
  (for-each
    (lambda (bad)
      (check-raises assertion-violation? (options:set! projects:extra-ignores bad))
      (check-raises assertion-violation? (options:set! projects:ignores bad)))
    (list "*.ss" (list "") (list 'x) '(a . b) (list "/README") (list "/build/") (list "deep/./b.ss") (list "a//b")
          (list "../x") (list "x/..") (list "./") (list "././x")))
  (options:with ([projects:extra-ignores (list "./x/" "x/" "*" "./a/b")])
    (check-equal? (list "./x/" "x/" "*" "./a/b") (projects:extra-ignores)))
  (check-raises assertion-violation? (options:set! projects:include-untracked? 'yes)))

(define gnu-find? (let-values ([(status output errors) (processes:run "find" '("--version"))]) (eqv? status 0)))

(unless gnu-find?
  (test-runner:skip-test "the find lister leaves out what git does for [[:alpha:]\\]ib/" "BSD find reads a \\ in a class otherwise"))

(test "both listers leave out the same files for the same patterns, a * matching across / as find's -path matches"
  (for-each (lambda (name) (projects-test/trees:write-file! (string-append "src/app/" name) "x\n"))
    '("docs/top.html" "docs/a/b.html" "x/docs/y/z.html" "tmp/t" "sub/tmp/y" "a/c/d/b/f.txt" "a/b"
      "libs/lib/docs/q/r.html" "libs/lib/tmp/t" "a[x" "libs/lib/b[x" "libs/lib/vendor/inner/c[x"))
  (let* ([by-find (projects:make-project (projects-test/trees:path "src/app") projects:list-with-find)]
         [all (app-listing)])
    (for-each
      (lambda (ignores)
        (options:with ([projects:extra-ignores ignores])
          (check-equal? (list ignores (filter (lambda (path) (member path all)) (projects-test/trees:listed by-find)))
                        (list ignores (app-listing)))))
      (list '("*.ss") '("lib/") '("deep") '("inner") '("lib/vendor/") '("lib/lib.ss") '("./README") '("./libs/lib/lib.ss")
            '("./libs/") '("l?b/") '("[a-l]ib/") '("docs/*.html") '("*/tmp/") '("a/*/b") '("./*/tmp/") '("./libs/*/docs/")
            '("*/lib/*.html") '("lib*") '("[!a-k]ib/") '("*") '("inner?/") '("lib?/") '("[[:alpha:]]ib/")
            '("*[x") '("[]]x") '("*[[:digit:]x")
            ;; BSD find's fnmatch, which macOS has, reads a \ inside a class
            ;; otherwise than GNU's.
            (if gnu-find? '("[[:alpha:]\\]ib/") '("*.ss"))))
    (options:with ([projects:extra-ignores '("docs/*.html" "*/tmp/")])
      (check-equal? '()
                    (filter (lambda (path) (member path (app-listing)))
                            '("docs/a/b.html" "x/docs/y/z.html" "tmp/t" "sub/tmp/y" "libs/lib/docs/q/r.html" "libs/lib/tmp/t")))))
  (projects-test/trees:run! "src/app" "rm" "-rf" "docs" "x" "tmp" "sub" "a" "a[x" "libs/lib/docs" "libs/lib/tmp" "libs/lib/b[x"
                             "libs/lib/vendor/inner/c[x"))
