(import (tuna) (test) (test-user) (hooks) (options) (ask) (buffers) (layout) (files) (dired) (dired-test))

(define %rename (begin (load-shared-object #f) (foreign-procedure "rename" (string string) int)))

(define claimed '())

(define (vc-renamer from to)
  (let ([root (dired-test:home-path "vc/")])
    (and (<= (string-length root) (string-length from)) (string=? root (substring from 0 (string-length root)))
         (begin
           (set! claimed (cons (list (path-last from) (path-last to)) claimed))
           (%rename from to)
           #t))))

(hooks:add! files:renamers vc-renamer)

(define (taken-claims) (let ([c (reverse claimed)]) (set! claimed '()) c))

(define (asked-and-said keys) (let ([said (dired-test:press-for-message! keys)]) (list (dired-test:questions) said)))

(dired-test:touch! "vc/a.txt" "a\n")
(dired-test:touch! "vc/b.txt" "b\n")
(dired-test:touch! "vc/c.txt" "c\n")
(dired-test:folder! "vc/into")

(layout:switch-to-buffer (dired:visit (dired-test:home-path "vc")))

(test "with dired:rename-through-version-control? #f, R renames as files:rename-file and asks no renamer"
  (dired-test:goto! "a.txt")
  (options:set! ask:file-name-reader (dired-test:answer "~/vc/a2.txt"))
  (check-equal? '(("Rename a.txt to: ") "Moved 1 file") (asked-and-said "R"))
  (check-equal? (list '() '("  ." "  .." "  a2.txt" "  b.txt" "  c.txt" "  into")) (list (taken-claims) (dired-test:shown-lines))))

(test "with the option #t, R moves the path through the renamer that claims it, and the listing is read again"
  (options:set! dired:rename-through-version-control? #t)
  (dired-test:goto! "a2.txt")
  (options:set! ask:file-name-reader (dired-test:answer "~/vc/a.txt"))
  (check-equal? '(("Rename a2.txt to: ") "Moved 1 file") (asked-and-said "R"))
  (check-equal? (list '(("a2.txt" "a.txt")) '("  ." "  .." "  a.txt" "  b.txt" "  c.txt" "  into"))
    (list (taken-claims) (dired-test:shown-lines))))

(test "onto an existing file, R asks Overwrite before any renamer: n leaves both, y moves it through the renamer"
  (dired-test:goto! "a.txt")
  (options:set! ask:file-name-reader (dired-test:answer "~/vc/b.txt"))
  (options:set! ask:y-or-n-reader (dired-test:answer #f))
  (check-equal? '(("Rename a.txt to: " "Overwrite ~/vc/b.txt? ") "Moved 0 files; declined a.txt") (asked-and-said "R"))
  (check-equal? (list '() "b\n") (list (taken-claims) (call-with-input-file (dired-test:home-path "vc/b.txt") get-string-all)))
  (options:set! ask:y-or-n-reader (dired-test:answer #t))
  (check-equal? '(("Rename a.txt to: " "Overwrite ~/vc/b.txt? ") "Moved 1 file") (asked-and-said "R"))
  (check-equal? (list '(("a.txt" "b.txt")) "a\n" '("  ." "  .." "  b.txt" "  c.txt" "  into"))
    (list (taken-claims) (call-with-input-file (dired-test:home-path "vc/b.txt") get-string-all) (dired-test:shown-lines))))

(test "onto a file another buffer visits, R is refused as a plain rename is, before Overwrite or any renamer"
  (let ([c (files:visit (dired-test:home-path "vc/c.txt"))])
    (dired-test:goto! "b.txt")
    (options:set! ask:file-name-reader (dired-test:answer "~/vc/c.txt"))
    (check-equal? '(("Rename b.txt to: ") "1 of 1 file failed: Cannot move b.txt: another buffer visits c.txt") (asked-and-said "R"))
    (check-equal? (list '() (dired-test:home-path "vc/c.txt")) (list (taken-claims) (files:path c)))
    (buffers:kill! c)))

(test "several marked files moved into a folder go one by one through the renamer"
  (dired-test:goto! "b.txt")
  (test-user:press! "m m")
  (options:set! ask:file-name-reader (dired-test:answer "~/vc/into/"))
  (check-equal? '(("Move * [2 files] to: ") "Moved 2 files") (asked-and-said "R"))
  (check-equal? (list '(("b.txt" "b.txt") ("c.txt" "c.txt")) '("b.txt" "c.txt"))
    (list (taken-claims) (list-sort string<? (directory-list (dired-test:home-path "vc/into")))))
  (options:unset! dired:rename-through-version-control?))
