(import (tuna) (test) (hooks) (buffers) (files) (files-test))

(define %rename (begin (load-shared-object #f) (foreign-procedure "rename" (string string) int)))

(define asked '())

(define renames '())

(hooks:add! files:after-rename (lambda (from to) (set! renames (cons (list from to) renames))))

(define (tracked-renamer from to)
  (set! asked (cons (list from to) asked))
  (and (string=? (files-test:expand "~/tracked/") (substring from 0 (min (string-length from) (string-length (files-test:expand "~/tracked/")))))
       (begin (%rename from to) #t)))

(hooks:add! files:renamers tracked-renamer)

(define (raised thunk)
  (guard (c [(error? c) (list (condition-who c) (condition-message c))])
    (thunk)))

(define (taken) (let ([a (reverse asked)] [r (reverse renames)]) (set! asked '()) (set! renames '()) (list a r)))

(files-test:folder! "~/tracked")
(files-test:folder! "~/plain")

(test "an entry that claims the path moves it; the buffers visiting it follow, still modified, and files:after-rename runs once"
  (files-test:write-text! "~/tracked/a.txt" "a\n")
  (let ([a (files:visit "~/tracked/a.txt")])
    (buffers:replace! a 1 1 "1 ")
    (files:rename-file-through-version-control "~/tracked/a.txt" "~/tracked/b.txt")
    (let ([pair (list (files-test:expand "~/tracked/a.txt") (files-test:expand "~/tracked/b.txt"))])
      (check-equal? (list (list pair) (list pair)) (taken)))
    (check-equal? (list (files-test:expand "~/tracked/b.txt") "b.txt" #t '("b.txt"))
      (list (files:path a) (buffers:name a) (buffers:modified? a) (files-test:folder-files "~/tracked")))))

(test "a path no entry claims is renamed as files:rename-file renames it"
  (files-test:write-text! "~/plain/p.txt" "p\n")
  (let ([p (files:visit "~/plain/p.txt")])
    (files:rename-file-through-version-control "~/plain/p.txt" "~/plain/q.txt")
    (let ([pair (list (files-test:expand "~/plain/p.txt") (files-test:expand "~/plain/q.txt"))])
      (check-equal? (list (list pair) (list pair)) (taken)))
    (check-equal? (list (files-test:expand "~/plain/q.txt") '("q.txt")) (list (files:path p) (files-test:folder-files "~/plain")))))

(test "an existing target raises file exists before any entry is asked, and is replaced only with no-fail"
  (files-test:write-text! "~/tracked/c.txt" "c\n")
  (check-equal? '(files:rename-file-through-version-control "file exists")
    (raised (lambda () (files:rename-file-through-version-control "~/tracked/b.txt" "~/tracked/c.txt"))))
  (check-equal? '(() ()) (taken))
  (check-equal? '("b.txt" "c.txt") (files-test:folder-files "~/tracked"))
  (files:rename-file-through-version-control "~/tracked/b.txt" "~/tracked/c.txt" (file-options no-fail))
  (check-equal? '(("c.txt") "a\n") (list (files-test:folder-files "~/tracked") (files-test:read-text "~/tracked/c.txt")))
  (taken))

(test "a target another buffer visits is refused before any entry is asked, and nothing moves"
  (files-test:write-text! "~/tracked/d.txt" "d\n")
  (let ([d (files:visit "~/tracked/d.txt")])
    (check-raises files:visited-elsewhere-condition?
      (files:rename-file-through-version-control "~/tracked/c.txt" "~/tracked/d.txt" (file-options no-fail)))
    (check-equal? (list '(() ()) '("c.txt" "d.txt") (files-test:expand "~/tracked/d.txt"))
      (list (taken) (files-test:folder-files "~/tracked") (files:path d)))))

(test "an entry's refusal leaves the path and its buffers where they were"
  (let ([refuse (lambda (from to) (error 'refusing-renamer "Please update files before moving them"))])
    (hooks:add! files:renamers refuse -10)
    (check-equal? '(refusing-renamer "Please update files before moving them")
      (raised (lambda () (files:rename-file-through-version-control "~/tracked/c.txt" "~/tracked/e.txt"))))
    (hooks:remove! files:renamers refuse)
    (check-equal? (list '(() ()) '("c.txt" "d.txt")) (list (taken) (files-test:folder-files "~/tracked")))))

(define (moving-inside-renamer from to)
  (and (string=? (files-test:expand "~/inside/") (substring from 0 (min (string-length from) (string-length (files-test:expand "~/inside/")))))
       (begin
         (set! asked (cons (list from to) asked))
         (%rename from (if (file-directory? to) (string-append to "/" (path-last from)) to))
         #t)))

(hooks:add! files:renamers moving-inside-renamer -5)

(files-test:folder! "~/inside")

(test "with no-fail, a file onto a folder, a folder onto a file and a folder onto a folder holding files are refused before any entry is asked, as a plain rename refuses them"
  (files-test:write-text! "~/inside/f.txt" "f\n")
  (files-test:folder! "~/inside/d")
  (files-test:write-text! "~/inside/d/held.txt" "h\n")
  (files-test:folder! "~/inside/e")
  (files-test:folder! "~/inside/s")
  (files-test:write-text! "~/inside/s/s.txt" "s\n")
  (for-each
    (lambda (from to)
      (check-raises i/o-filename-error? (files:rename-file-through-version-control from to (file-options no-fail)))
      (check-raises i/o-filename-error? (files:rename-file from to (file-options no-fail))))
    '("~/inside/f.txt" "~/inside/f.txt" "~/inside/s" "~/inside/s")
    '("~/inside/d" "~/inside/e" "~/inside/f.txt" "~/inside/d"))
  (check-equal? (list '(() ()) '("d" "e" "f.txt" "s") '("held.txt") '() '("s.txt"))
    (list (taken) (files-test:folder-files "~/inside") (files-test:folder-files "~/inside/d") (files-test:folder-files "~/inside/e")
          (files-test:folder-files "~/inside/s"))))

(test "with no-fail, a folder onto an empty folder replaces it, where the entry's move would have put it inside"
  (files:rename-file-through-version-control "~/inside/s" "~/inside/e" (file-options no-fail))
  (check-equal? (list '("d" "e" "f.txt") '("s.txt"))
    (list (files-test:folder-files "~/inside") (files-test:folder-files "~/inside/e")))
  (taken))
