(import (tuna) (test) (eval-test caught-reports) (test-runner) (test-user) (options) (ask) (buffers) (views) (layout)
        (echo-area) (minibuffer) (completion) (files) (dired) (dired-test))

(define (lines) (dired-test:shown-lines))

(define (asked-and-said keys) (let ([said (dired-test:press-for-message! keys)]) (list (dired-test:questions) said)))

(dired-test:touch! "ops/a.txt" "a\n")
(dired-test:touch! "ops/b.txt" "b\n")
(dired-test:touch! "ops/c.txt" "c\n")

(layout:switch-to-buffer (dired:visit (dired-test:home-path "ops")))

(options:set! ask:yes-or-no-reader (dired-test:answer #t))

(test "by default, R and C of several files into a missing folder say it is not a folder, and ask and make nothing"
  (dired-test:goto! "a.txt")
  (options:set! ask:file-name-reader (dired-test:answer "~/ops/new"))
  (check-equal? '("~/ops/new is not a folder" 1) (dired-test:refused "2 C"))
  (check-equal? '(("Copy [next 2 files] to: ") #f) (list (dired-test:questions) (dired-test:exists? "ops/new"))))

(test "with ask, C of several files into a missing folder asks to create it, makes it and the folders above it, and copies into it; the listing above shows the first folder made"
  (options:set! dired:create-destination-folders (dired:folder-creation ask))
  (dired-test:goto! "a.txt")
  (options:set! ask:file-name-reader (dired-test:answer "~/ops/new/sub/"))
  (check-equal? '(("Copy [next 2 files] to: " "Create destination folder ~/ops/new/sub/? ") "Copied 2 files") (asked-and-said "2 C"))
  (check-equal? '(#t #t) (list (dired-test:exists? "ops/new/sub/a.txt") (dired-test:exists? "ops/new/sub/b.txt")))
  (test-runner:wait-until (lambda () (member "  new" (lines))))
  (check-equal? '("  ." "  .." "  a.txt" "  b.txt" "  c.txt" "  new") (lines)))

(test "with ask declined, the operation refuses the folder as when the option is never, and makes nothing"
  (options:set! ask:yes-or-no-reader (dired-test:answer #f))
  (dired-test:goto! "a.txt")
  (options:set! ask:file-name-reader (dired-test:answer "~/ops/other/"))
  (check-equal? '("~/ops/other/ is not a folder" 1) (dired-test:refused "2 R"))
  (check-equal? '(("Move [next 2 files] to: " "Create destination folder ~/ops/other/? ") #f #t)
    (list (dired-test:questions) (dired-test:exists? "ops/other") (dired-test:exists? "ops/a.txt")))
  (options:set! ask:yes-or-no-reader (dired-test:answer #t)))

(test "with always, the folder is made with no question"
  (options:set! dired:create-destination-folders (dired:folder-creation always))
  (dired-test:goto! "a.txt")
  (options:set! ask:file-name-reader (dired-test:answer "~/ops/kept"))
  (check-equal? '(("Copy [next 2 files] to: ") "Copied 2 files") (asked-and-said "2 C"))
  (check (dired-test:exists? "ops/kept/b.txt"))
  (options:set! dired:create-destination-folders (dired:folder-creation ask)))

(test "one file renamed to a name in a missing folder asks for the folder that holds it, then moves the file there"
  (dired-test:goto! "c.txt")
  (options:set! ask:file-name-reader (dired-test:answer "~/ops/m/c2.txt"))
  (check-equal? '(("Rename c.txt to: " "Create destination folder ~/ops/m/? ") "Moved 1 file") (asked-and-said "R"))
  (check-equal? '(#t #f) (list (dired-test:exists? "ops/m/c2.txt") (dired-test:exists? "ops/c.txt"))))

(test "one file to a missing folder named with a final slash moves into it under ask, and is refused under never"
  (dired-test:goto! "b.txt")
  (options:set! ask:file-name-reader (dired-test:answer "~/ops/n/"))
  (check-equal? '(("Rename b.txt to: " "Create destination folder ~/ops/n/? ") "Moved 1 file") (asked-and-said "R"))
  (check (dired-test:exists? "ops/n/b.txt"))
  (options:set! dired:create-destination-folders (dired:folder-creation never))
  (dired-test:goto! "a.txt")
  (options:set! ask:file-name-reader (dired-test:answer "~/ops/o/"))
  (check-equal? '("~/ops/o/ is not a folder" 1) (dired-test:refused "R"))
  (check-equal? '(("Rename a.txt to: ") #f) (list (dired-test:questions) (dired-test:exists? "ops/o")))
  (options:set! dired:create-destination-folders (dired:folder-creation ask)))

(test "declining the folder of one file's new name leaves the file where it was, and the failure names it"
  (options:set! ask:yes-or-no-reader (dired-test:answer #f))
  (dired-test:goto! "a.txt")
  (options:set! ask:file-name-reader (dired-test:answer "~/ops/p/a.txt"))
  (let ([result (asked-and-said "R")])
    (check-equal? '("Rename a.txt to: " "Create destination folder ~/ops/p/? ") (car result))
    (check (dired-test:starts-with? "1 of 1 file failed: Cannot move a.txt: " (cadr result))))
  (check-equal? '(#f #t) (list (dired-test:exists? "ops/p") (dired-test:exists? "ops/a.txt")))
  (options:set! ask:yes-or-no-reader (dired-test:answer #t)))

(test "a destination folder that exists asks nothing more"
  (dired-test:goto! "a.txt")
  (options:set! ask:file-name-reader (dired-test:answer "~/ops/new/"))
  (check-equal? '(("Copy a.txt to: ") "Copied 1 file") (asked-and-said "C")))

(test "a listing of the folder above the first folder made, elsewhere than the files' own folder, shows it"
  (dired-test:folder! "other")
  (let ([other (dired:visit (dired-test:home-path "other"))])
    (dired-test:goto! "a.txt")
    (options:set! ask:file-name-reader (dired-test:answer "~/other/new/deeper/"))
    (check-equal? '(("Copy a.txt to: " "Create destination folder ~/other/new/deeper/? ") "Copied 1 file") (asked-and-said "C"))
    (check-equal? '("  ." "  .." "  new") (dired-test:lines other))))

(test "the option takes only a dired:folder-creation name"
  (check-raises assertion-violation? (options:set! dired:create-destination-folders 'sometimes)))
