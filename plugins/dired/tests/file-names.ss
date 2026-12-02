(import (tuna) (test) (test-runner) (test-user) (options) (ask) (keys) (buffers) (views) (layout) (files) (completion)
        (dired) (dired-test))

(dired-test:touch! "names/a.txt" "a\n")
(dired-test:touch! "names/b.txt" "b\n")
(dired-test:touch! "names/full/inside.txt" "i\n")

(layout:switch-to-buffer (buffers:make "scratch" "s\n"))

(options:set! ask:yes-or-no-reader (dired-test:answer #t))

(keys:bind! keys:global "C-c d" dired:delete-file)
(keys:bind! keys:global "C-c r" dired:rename-file)
(keys:bind! keys:global "C-c c" dired:copy-file)
(keys:bind! keys:global "C-c j" dired:jump-to-file)

(define (answers . replies)
  (lambda (question . folder)
    (let ([reply (car replies)])
      (set! replies (cdr replies))
      (apply (dired-test:answer reply) question folder))))

(define (asked-and-said keys) (let ([said (dired-test:press-for-message! keys)]) (list (dired-test:questions) said)))

(test "d, r, c, + and j act on a file named in any read of file names, or found at point"
  (for-each
    (lambda (key command) (check (eq? command (keys:lookup-in (list completion:file-action-keymap) key))))
    '("d" "r" "c" "+" "j")
    (list dired:delete-file dired:rename-file dired:copy-file dired:make-folder dired:jump-to-file)))

(test "dired:delete-file reads a file name, then asks as dired:delete does and deletes it"
  (options:set! ask:file-name-reader (answers "~/names/a.txt"))
  (check-equal? '(("Delete file: " "Delete a.txt? ") "Deleted 1 file") (asked-and-said "C-c d"))
  (check-equal? #f (dired-test:exists? "names/a.txt")))

(test "dired:delete-file deletes a folder named with a final slash, asking about the files it holds"
  (options:set! ask:file-name-reader (answers "~/names/full/"))
  (check-equal? '(("Delete file: " "Delete full? " "Recursively delete full? ") "Deleted 1 file") (asked-and-said "C-c d"))
  (check-equal? #f (dired-test:exists? "names/full")))

(test "with files:delete-by-moving-to-trash?, dired:delete-file asks to move the file to the trash and does; C-u deletes it outright"
  (dired-test:touch! "names/e.txt" "e\n")
  (dired-test:touch! "names/f.txt" "f\n")
  (options:set! files:delete-by-moving-to-trash? #t)
  (options:set! ask:file-name-reader (answers "~/names/e.txt"))
  (check-equal? '(("Move file to trash: " "Trash e.txt? ") "Trashed 1 file") (asked-and-said "C-c d"))
  (check-equal? '(#f #t) (list (dired-test:exists? "names/e.txt") (dired-test:exists? ".local/share/Trash/files/e.txt")))
  (options:set! ask:file-name-reader (answers "~/names/f.txt"))
  (check-equal? '(("Delete file: " "Delete f.txt? ") "Deleted 1 file") (asked-and-said "C-u C-c d"))
  (check-equal? '(#f #f) (list (dired-test:exists? "names/f.txt") (dired-test:exists? ".local/share/Trash/files/f.txt")))
  (options:unset! files:delete-by-moving-to-trash?))

(test "the four commands take a path as typed, with ~ and a final slash, when called from code"
  (dired-test:touch! "names/g.txt" "g\n")
  (dired-test:touch! "names/gone/inside.txt" "i\n")
  (dired:copy-file "~/names/g.txt" "~/names/h.txt")
  (dired:rename-file "~/names/h.txt" "~/names/i.txt")
  (dired:delete-file "~/names/gone/" #f)
  (check-equal? '(#t #f #t #f) (map dired-test:exists? '("names/g.txt" "names/h.txt" "names/i.txt" "names/gone")))
  (dired:jump-to-file "~/names/i.txt" #f)
  (test-runner:wait-until (lambda () (equal? "i.txt" (dired-test:point-name))))
  (dired-test:questions)
  (layout:switch-to-buffer (buffers:find "scratch")))

(test "dired:rename-file reads the file, then its new name, and renames it; a buffer visiting it follows"
  (let ([visiting (files:visit (dired-test:home-path "names/b.txt"))])
    (options:set! ask:file-name-reader (answers "~/names/b.txt" "~/names/c.txt"))
    (check-equal? '(("Rename file: " "Rename b.txt to: ") "Moved 1 file") (asked-and-said "C-c r"))
    (check-equal? (list #f #t (dired-test:home-path "names/c.txt"))
                  (list (dired-test:exists? "names/b.txt") (dired-test:exists? "names/c.txt") (files:path visiting)))))

(test "dired:copy-file reads the file, then the copy's name, and copies it"
  (options:set! ask:file-name-reader (answers "~/names/c.txt" "~/names/d.txt"))
  (check-equal? '(("Copy file: " "Copy c.txt to: ") "Copied 1 file") (asked-and-said "C-c c"))
  (check-equal? '(#t #t) (list (dired-test:exists? "names/c.txt") (dired-test:exists? "names/d.txt"))))

(test "dired:jump-to-file reads a file name and shows the listing of its folder with point on it; a folder's is its parent's"
  (options:set! ask:file-name-reader (answers "~/names/d.txt"))
  (dired-test:press-until! "C-c j" (lambda () (equal? "d.txt" (dired-test:point-name))))
  (check-equal? (list (dired-test:home-path "names/")) (list (dired:folder (views:buffer (dired-test:view)))))
  (check-equal? '("Jump to file: ") (dired-test:questions))
  (options:set! ask:file-name-reader (answers "~/names/"))
  (dired-test:press-until! "C-c j" (lambda () (equal? "names" (dired-test:point-name))))
  (check-equal? (list (dired-test:home-path "")) (list (dired:folder (views:buffer (dired-test:view))))))

(test "C-u before dired:jump-to-file shows the listing in another view, which it selects"
  (layout:switch-to-buffer (buffers:find "scratch"))
  (let ([start (dired-test:view)])
    (options:set! ask:file-name-reader (answers "~/names/d.txt"))
    (dired-test:press-until! "C-u C-c j" (lambda () (equal? "d.txt" (dired-test:point-name))))
    (check-equal? (list #f "scratch") (list (eq? start (dired-test:view)) (buffers:name (views:buffer start))))
    (layout:delete-view)))
