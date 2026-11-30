(import (tuna) (test) (test-runner) (test-user) (options) (hooks) (tables) (modes) (ask) (buffers) (views) (layout)
        (echo-area) (minibuffer) (completion) (files) (files attributes) (dired) (dired-test))

(define (lines) (dired-test:shown-lines))

(define (hidden-shown) (dired-test:drawn-texts "dired-hidden"))

(define (stale? listing) (buffers:with-buffer listing ((buffers:stale-function) listing)))

(for-each (lambda (name) (dired-test:touch! (string-append "o/" name) "x\n")) '("a.txt" "b.o" "#a#" ".#b" ".hidden"))

(define b (dired:visit (dired-test:home-path "o")))

(layout:switch-to-buffer b)

(test "with dired:omit? off, as by default, every name shows and the header names nothing hidden"
  (check-equal? #f (dired:omit?))
  (check-equal? '("  ." "  .." "  #a#" "  .#b" "  .hidden" "  a.txt" "  b.o") (lines))
  (check-equal? '() (hidden-shown)))

(define (omitting? listing) (buffers:with-buffer listing (dired:omit?)))

(test "C-x M-o hides ., .., and auto-save and lock files, as dired:default-omitted? says, and the header says how many; again shows them"
  (dired-test:press-until-listed! "C-x M-o")
  (check-equal? '(#t "Omit") (list (omitting? b) (tables:ref modes:lighters dired:omit? #f)))
  (check-equal? '("  .hidden" "  a.txt" "  b.o") (lines))
  (check-equal? '("4 files hidden") (hidden-shown))
  (dired-test:press-until-listed! "C-x M-o")
  (check-equal? '("  ." "  .." "  #a#" "  .#b" "  .hidden" "  a.txt" "  b.o") (lines))
  (check-equal? '() (hidden-shown)))

(define (object-file? path attributes)
  (let ([name (path-last path)])
    (and (> (string-length name) 2) (string=? ".o" (substring name (- (string-length name) 2) (string-length name))))))

(test "an entry of dired:omitted, called with each entry's path and attributes, hides what it returns true for; a local entry hides only in its listing"
  (dired-test:touch! "o2/c.o" "c\n")
  (let ([other (dired:visit (dired-test:home-path "o2"))])
    (dired:toggle-omit other)
    (buffers:with-buffer b (hooks:add-local! dired:omitted object-file?))
    (dired-test:press-until-listed! "C-x M-o")
    (check-equal? '("  .hidden" "  a.txt") (lines))
    (check-equal? '("5 files hidden") (hidden-shown))
    (test-runner:wait-until (lambda () (equal? '("  c.o") (dired-test:lines other))))
    (buffers:kill! other)))

(test "an entry marked when the folder is read is never hidden"
  (dired-test:press-until-listed! "C-x M-o")
  (dired-test:goto! "b.o")
  (test-user:press! "m")
  (dired-test:press-until-listed! "C-x M-o")
  (check-equal? '("  .hidden" "  a.txt" "* b.o") (lines))
  (check-equal? '("4 files hidden") (hidden-shown))
  (test-user:press! "U"))

(test "a copy the hook would hide shows while it keeps its mark C, as any marked entry does, and is hidden once unmarked"
  (dired-test:goto! "a.txt")
  (options:set! ask:file-name-reader (dired-test:answer "~/o/copy.o"))
  (dired-test:press-for-message! "C")
  (test-runner:wait-until (lambda () (member "C copy.o" (lines))))
  (dired-test:press-until-listed! "g")
  (check (member "C copy.o" (lines)))
  (test-user:press! "U")
  (dired-test:press-until-listed! "g")
  (check-equal? #f (member "  copy.o" (lines)))
  (delete-file (dired-test:home-path "o/copy.o"))
  (options:unset! ask:file-name-reader))

(test "a listing with hidden entries is not stale, and a new file the hook hides stays hidden after g"
  (dired-test:press-until-listed! "g")
  (check-equal? #f (stale? b))
  (dired-test:touch! "o/d.o" "d\n")
  (check-equal? #t (stale? b))
  (dired-test:press-until-listed! "g")
  (check-equal? '(#f ("  .hidden" "  a.txt") ("6 files hidden")) (list (stale? b) (lines) (hidden-shown))))

(test "options:set! of dired:omit? reads again the listings whose value it changes"
  (dired-test:touch! "o3/e.txt" "e\n")
  (let ([third (dired:visit (dired-test:home-path "o3"))])
    (options:set! dired:omit? #t)
    (test-runner:wait-until (lambda () (equal? '("  e.txt") (dired-test:lines third))))
    (options:unset! dired:omit?)
    (test-runner:wait-until (lambda () (equal? '("  ." "  .." "  e.txt") (dired-test:lines third))))
    (buffers:kill! third)))

(test "C-x C-j from a file the listing of its folder hides turns dired:omit? off there and puts point on the file"
  (let ([file (files:visit (dired-test:home-path "o/d.o"))])
    (layout:switch-to-buffer file)
    (dired-test:press-until-shown! "C-x C-j" "~/o/")
    (test-runner:wait-until (lambda () (equal? "d.o" (dired-test:point-name))))
    (check-equal? #f (omitting? b))
    (buffers:kill! file)))

(define (dot? path attributes) (string=? "." (path-last path)))

(test "removing dired:default-omitted? and adding a predicate of one's own hides that alone"
  (buffers:with-buffer b (hooks:remove-local! dired:omitted object-file?))
  (hooks:remove! dired:omitted dired:default-omitted?)
  (hooks:add! dired:omitted dot?)
  (dired-test:press-until-listed! "C-x M-o")
  (check-equal? '("  .." "  #a#" "  .#b" "  .hidden" "  a.txt" "  b.o" "  d.o") (lines))
  (check-equal? '("1 file hidden") (hidden-shown)))

(test "dired:default-omitted? takes ., .., and names that start with # or .#; the public names check their arguments"
  (let ([a (read-file-attributes (dired-test:home-path "o/a.txt"))])
    (check-equal? '(#t #t #t #t #f #f #f)
      (map (lambda (name) (and (dired:default-omitted? (dired-test:home-path (string-append "o/" name)) a) #t))
           '("." ".." "#a#" ".#b" ".hidden" "a#" "a.txt"))))
  (check-raises assertion-violation? (dired:default-omitted? 'a #f))
  (check-raises assertion-violation? (dired:toggle-omit (buffers:make "plain" ""))))
