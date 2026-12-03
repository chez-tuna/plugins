(import (tuna) (test) (eval-test caught-reports) (options) (buffers) (files) (files-test))

(define (joined parts separator)
  (fold-left (lambda (s part) (if (string=? s "") part (string-append s separator part))) "" parts))

(define (reverse-style base folders) (joined (cons base (reverse folders)) "•"))

(define home (path-last (getenv "HOME")))

(for-each files-test:folder! '("~/docs" "~/work" "~/x" "~/x/docs"))
(for-each (lambda (p) (files-test:write-text! p "n\n")) '("~/docs/n.txt" "~/work/n.txt" "~/x/docs/n.txt"))

(define docs (files:visit "~/docs/n.txt"))
(define work (files:visit "~/work/n.txt"))

(test "files:buffer-name-style, set, renames at once the buffers that share a name, with the base and its folders, outermost first"
  (check-equal? '("n.txt<docs>" "n.txt<work>") (map buffers:name (list docs work)))
  (options:set! files:buffer-name-style reverse-style)
  (check-equal? '("n.txt•docs" "n.txt•work") (map buffers:name (list docs work))))

(test "a third file goes a folder deeper for the whole group; a file left alone keeps its plain name"
  (let ([x-docs (files:visit "~/x/docs/n.txt")])
    (check-equal? (list (format "n.txt•docs•~a" home) (format "n.txt•work•~a" home) "n.txt•docs•x")
      (map buffers:name (list docs work x-docs)))
    (buffers:kill! x-docs))
  (check-equal? '("n.txt•docs" "n.txt•work") (map buffers:name (list docs work)))
  (buffers:kill! work)
  (check-equal? "n.txt" (buffers:name docs))
  (set! work (files:visit "~/work/n.txt"))
  (check-equal? '("n.txt•docs" "n.txt•work") (map buffers:name (list docs work))))

(define (folders! path)
  (let loop ([folder (files-test:expand path)])
    (unless (file-exists? folder)
      (loop (path-parent folder))
      (mkdir folder))))

(define given '())

(test "a name whose folders are all shared with another file's reaches the root: an empty folder name first, so the default style gives <>, as uniquify does"
  (options:set! files:buffer-name-style (lambda (base folders) (set! given (cons folders given)) (reverse-style base folders)))
  (let ([deep (string-append "~/sub" (getenv "HOME"))])
    (folders! deep)
    (files-test:write-text! "~/q.txt" "n\n")
    (files-test:write-text! (string-append deep "/q.txt") "n\n")
    (let* ([top (files:visit "~/q.txt")] [under (files:visit (string-append deep "/q.txt"))])
      (options:unset! files:buffer-name-style)
      (check (member '("") given))
      (check-equal? '("q.txt<>" "q.txt<sub>") (map buffers:name (list top under)))
      (buffers:kill! top)
      (buffers:kill! under))))

(test "a style that returns no string raises, naming the option, and leaves the names as they were"
  (let* ([before (map buffers:name (list docs work))]
         [reports (eval-test/caught-reports:during
                    (lambda () (options:set! files:buffer-name-style (lambda (base folders) #f))))])
    (check-equal? '(files:buffer-name-style)
      (map (lambda (c) (and (assertion-violation? c) (who-condition? c) (condition-who c))) reports))
    (check-equal? before (map buffers:name (list docs work)))
    (options:unset! files:buffer-name-style)))

(test "folders every file of a group shares at the end are left out before the depth is chosen, as uniquify strips a common suffix"
  (folders! "~/w1/tuna/plugins/src")
  (folders! "~/w2/tuna__x/plugins/src")
  (files-test:write-text! "~/w1/tuna/plugins/src/s.sls" "s\n")
  (files-test:write-text! "~/w2/tuna__x/plugins/src/s.sls" "s\n")
  (let ([one (files:visit "~/w1/tuna/plugins/src/s.sls")] [two (files:visit "~/w2/tuna__x/plugins/src/s.sls")])
    (check-equal? '("s.sls<tuna>" "s.sls<tuna__x>") (map buffers:name (list one two)))
    (options:set! files:buffer-name-style reverse-style)
    (check-equal? '("s.sls•tuna" "s.sls•tuna__x") (map buffers:name (list one two)))
    (options:unset! files:buffer-name-style)
    (buffers:kill! one)
    (buffers:kill! two)))

(test "a style that fails for one group leaves every group's names as they were, those before it too"
  (files-test:write-text! "~/m.txt" "m\n")
  (folders! (string-append "~/sub" (getenv "HOME")))
  (files-test:write-text! (string-append "~/sub" (getenv "HOME") "/m.txt") "m\n")
  (files-test:folder! "~/x/work")
  (files-test:write-text! "~/x/work/n.txt" "n\n")
  (files-test:write-text! "~/docs/p.txt" "p\n")
  (files-test:write-text! "~/work/p.txt" "p\n")
  (let* ([groups (list (files:visit "~/x/work/n.txt")
                       (files:visit "~/m.txt") (files:visit (string-append "~/sub" (getenv "HOME") "/m.txt"))
                       (files:visit "~/docs/p.txt") (files:visit "~/work/p.txt"))]
         [all (append (list docs work) groups)]
         [before (map buffers:name all)]
         [reports (eval-test/caught-reports:during
                    (lambda ()
                      (options:set! files:buffer-name-style
                        (lambda (base folders) (and (not (string=? "" (car folders))) (reverse-style base folders))))))])
    (check-equal? '(files:buffer-name-style)
      (map (lambda (c) (and (assertion-violation? c) (who-condition? c) (condition-who c))) reports))
    (check-equal? before (map buffers:name all))
    (options:unset! files:buffer-name-style)
    (for-each buffers:kill! groups)))

(test "the folders reach the root, and the empty name comes first, at the depth that takes the file's last folder, as uniquify adds its leading /"
  (let ([deeper (string-append "~/s" (getenv "HOME"))])
    (folders! deeper)
    (files-test:folder! "~/d")
    (for-each (lambda (p) (files-test:write-text! p "f\n")) (list "~/f.txt" (string-append deeper "/f.txt") "~/d/f.txt"))
    (let* ([buffers (map files:visit (list "~/f.txt" (string-append deeper "/f.txt") "~/d/f.txt"))]
           [home-path (getenv "HOME")])
      (check-equal? (list (format "f.txt<~a>" home-path)
                          (format "f.txt<~a>" (substring home-path 1 (string-length home-path)))
                          ;; Each name has as many folders as the others, so this
                          ;; one drops the home's first folder, however deep the
                          ;; home is.
                          (format "f.txt<~a/d>" (let ([second-slash (let next ([i 1]) (if (char=? #\/ (string-ref home-path i)) i (next (+ i 1))))])
                                                  (substring home-path (+ second-slash 1) (string-length home-path)))))
        (map buffers:name buffers))
      (for-each buffers:kill! buffers))))

(define (no-nul? name) (not (memv #\nul (string->list name))))

(test "a style that gives two groups one name names each group against the names the groups before it take, so every buffer gets a name of its own"
  (for-each (lambda (p) (files-test:write-text! p "x\n")) '("~/docs/notes.txt" "~/work/notes.txt" "~/docs/notes.md" "~/work/notes.md"))
  (let ([buffers (map files:visit '("~/docs/notes.txt" "~/work/notes.txt" "~/docs/notes.md" "~/work/notes.md"))])
    (options:set! files:buffer-name-style
      (lambda (base folders) (string-append (substring base 0 3) "<" (joined folders "/") ">")))
    (let ([names (map buffers:name buffers)])
      (check (for-all no-nul? names))
      (check (for-all (lambda (b name) (eq? b (buffers:find name))) buffers names))
      (check-equal? 4 (length (fold-left (lambda (seen n) (if (member n seen) seen (cons n seen))) '() names))))
    (options:unset! files:buffer-name-style)
    (check-equal? '("notes.txt<docs>" "notes.txt<work>" "notes.md<docs>" "notes.md<work>") (map buffers:name buffers))
    (for-each buffers:kill! buffers)))
