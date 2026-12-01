(import (tuna) (test) (test-user) (test-runner) (options) (saved) (keys) (faces) (files) (minibuffer) (completion) (projects)
        (file-picker) (minibuffer-test reading) (completion-test picking) (file-picker-test tree))

(define (home name) (file-picker-test/tree:path name))

(file-picker-test/tree:make-folder! "notes/.hg")
(file-picker-test/tree:write-file! "top.txt" "")
(saved:set! projects:known-roots (list (home "code/tuna/") (home "notes/")))
(saved:set! files:recent-files
  (map home '("src/text.txt" "code/tuna/main.sls" "notes/sub/b.sls" "top.txt" "src/blob.bin")))

(define (choices) (completion-test/picking:choices))

(define (read-from directory)
  (minibuffer-test/reading:start! (lambda () (file-picker:read-file-name "File: " directory))))

(define (input) (minibuffer-test/reading:input))

(define (questions) (map test-user:element-text (test-user:elements (test-user:screen) "minibuffer-question")))

(define (quit-read! r)
  (test-user:press! "C-g")
  (check-raises cancelled? (minibuffer-test/reading:result r)))

(define (discarded-drawn)
  (map test-user:element-text
       (filter (lambda (e) (equal? (symbol->string file-picker:discarded) (test-user:element-attribute e "data-face")))
               (test-user:elements-with (test-user:screen) "data-face"))))

(test "C-x C-d in a file read lists the read's folder and its project's root, the known projects, then the folders of the recent files, each once"
  (let ([r (read-from "~/notes/sub/")])
    (test-user:press! "C-x C-d")
    (check-equal? '("Switch folder: ") (questions))
    (check-equal? '("~/notes/sub/" "~/notes/" "~/code/tuna/" "~/src/" "~/") (choices))
    (check-equal? '(cancelled) (completion-test/picking:quit!))
    (quit-read! r)))

(test "choosing a folder puts it and the name typed after the input, which is drawn discarded; the read lists that folder and returns a path in it"
  (let ([r (read-from "~/notes/sub/")])
    (test-user:type! "te")
    (test-user:press! "C-x C-d")
    (test-user:type! "~/sr")
    (choices)
    (test-user:press! "RET")
    (check-equal? "~/notes/sub/te/~/src/te" (input))
    (check-equal? '("~/notes/sub/te/") (discarded-drawn))
    (check-equal? '("text.txt") (choices))
    (test-user:press! "RET")
    (check-equal? (home "src/text.txt") (minibuffer-test/reading:result r))
    (check-equal? '("~/src/text.txt" "~/src/") (list-head (file-picker:file-name-history) 2))))

(test "on an empty input the folder is put with no / before it"
  (let ([r (read-from "~/notes/")])
    (test-user:press! "C-a C-k")
    (test-user:press! "C-x C-d")
    (test-user:type! "~/co")
    (choices)
    (test-user:press! "RET")
    (check-equal? "~/code/tuna/" (input))
    (quit-read! r)))

(test "C-g in the folder read leaves the file read waiting, its input as it was"
  (let ([r (read-from "~/notes/")])
    (test-user:type! "a")
    (test-user:press! "C-x C-d")
    (check-equal? '(cancelled) (completion-test/picking:quit!))
    (check-equal? (list #t "~/notes/a") (list (minibuffer-test/reading:waiting? r) (input)))
    (quit-read! r)))

(test "each source narrows by its character"
  (let ([r (read-from "~/notes/")])
    (test-user:press! "C-x C-d")
    (test-user:type! "p ")
    (check-equal? '("~/code/tuna/") (choices))
    (test-user:press! "DEL")
    (test-user:type! "r ")
    (check-equal? '("~/src/" "~/notes/sub/" "~/") (choices))
    (test-user:press! "DEL")
    (test-user:type! ". ")
    (check-equal? '("~/notes/") (choices))
    (check-equal? '(cancelled) (completion-test/picking:quit!))
    (quit-read! r)))

(test "file-picker:folder-sources decides the sources"
  (options:set! file-picker:folder-sources
    (list (lambda (folder)
            (completion:source (candidates (vector (cons "elsewhere/" (home "code/")))) (category completion:file-category)))))
  (let ([r (read-from "~/notes/")])
    (test-user:press! "C-x C-d")
    (check-equal? '("elsewhere/") (choices))
    (test-user:press! "RET")
    (check-equal? "~/notes//~/code/" (input))
    (quit-read! r))
  (options:unset! file-picker:folder-sources))

(test "file-picker:keymap is added to a file read's prompt alone: C-x C-d is undefined in another read"
  (let ([r (minibuffer-test/reading:start! (lambda () (minibuffer:read "Name: ")))])
    (let ([p (minibuffer:current-prompt)])
      (check-equal? '("C-x C-d is undefined")
                    (map cadr (test-runner:shown-reports-during (lambda () (test-user:press! "C-x C-d")))))
      (check (eq? p (minibuffer:current-prompt))))
    (quit-read! r)))

(test "file-picker:switch-folder raises when no file read waits; the sources check their folder"
  (check-raises (lambda (c) (and (error? c) (equal? "no file name is read" (condition-message c))))
                (file-picker:switch-folder (home "src/")))
  (for-each
    (lambda (source)
      (check-raises assertion-violation? (source "~/notes"))
      (check-raises assertion-violation? (source 'notes)))
    (list file-picker:this-folder-and-project file-picker:known-projects file-picker:recent-folders)))
