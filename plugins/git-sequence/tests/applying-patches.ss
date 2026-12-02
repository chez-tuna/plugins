(import (tuna) (test) (test-user) (test-runner) (options) (processes) (files) (buffers) (views) (layout) (ui) (git) (git-mode) (git-status)
        (git-sequence) (git-status-test) (git-sequence-test) (git-test repositories))

(define repo (git-sequence-test:repository!))

(define git! git-sequence-test:git!)

(define (short-hash r) (git-sequence-test:short-hash r))

(define (starts? s prefix) (and (>= (string-length s) (string-length prefix)) (string=? prefix (substring s 0 (string-length prefix)))))

(define (section-lines)
  (let ([tail (member "Applying patches" (git-status-test:status))])
    (if tail
        (cons (car tail) (let loop ([ls (cdr tail)])
                           (if (and (pair? ls) (exists (lambda (p) (starts? (car ls) p)) '("pick " "stop " "done " "onto ")))
                               (cons (car ls) (loop (cdr ls)))
                               '())))
        '())))

(define (index-of prefix)
  (let loop ([ls (git-status-test:status)] [i 0]) (cond [(null? ls) #f] [(starts? (car ls) prefix) i] [else (loop (cdr ls) (+ i 1))])))

;; A third patch made elsewhere: its From line names a commit this
;; repository does not have.
(git! "format-patch" "-q" "-o" "../am" "main~5..clean")
(git! "format-patch" "-q" "--start-number=2" "-o" "../am" "main~5..other")
(git-test/repositories:run! "" "sh" "-c"
  "sed -e '1s/^From [0-9a-f]* /From 0123456789abcdef0123456789abcdef01234567 /' -e 's/^Subject: \\[PATCH\\] Clean/Subject: [PATCH] Elsewhere/' am/0001-Clean.patch > am/0003-Elsewhere.patch")

(test "while git am is stopped, the status buffer shows Applying patches: the patches left, the last first, stop for the one git stopped at, a commit row for a patch whose commit the repository has, else its number and subject; then the patches applied and onto"
  (let ([orig (short-hash "HEAD")])
    (git-mode:start repo (list "am" (git-status-test:path "am/0001-Clean.patch") (git-status-test:path "am/0002-Other.patch")
                               (git-status-test:path "am/0003-Elsewhere.patch"))
                    (lambda (c) (void)))
    (git-status-test:settle!)
    (check-equal? (list "Applying patches" "pick 0003 [PATCH] Elsewhere" (string-append "stop " (short-hash "other") " Other")
                        (string-append "done " (short-hash "HEAD") " Clean") (string-append "onto " orig " Polish x"))
                  (section-lines))
    (check-equal? (string-append "done " (short-hash "HEAD") " Clean") (git-status-test:point-line))))

(test "RET on the row of a patch the repository has no commit for visits the patch file"
  (git-status-test:go-to! "pick 0003")
  (git-status-test:press! "RET")
  (check-equal? (string-append (git:repository-git-folder repo) "rebase-apply/0003") (files:path (views:buffer (git-status-test:view))))
  (layout:switch-to-buffer (git-status-test:status-buffer))
  (git-status-test:settle!))

(test "Applying patches comes before the commits not yet pushed, and goes once git am ends"
  (check (< (index-of "Applying patches") (index-of "Unmerged into origin/main")))
  (git! "am" "--abort")
  (git-sequence-test:refresh! repo)
  (check-equal? '() (section-lines)))

(define (git-runs-in-refresh)
  (let* ([runs 0] [count (lambda (next . arguments) (set! runs (+ runs 1)) (apply next arguments))])
    (advice-add! processes:run count)
    (git-sequence-test:refresh! repo)
    (advice-remove! processes:run count)
    runs))

(test "the rows of Applying patches take as many git runs for four patches left as for two"
  (git-test/repositories:run! "" "sh" "-c"
    (string-append "sed -e \"1s/^From [0-9a-f]* /From $(git -C repo rev-parse clean) /\" am/0003-Elsewhere.patch > am/0004-Again.patch; "
                   "sed -e 's/Elsewhere/Further/' am/0003-Elsewhere.patch > am/0005-Further.patch"))
  (let ([stopped-with (lambda patches
                        (git-mode:start repo (cons "am" (map (lambda (p) (git-status-test:path (string-append "am/" p))) patches)) (lambda (c) (void)))
                        (git-status-test:settle!)
                        (let ([runs (git-runs-in-refresh)] [rows (length (section-lines))])
                          (git! "am" "--abort")
                          (git-sequence-test:refresh! repo)
                          (list rows runs)))])
    (let ([two (stopped-with "0001-Clean.patch" "0002-Other.patch" "0003-Elsewhere.patch")]
          [four (stopped-with "0001-Clean.patch" "0002-Other.patch" "0003-Elsewhere.patch" "0004-Again.patch" "0005-Further.patch")])
      (check-equal? '(5 7) (list (car two) (car four)))
      (check-equal? (cadr two) (cadr four)))))
