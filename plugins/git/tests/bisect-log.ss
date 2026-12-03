(import (tuna) (test) (test-runner) (git) (git-test repositories))

(define git! git-test/repositories:git!)

(define (path name) (git-test/repositories:path name))

(define (out . arguments) (let ([s (utf8->string (apply git! "repo" arguments))]) (substring s 0 (- (string-length s) 1))))

(git-test/repositories:run! "" "sh" "-c"
  (string-append
    "set -e\n"
    "git init -q -b main repo; cd repo\n"
    "for i in 1 2 3 4 5; do echo $i > f; git add f; git -c user.name=T -c user.email=t@e commit -qm c$i; done\n"))

(define repo (git:find-repository (path "repo")))

;; The installed git writes one wording, so the log is given each.
(define (reword-first-bad! wording)
  (let* ([file (string-append (path "repo") "/.git/BISECT_LOG")]
         [lines (let ([p (open-input-string (call-with-input-file file get-string-all))])
                  (let loop () (let ([l (get-line p)]) (if (eof-object? l) '() (cons l (loop))))))]
         [reworded (map (lambda (l)
                          (let ([at (let find ([i 0]) (and (< i (string-length l)) (if (char=? (string-ref l i) #\[) i (find (+ i 1)))))])
                            (if (and at (> (string-length l) 8) (string=? "# first " (substring l 0 8)))
                                (string-append wording (substring l at (string-length l)))
                                l)))
                        lines)])
    (call-with-output-file file (lambda (p) (for-each (lambda (l) (put-string p l) (newline p)) reworded)) 'replace)))

(define (described log)
  (list (map (lambda (s) (list (git:bisect-step-line s)
                               (map (lambda (c) (list (git:bisect-commit-term c) (git:bisect-commit-name c) (git:bisect-commit-subject c)))
                                    (git:bisect-step-commits s))))
             (git:bisect-log-steps log))
        (git:bisect-log-first-bad log)))

(test "git:bisect-log gives each git bisect step with the commits named before it, and the first bad commit once found"
  (git! "repo" "bisect" "start" "main" "main~4")
  (check-equal? (list (list (list "git bisect start 'main' 'main~4'"
                                  (list (list "bad" (out "rev-parse" "main") "c5") (list "good" (out "rev-parse" "main~4") "c1"))))
                      #f)
                (described (git:bisect-log repo)))
  (git! "repo" "bisect" "good")
  (git! "repo" "bisect" "bad")
  (let ([log (git:bisect-log repo)])
    (check-equal? '("good" "bad") (map (lambda (s) (git:bisect-commit-term (car (git:bisect-step-commits s)))) (cdr (git:bisect-log-steps log))))
    (check-equal? (out "rev-parse" "main~1") (git:bisect-log-first-bad log)))
  (for-each
    (lambda (wording)
      (reword-first-bad! wording)
      (check-equal? (out "rev-parse" "main~1") (git:bisect-log-first-bad (git:bisect-log repo))))
    '("# first bad commit: " "# first 'bad' commit: "))
  (git! "repo" "bisect" "reset")
  (git! "repo" "bisect" "start" "main" "main~4")
  (git! "repo" "bisect" "skip")
  (check-equal? '("skip") (map git:bisect-commit-term (git:bisect-step-commits (cadr (git:bisect-log-steps (git:bisect-log repo))))))
  (git! "repo" "bisect" "reset"))

(test "git:bisect-log keeps the terms a bisect started with"
  (git! "repo" "bisect" "start" "--term-new=broken" "--term-old=fixed" "main" "main~4")
  (check-equal? '("broken" "fixed") (map git:bisect-commit-term (git:bisect-step-commits (car (git:bisect-log-steps (git:bisect-log repo))))))
  (git! "repo" "bisect" "reset"))

(test "git:bisect-log raises when no bisect is under way"
  (check-raises (lambda (c) (git:failed-condition? c)) (git:bisect-log repo)))
