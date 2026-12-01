(import (tuna) (test) (commit-graph) (git-test repositories))

(define git! git-test/repositories:git!)

(define (lines s)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(= i (string-length s)) (reverse (if (< start i) (cons (substring s start i) acc) acc))]
      [(char=? (string-ref s i) #\newline) (loop (+ i 1) (+ i 1) (cons (substring s start i) acc))]
      [else (loop (+ i 1) start acc)])))

(define (words s)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(= i (string-length s)) (reverse (if (< start i) (cons (substring s start i) acc) acc))]
      [(char=? (string-ref s i) #\space) (loop (+ i 1) (+ i 1) (if (< start i) (cons (substring s start i) acc) acc))]
      [else (loop (+ i 1) start acc)])))

(define (out name . arguments) (utf8->string (apply git! name arguments)))

;; Each commit of the log with the column git's own graph draws it in:
;; its * stands at twice the column.
(define (git-columns name revisions)
  (fold-right
    (lambda (line acc)
      (let ([star (let find-star ([i 0]) (cond [(= i (string-length line)) #f] [(char=? (string-ref line i) #\*) i] [else (find-star (+ i 1))]))])
        (if star
            (cons (list (substring line (- (string-length line) 40) (string-length line)) (quotient star 2)) acc)
            acc)))
    '() (lines (apply out name "log" "--graph" "--topo-order" "--format=%H" revisions))))

(define (layout-columns name revisions)
  (let* ([commits (map words (lines (apply out name "log" "--topo-order" "--format=%H %P" revisions)))]
         [rows (commit-graph:layout
                 (map (lambda (c) (commit-graph:node (car c) (map (lambda (p) (commit-graph:edge p (commit-graph:edge-kind direct))) (cdr c)) #f))
                      commits))])
    (map (lambda (c row) (list (car c) (cdr (assq 'column row)))) commits rows)))

(define (check-like-git! name . revisions)
  (check-equal? (git-columns name revisions) (layout-columns name revisions)))

;; Commits made with commit-tree, each with the parents named, at
;; increasing dates, so the log's order is the same at every run.
(define (history! name commits)
  (git! "" "init" "-q" "-b" "main" name)
  (let ([made (make-hashtable string-hash string=?)] [tree (car (lines (out name "mktree" "--missing")))])
    (let loop ([cs commits] [time 1700000000])
      (unless (null? cs)
        (let* ([c (car cs)]
               [arguments (append (list "-c" (format "user.name=T") "-c" "user.email=t@x" "commit-tree" tree "-m" (car c))
                                  (apply append (map (lambda (p) (list "-p" (hashtable-ref made p #f))) (cdr c))))]
               [date (format "@~a +0000" time)]
               [hash (car (lines (utf8->string (apply git-test/repositories:run! name "env" (string-append "GIT_AUTHOR_DATE=" date)
                                                      (string-append "GIT_COMMITTER_DATE=" date) "git" arguments))))])
          (hashtable-set! made (car c) hash)
          (git! name "update-ref" (string-append "refs/heads/" (car c)) hash)
          (loop (cdr cs) (+ time 1)))))
    made))

(test "a merge with a lane to its right puts its second parent beside it, as git does"
  (history! "probe" '(("r") ("p1" "r") ("q" "r") ("x1" "r") ("m" "p1" "q") ("h" "m" "x1")))
  (check-like-git! "probe" "h"))

(test "a further parent a lane on the right already awaits joins that lane, as git's"
  (history! "joined" '(("r") ("a" "r") ("b" "r") ("c" "a" "b") ("d" "b") ("t" "c" "d")))
  (check-like-git! "joined" "t"))

(test "an octopus merge left of other lanes, as git"
  (history! "octopus" '(("r") ("a" "r") ("b" "r") ("c" "r") ("z" "r") ("o" "a" "b" "c") ("top" "o" "z")))
  (check-like-git! "octopus" "top"))

(define seed 7)

(define (random! n)
  (set! seed (mod (+ (* seed 1103515245) 12345) 2147483648))
  (mod (quotient seed 65536) n))

;; Each commit has one to four parents among the commits made before it,
;; mostly recent ones, so merges come with lanes on either side.
(define (random-history count)
  (cons '("c0")
        (map (lambda (i)
               (let loop ([k (+ 1 (if (= 0 (random! 3)) (random! 4) 0))] [acc '()])
                 (if (= k 0)
                     (cons (format "c~a" i) (reverse acc))
                     (let ([p (format "c~a" (max 0 (- i 1 (random! (min i 6)))))])
                       (loop (- k 1) (if (member p acc) acc (cons p acc)))))))
             (cdr (iota count)))))

(test "on generated histories with merges and octopus merges, every commit is in git's column"
  (for-each
    (lambda (n)
      (let ([name (format "random~a" n)])
        (history! name (random-history (+ 10 (random! 30))))
        (check-like-git! name "--all")))
    (iota 12)))
