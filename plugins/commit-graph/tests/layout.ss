(import (tuna) (test) (commit-graph))

(define (direct id) (commit-graph:edge id (commit-graph:edge-kind direct)))

(define (indirect id) (commit-graph:edge id (commit-graph:edge-kind indirect)))

(define (missing id) (commit-graph:edge id (commit-graph:edge-kind missing)))

(define (node id . edges) (commit-graph:node id edges #f))

(define (field row key) (cdr (assq key row)))

;; Each row as its node's column, the passing lanes (from, to), the
;; node's edges' columns and the lanes below with what they await.
(define (shape row)
  (list (field row 'column)
        (map (lambda (p) (list (field p 'from) (field p 'to))) (field row 'passing))
        (map (lambda (o) (field o 'to)) (field row 'out))
        (map (lambda (b) (list (field b 'column) (field b 'target))) (field row 'below))))

(define merge-example
  (commit-graph:layout
    (list (commit-graph:node "m" (list (direct "d") (direct "f")) (commit-graph:mark head))
          (node "f" (direct "b"))
          (node "d" (direct "b"))
          (node "b"))))

(test "a merge of two lines: m, d and b stay in the first column; f's lane to b curves into it in d's row"
  (check-equal? '((0 () (0 1) ((0 "d") (1 "f")))
                  (1 ((0 0)) (1) ((0 "d") (1 "b")))
                  (0 ((1 0)) (0) ((0 "b")))
                  (0 () () ()))
                (map shape merge-example))
  (check-equal? '(head #t 2) (let ([m (car merge-example)]) (list (field m 'mark) (field m 'merge?) (field m 'width))))
  (check (for-all (lambda (r) (= 2 (field r 'width))) merge-example)))

(test "a first edge continues its lane's colour; each new lane takes the next of eight colours in turn"
  (let ([rows (commit-graph:layout (list (node "a" (direct "b") (direct "c") (direct "d")) (node "b") (node "c") (node "d")))])
    (check-equal? '((0 0) (1 1) (2 2)) (map (lambda (o) (list (field o 'to) (field o 'colour))) (field (car rows) 'out)))
    (check-equal? 0 (field (cadr rows) 'colour)))
  (let ([rows (commit-graph:layout (map (lambda (i) (node (number->string i))) (iota 10)))])
    (check-equal? '(0 1 2 3 4 5 6 7 0 1) (map (lambda (r) (field r 'colour)) rows))))

(test "a merge's further edge to a commit a lane on its right awaits takes that lane's colour, as git's graph does"
  (let ([rows (commit-graph:layout (list (node "a" (direct "m")) (node "q" (direct "p")) (node "m" (direct "b") (direct "p")) (node "p" (direct "b")) (node "b")))])
    (check-equal? '(0 1) (map (lambda (r) (field r 'colour)) (list-head rows 2)))
    (check-equal? '((0 0) (1 1)) (map (lambda (o) (list (field o 'to) (field o 'colour))) (field (caddr rows) 'out)))
    (check-equal? '((0 0) (1 1)) (map (lambda (b) (list (field b 'column) (field b 'colour))) (field (caddr rows) 'below)))))

(test "an octopus merge opens a lane at the right for each further edge"
  (let ([rows (commit-graph:layout (list (node "o" (direct "a") (direct "b") (direct "c")) (node "c") (node "b") (node "a")))])
    (check-equal? '((0 () (0 1 2) ((0 "a") (1 "b") (2 "c")))
                    (2 ((0 0) (1 1)) () ((0 "a") (1 "b")))
                    (1 ((0 0)) () ((0 "a")))
                    (0 () () ()))
                  (map shape rows))))

(test "an edge whose target is past the page keeps its lane to the last row"
  (let ([rows (commit-graph:layout (list (node "a" (direct "z")) (node "b" (direct "c")) (node "c")))])
    (check-equal? '((0 () (0) ((0 "z")))
                    (1 ((0 0)) (1) ((0 "z") (1 "c")))
                    (1 ((0 0)) () ((0 "z"))))
                  (map shape rows))))

(test "a missing edge ends in its own row with an end mark, taking no lane"
  (let ([rows (commit-graph:layout (list (node "a" (missing "x") (direct "b")) (node "b")))])
    (check-equal? '(1) (map (lambda (c) 1) (field (car rows) 'ends)))
    (check-equal? '((0 () (0) ((0 "b"))) (0 () () ())) (map shape rows))))

(test "an indirect edge's lane is indirect; where a direct edge joins it, the lane below is direct"
  (let ([rows (commit-graph:layout (list (node "a" (indirect "c")) (node "b" (direct "c")) (node "c")))])
    (check-equal? '(indirect) (map (lambda (o) (field o 'kind)) (field (car rows) 'out)))
    (check-equal? '(((0 0 indirect 0 "c")) ((0 direct "c")))
                  (list (map (lambda (p) (list (field p 'from) (field p 'to) (field p 'kind) (field p 'colour) "c")) (field (cadr rows) 'passing))
                        (map (lambda (b) (list (field b 'column) (field b 'kind) (field b 'target))) (field (cadr rows) 'below))))))

(test "commit-graph:layout refuses an id given twice; edges and nodes check their parts"
  (check-raises assertion-violation? (commit-graph:layout (list (node "a") (node "a"))))
  (check-raises assertion-violation? (commit-graph:edge 'a (commit-graph:edge-kind direct)))
  (check-raises assertion-violation? (commit-graph:edge "a" 'parent))
  (check-raises assertion-violation? (commit-graph:node "a" (list "b") #f))
  (check-raises assertion-violation? (commit-graph:node "a" '() 'tip)))

;;; The invariants over random graphs, each node's edges to later nodes or
;;; to commits past the page, of random kinds.

(define seed 1)

(define (random! n)
  (set! seed (mod (+ (* seed 1103515245) 12345) 2147483648))
  (mod (quotient seed 65536) n))

(define (random-graph count)
  (map (lambda (i)
         (let ([parents (random! 4)])
           (cons (number->string i)
                 (let loop ([k 0] [acc '()])
                   (if (= k parents)
                       (reverse acc)
                       (let* ([target (if (< (random! 5) 4) (+ i 1 (random! 6)) (+ count 100 (random! 50)))]
                              [id (number->string target)]
                              [kind (case (random! 6) [(0) 'indirect] [(1) 'missing] [else 'direct])])
                         (loop (+ k 1) (if (exists (lambda (e) (string=? id (car e))) acc) acc (cons (cons id kind) acc)))))))))
       (iota count)))

(define (nodes-of spec)
  (map (lambda (n) (commit-graph:node (car n) (map (lambda (e) (commit-graph:edge (car e) (cdr e))) (cdr n)) #f)) spec))

;; Follows a lane from a column below row r down the rows, through the
;; joins, to the row whose node it enters, or #f past the last row.
(define (follow rows r column)
  (let loop ([i (+ r 1)] [c column])
    (if (= i (length rows))
        #f
        (let ([row (list-ref rows i)])
          (if (and (= c (field row 'column)) (field row 'into))
              i
              (let ([p (find (lambda (p) (= (field p 'from) c)) (field row 'passing))])
                (and p (loop (+ i 1) (field p 'to)))))))))

(define (check-invariants spec)
  (let* ([rows (commit-graph:layout (nodes-of spec))] [ids (map car spec)]
         [index-of (lambda (id) (let loop ([ids ids] [i 0]) (cond [(null? ids) #f] [(string=? (car ids) id) i] [else (loop (cdr ids) (+ i 1))])))])
    (for-each
      (lambda (n r)
        (let* ([row (list-ref rows r)] [kept (filter (lambda (e) (not (eq? 'missing (cdr e)))) (cdr n))])
          ;; every direct or indirect edge reaches its target, or runs past the last row
          (for-each (lambda (e o) (check-equal? (index-of (car e)) (follow rows r (field o 'to)))) kept (field row 'out))
          ;; missing edges end in their own row
          (check-equal? (length (filter (lambda (e) (eq? 'missing (cdr e))) (cdr n))) (length (field row 'ends)))
          (let ([above (if (= r 0) '() (field (list-ref rows (- r 1)) 'below))])
            ;; the leftmost lane claiming the commit holds it, else a new one at the right
            (check-equal? (let ([c (find (lambda (b) (string=? (field b 'target) (car n))) above)]) (if c (field c 'column) (length above)))
                          (field row 'column))
            ;; no lane passes through the node
            (check (not (exists (lambda (p) (= (field p 'from) (field row 'column))) (field row 'passing))))
            ;; a lane keeps its colour
            (for-each (lambda (p) (check-equal? (field (list-ref above (field p 'from)) 'colour) (field p 'colour))) (field row 'passing))
            ;; a lane's kind changes only where a direct edge joins it
            (for-each
              (lambda (b)
                (let ([joining (map (lambda (e) (field e 'kind))
                                    (append (filter (lambda (p) (= (field p 'to) (field b 'column))) (field row 'passing))
                                            (filter (lambda (o) (= (field o 'to) (field b 'column))) (field row 'out))))])
                  (check (memq (field b 'kind) joining))))
              (field row 'below)))
          ;; no two lanes claim one commit
          (let ([targets (map (lambda (b) (field b 'target)) (field row 'below))])
            (check (for-all (lambda (t) (= 1 (length (filter (lambda (u) (string=? t u)) targets)))) targets)))))
      spec (iota (length spec)))
    ;; the width is the most lanes of any row
    (check-equal? (apply max 1 (map (lambda (row) (max (length (field row 'below)) (+ 1 (field row 'column)))) rows))
                  (field (car rows) 'width))
    (check (for-all (lambda (row) (= (field row 'width) (field (car rows) 'width))) rows))))

(test "over 200 random graphs, edges reach their targets, the leftmost claim wins, lanes keep their colours and no two claim one commit"
  (for-each (lambda (i) (check-invariants (random-graph (+ 1 (random! 40))))) (iota 200)))

(test "a chain of first edges whose lanes are never claimed further left stays in one column"
  (let ([rows (commit-graph:layout (map (lambda (i) (node (number->string i) (direct (number->string (+ i 1))) (direct (format "x~a" i)))) (iota 20)))])
    (check (for-all (lambda (r) (= 0 (field r 'column))) rows))))
