(library (diff-gutter hunks)
  (export find-hunks replaced-lines region-replacements
          found-start found-end found-kind found-staged? found-unstaging found-old found-lines found-staged-lines
          found-committed-lines)
  (import (chezscheme) (document) (files disk))

  ;; A hunk found is plain data, so a job can return it.
  (define (make-found start end kind staged? unstaging old lines staged-lines committed-lines)
    (vector 'hunk start end kind staged? unstaging old lines staged-lines committed-lines))
  (define (found-start h) (vector-ref h 1))
  (define (found-end h) (vector-ref h 2))
  (define (found-kind h) (vector-ref h 3))
  (define (found-staged? h) (vector-ref h 4))
  (define (found-unstaging h) (vector-ref h 5))
  (define (found-old h) (vector-ref h 6))
  (define (found-lines h) (vector-ref h 7))
  (define (found-staged-lines h) (vector-ref h 8))
  (define (found-committed-lines h) (vector-ref h 9))

  (define (decoded bytes format)
    (let-values ([(doc found) (decode-bytes bytes format)]) doc))

  (define (line-starts doc)
    (let* ([s (document:text doc)] [n (string-length s)])
      (let loop ([i 0] [starts '(0)])
        (cond
          [(fx= i n) (list->vector (reverse (if (fx= (car starts) n) starts (cons n starts))))]
          [(char=? (string-ref s i) #\newline) (loop (fx+ i 1) (cons (fx+ i 1) starts))]
          [else (loop (fx+ i 1) starts)]))))

  ;; A buffer's root opens at position 0, before its first character.
  (define (line-position doc starts line)
    (fxmax 1 (document:position doc (vector-ref starts line) (document:unit characters))))

  (define (lines-slice doc starts from to)
    (document:slice doc (line-position doc starts from) (line-position doc starts to)))

  (define (old-side h) (car h))
  (define (old-end h) (cadr h))
  (define (new-side h) (caddr h))
  (define (new-end h) (cadddr h))

  ;; An empty range touches one that holds or meets its place, so a
  ;; deletion joins the change beside it.
  (define (touch? a b c d)
    (if (and (fx< a b) (fx< c d))
        (and (fx< a d) (fx< c b))
        (and (fx<= a d) (fx<= c b))))

  (define (joined ranges)
    (let loop ([rs (list-sort (lambda (x y) (or (fx< (car x) (car y)) (and (fx= (car x) (car y)) (fx< (cdr x) (cdr y))))) ranges)]
               [acc '()])
      (cond
        [(null? rs) (reverse acc)]
        [(and (pair? acc) (fx<= (caar rs) (cdar acc)))
         (loop (cdr rs) (cons (cons (caar acc) (fxmax (cdar acc) (cdar rs))) (cdr acc)))]
        [else (loop (cdr rs) (cons (car rs) acc))])))

  ;; A boundary of the joined range maps to the other text past the
  ;; hunks before it, and the hunks inside it map whole.
  (define (mapped hunks from to)
    (let ([before (filter (lambda (h) (and (fx< (new-end h) from) (not (touch? (new-side h) (new-end h) from to)))) hunks)]
          [inside (filter (lambda (h) (touch? (new-side h) (new-end h) from to)) hunks)])
      (define (shift hs) (fold-left (lambda (sum h) (fx+ sum (fx- (fx- (old-end h) (old-side h)) (fx- (new-end h) (new-side h))))) 0 hs))
      (values (fx+ from (shift before)) (fx+ to (shift before) (shift inside)) inside)))

  (define (kind-of hunks)
    (let ([old (fold-left (lambda (n h) (fx+ n (fx- (old-end h) (old-side h)))) 0 hunks)]
          [new (fold-left (lambda (n h) (fx+ n (fx- (new-end h) (new-side h)))) 0 hunks)])
      (cond
        [(fx= old 0) 'added]
        [(fx= new 0) 'deleted]
        [else 'changed])))

  ;; Every difference among the buffer, the staged text and the committed
  ;; text is a hunk: a change the staged text holds and the buffer has
  ;; undone differs from the staged text only, and is shown unstaged, so
  ;; nothing the next commit carries goes unmarked.
  (define (find-hunks buffer committed staged format)
    (let* ([committed-doc (decoded (or committed (make-bytevector 0)) format)]
           [staged-doc (and staged (decoded staged format))]
           [c-hunks (line-hunks committed-doc buffer)]
           [s-hunks (if staged-doc (line-hunks staged-doc buffer) c-hunks)]
           [x-hunks (if staged-doc (line-hunks committed-doc staged-doc) '())]
           [buffer-starts (line-starts buffer)]
           [committed-starts (line-starts committed-doc)]
           [staged-starts (and staged-doc (line-starts staged-doc))])
      (vector
       (map (lambda (range)
             (let*-values ([(from to) (values (car range) (cdr range))]
                           [(ca cb cs) (mapped c-hunks from to)]
                           [(sa sb ss) (mapped s-hunks from to)])
               (let* ([staged? (and staged-doc (null? ss))]
                      [unstaging (and staged-doc (unstaging x-hunks sa sb))]
                      [old (cond
                             [(not staged-doc) (lines-slice committed-doc committed-starts ca cb)]
                             [staged? (lines-slice committed-doc committed-starts ca cb)]
                             [else (lines-slice staged-doc staged-starts sa sb)])])
                 (make-found (line-position buffer buffer-starts from) (line-position buffer buffer-starts to)
                            (kind-of (if (null? cs) ss cs)) staged? unstaging old
                            (cons from to) (cons sa sb) (cons ca cb)))))
           (joined (map (lambda (h) (cons (new-side h) (new-end h))) (append c-hunks (if staged-doc s-hunks '())))))
       s-hunks)))

  ;; A hunk's staged lines may cut a difference between the committed and
  ;; the staged text; it goes back whole, which no part of it could.
  (define (unstaging x-hunks from to)
    (let ([inside (filter (lambda (x) (touch? (new-side x) (new-end x) from to)) x-hunks)])
      (and (pair? inside)
           (let ([a (apply fxmin from (map new-side inside))] [b (apply fxmax to (map new-end inside))])
             (let-values ([(ca cb ignored) (mapped x-hunks a b)])
               (list a b ca cb))))))

  ;; As VS Code's Stage Selected Ranges: of each difference from the
  ;; staged text that the region's lines FROM to TO touch, the lines the
  ;; region holds, matched line for line where the difference keeps the
  ;; count of lines, else its staged lines whole; a deletion whole. Each
  ;; is a replacement of staged lines by buffer lines.
  (define (region-replacements s-hunks from to)
    (fold-right
      (lambda (h acc)
        (cond
          [(fx= (new-side h) (new-end h))
           (if (touch? (new-side h) (new-end h) from to) (cons (list (old-side h) (old-end h) (new-side h) (new-end h)) acc) acc)]
          [else
           (let ([a (fxmax from (new-side h))] [b (fxmin to (new-end h))])
             (cond
               [(fx>= a b) acc]
               [(fx= (fx- (old-end h) (old-side h)) (fx- (new-end h) (new-side h)))
                (let ([delta (fx- a (new-side h))])
                  (cons (list (fx+ (old-side h) delta) (fx+ (old-side h) delta (fx- b a)) a b) acc))]
               [else (cons (list (old-side h) (old-end h) a b) acc)]))]))
      '() s-hunks))

  ;; The text is written back in the format TARGET was decoded in, so the
  ;; rest of it keeps its bytes; replacements are made from the last, so
  ;; the lines of those before stay where they were.
  (define (replaced-lines target source replacements format)
    (let-values ([(doc found) (decode-bytes target format)])
      (let ([source-doc (if (bytevector? source) (decoded source format) source)]
            [starts (line-starts doc)])
        (let ([source-starts (line-starts source-doc)])
          (encode-document
            (fold-left
              (lambda (doc r)
                (document:replace doc (line-position doc starts (car r)) (line-position doc starts (cadr r))
                                  (lines-slice source-doc source-starts (caddr r) (cadddr r))))
              doc
              (list-sort (lambda (a b) (fx> (car a) (car b))) replacements))
            found))))))
