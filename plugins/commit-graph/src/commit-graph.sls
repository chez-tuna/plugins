#!tuna
(import (buffers) (document) (views) (web) (haml) (tables))

(define-enumeration edge-kind (direct indirect missing) %edge-kinds)

(define-enumeration mark (head uncommitted) %marks)

(define (%edge-kind? v) (and (memq v (enum-set->list (enum-set-universe (%edge-kinds)))) #t))

(define-record-type (%edge edge edge?)
  (sealed #t)
  (fields target kind)
  (protocol
    (lambda (new)
      (lambda (target kind)
        (unless (string? target) (assertion-violation 'commit-graph:edge "not a string" target))
        (unless (%edge-kind? kind) (assertion-violation 'commit-graph:edge "not a commit-graph:edge-kind" kind))
        (new target kind)))))

(define-record-type (%node node node?)
  (sealed #t)
  (fields id edges mark)
  (protocol
    (lambda (new)
      (lambda (id edges mark)
        (unless (string? id) (assertion-violation 'commit-graph:node "not a string" id))
        (unless (and (list? edges) (for-all edge? edges)) (assertion-violation 'commit-graph:node "not a list of edges" edges))
        (unless (or (not mark) (memq mark (enum-set->list (enum-set-universe (%marks)))))
          (assertion-violation 'commit-graph:node "neither a commit-graph:mark nor #f" mark))
        (new id edges mark)))))

(define %colours 8)

;; A lane drawn as an indirect edge becomes direct where a direct edge
;; joins it, so a real parent also reached through hidden commits is
;; drawn solid below the join.
(define-record-type %lane
  (sealed #t)
  (fields target colour (mutable kind)))

(define (%stronger a b) (if (or (eq? a 'direct) (eq? b 'direct)) 'direct 'indirect))

(define (%index-of lanes target)
  (let loop ([ls lanes] [i 0])
    (cond
      [(null? ls) #f]
      [(string=? (%lane-target (car ls)) target) i]
      [else (loop (cdr ls) (fx+ i 1))])))

(define (%row-of node lanes next-colour!)
  (let* ([id (%node-id node)] [found (%index-of lanes id)]
         [node-lane (and found (list-ref lanes found))]
         [colour (if node-lane (%lane-colour node-lane) (next-colour!))]
         [edges (filter (lambda (e) (not (eq? (%edge-kind e) 'missing))) (%node-edges node))]
         [ends (filter (lambda (e) (eq? (%edge-kind e) 'missing)) (%node-edges node))]
         [out '()] [passing '()] [node-edges '()])
    (define (count) (length out))
    (define (claim! target colour kind)
      (let ([k (%index-of out target)])
        (if k
            (let ([lane (list-ref out k)])
              (%lane-kind-set! lane (%stronger (%lane-kind lane) kind))
              k)
            (begin
              (set! out (append out (list (make-%lane target colour kind))))
              (fx- (count) 1)))))
    ;; As git's graph_update_columns, a commit's parents go where the
    ;; commit's lane was, before the lanes to its right, so no edge of a
    ;; merge crosses a lane git draws none across.
    (define (edges!)
      (let loop ([es edges] [first? #t])
        (unless (null? es)
          (let* ([e (car es)] [existing (%index-of out (%edge-target e))] [awaiting (%index-of lanes (%edge-target e))]
                 [c (cond
                      [first? colour]
                      [existing (%lane-colour (list-ref out existing))]
                      [awaiting (%lane-colour (list-ref lanes awaiting))]
                      [else (next-colour!)])])
            (set! node-edges (cons `((to . ,(claim! (%edge-target e) c (%edge-kind e))) (colour . ,c) (kind . ,(%edge-kind e))) node-edges))
            (loop (cdr es) #f)))))
    (let loop ([ls lanes] [i 0])
      (when (pair? ls)
        (if (eqv? i found)
            (edges!)
            (let ([lane (car ls)])
              (set! passing (cons `((from . ,i) (to . ,(claim! (%lane-target lane) (%lane-colour lane) (%lane-kind lane)))
                                    (colour . ,(%lane-colour lane)) (kind . ,(%lane-kind lane)))
                                  passing))))
        (loop (cdr ls) (fx+ i 1))))
    (unless found (edges!))
    (values
      `((column . ,(or found (length lanes)))
        (mark . ,(%node-mark node))
        (merge? . ,(fx> (length edges) 1))
        (colour . ,colour)
        (into . ,(and node-lane `((colour . ,colour) (kind . ,(%lane-kind node-lane)))))
        (passing . ,(reverse passing))
        (out . ,(reverse node-edges))
        (ends . ,(map (lambda (e) colour) ends))
        (below . ,(let loop ([ls out] [i 0])
                    (if (null? ls)
                        '()
                        (cons `((column . ,i) (colour . ,(%lane-colour (car ls))) (kind . ,(%lane-kind (car ls))) (target . ,(%lane-target (car ls))))
                              (loop (cdr ls) (fx+ i 1)))))))
      out)))

(define (layout nodes)
  (unless (and (list? nodes) (for-all node? nodes))
    (assertion-violation 'commit-graph:layout "not a list of nodes" nodes))
  (let ([seen (make-hashtable string-hash string=?)])
    (for-each (lambda (n)
                (when (hashtable-contains? seen (%node-id n))
                  (assertion-violation 'commit-graph:layout "a node given twice" (%node-id n)))
                (hashtable-set! seen (%node-id n) #t))
              nodes))
  (let ([next 0])
    (define (next-colour!) (let ([c next]) (set! next (fxmod (fx+ next 1) %colours)) c))
    (let loop ([nodes nodes] [lanes '()] [rows '()] [width 0])
      (if (null? nodes)
          (map (lambda (row) (append row `((width . ,width)))) (reverse rows))
          (let-values ([(row out) (%row-of (car nodes) lanes next-colour!)])
            (loop (cdr nodes) out (cons row rows)
                  (fxmax width (length lanes) (length out) (fx+ 1 (cdr (assq 'column row))))))))))

(define (%field row key) (cdr (assq key row)))

(define (%check-row who row)
  (unless (and (list? row) (assq 'column row) (assq 'width row))
    (assertion-violation who "not a row of commit-graph:layout" row)))

(define %lane-width 10)

(define %height 20)

(define (%x column) (+ (* column %lane-width) (/ %lane-width 2)))

(define (%class colour kind plain?)
  (string-append (if plain? "commit-graph-plain" (string-append "commit-graph-color-" (number->string colour)))
                 (if (eq? kind 'indirect) " commit-graph-indirect" "")))

(define (%path d colour kind plain?)
  (haml (:path ([d d] [class (%class colour kind plain?)]))))

(define (%lane-path entry d plain?) (%path d (%field entry 'colour) (%field entry 'kind) plain?))

(define (%curve x1 y1 x2 y2)
  (if (= x1 x2)
      (format "M~a ~aL~a ~a" x1 y1 x2 y2)
      (let ([mid (/ (+ y1 y2) 2)])
        (format "M~a ~aC~a ~a ~a ~a ~a ~a" x1 y1 x1 mid x2 mid x2 y2))))

(define (%node-html row plain?)
  (let* ([x (%x (%field row 'column))] [colour (%field row 'colour)] [class (%class colour 'direct plain?)]
         [y (/ %height 2)])
    (case (%field row 'mark)
      [(head) (haml (:circle.commit-graph-ring ([cx x] [cy y] [r "3.5"] [class class])))]
      [(uncommitted) (haml (:circle.commit-graph-ring.commit-graph-uncommitted ([cx x] [cy y] [r "3.5"] [class class])))]
      [else
       (if (%field row 'merge?)
           (haml (:circle.commit-graph-ring ([cx x] [cy y] [r "4.5"] [class class]))
                 (:circle.commit-graph-dot ([cx x] [cy y] [r "2.5"] [class class])))
           (haml (:circle.commit-graph-dot ([cx x] [cy y] [r "3"] [class class]))))])))

(define (%row-html row plain?)
  (let* ([width (%field row 'width)] [x (%x (%field row 'column))] [middle (/ %height 2)] [end (* %height 17/20)])
    (haml
      (:svg.commit-graph-row ([viewBox (format "0 0 ~a ~a" (max 1 (* width %lane-width)) %height)] [aria-hidden "true"])
        (map (lambda (p) (%lane-path p (%curve (%x (%field p 'from)) 0 (%x (%field p 'to)) %height) plain?)) (%field row 'passing))
        (let ([into (%field row 'into)])
          (when into (%lane-path into (%curve x 0 x middle) plain?)))
        (map (lambda (o) (%lane-path o (%curve x middle (%x (%field o 'to)) %height) plain?)) (%field row 'out))
        (map (lambda (colour)
               (%path (format "M~a ~aL~a ~aM~a ~aL~a ~a" x middle x end (- x 3) end (+ x 3) end) colour 'missing plain?))
             (%field row 'ends))
        (%node-html row plain?)))))

(define (%draw-row node view)
  (%row-html (document:node-attribute node 'row) (document:node-attribute node 'plain #f)))

(buffers:define-kind %row-atom (content atom) (draw %draw-row))

(define (row r)
  (%check-row 'commit-graph:row r)
  (%row-atom `((row . ,r) (plain . #f))))

(define (plain-row r)
  (%check-row 'commit-graph:plain-row r)
  (%row-atom `((row . ,r) (plain . #t))))

(define (%lanes-html row plain?)
  (let ([width (%field row 'width)])
    (haml
      (:svg.commit-graph-lanes ([viewBox (format "0 0 ~a ~a" (max 1 (* width %lane-width)) %height)] [preserveAspectRatio "none"]
                                [aria-hidden "true"])
        (map (lambda (lane) (let ([x (%x (%field lane 'column))]) (%lane-path lane (%curve x 0 x %height) plain?)))
             (%field row 'below))))))

(define (%draw-through node view)
  (let ([row (document:node-attribute node 'row)])
    (haml (:div.commit-graph-through
            ([style (format "--commit-graph-lanes:~a;--commit-graph-indent:~ach" (%field row 'width) (document:node-attribute node 'indent 0))])
            (%lanes-html row (document:node-attribute node 'plain #f))
            (views:draw-children view node)))))

(buffers:define-kind %through-node (content nodes) (draw %draw-through))

(define (%through who r body indent plain?)
  (%check-row who r)
  (unless (list? body) (assertion-violation who "not a list of datums" body))
  (unless (and (fixnum? indent) (fx>= indent 0)) (assertion-violation who "not a count of characters" indent))
  (apply %through-node `((row . ,r) (indent . ,indent) (plain . ,plain?)) body))

(define (through r body indent) (%through 'commit-graph:through r body indent #f))

(define (plain-through r body indent) (%through 'commit-graph:plain-through r body indent #t))

(tables:set! web:stylesheets 'commit-graph "commit-graph/commit-graph.css")
